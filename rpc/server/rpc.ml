module Body = Httpun.Body
module Headers = Httpun.Headers
module Reqd = Httpun.Reqd
module Response = Httpun.Response
module Status = Httpun.Status
module Payload = Httpun_ws.Payload
module Wsd = Httpun_ws.Wsd
module S = Httpun_lwt_unix.Server
module Y = Yojson.Safe
module Json_rpc = Geneweb_rpc.Json_rpc
open Lwt.Infix

(* This module is responsible for configuring the server of `httpun-ws` for our
   specific use case. The only challenging part lies in properly handling and
   logging all errors. We need to manage and log the following:

     1. DNS and socket errors encountered while establishing the server.
     2. TLS and socket errors that occur when a client attempts to connect.
     3. Encoding/Decoding errors in the RPC handler.
     4. Uncaught exceptions in the user handler. *)

type handler =
  Unix.sockaddr -> string -> Json_rpc.Request.t -> Json_rpc.Response.t Lwt.t

let response_to_string response =
  Y.to_string @@ Json_rpc.Response.to_json response

let rpc_handler ~task_timeout handler sockaddr target content =
  try
    let j = Y.from_string content in
    match Json_rpc.Request.of_json j with
    | Ok request -> (
        let%lwt () =
          Logs_lwt.debug (fun k ->
              k "Received the Request object from %a:@ %a" Util.pp_sockaddr
                sockaddr Json_rpc.Request.pp request)
        in
        let res =
          Util.with_timeout ~timeout:task_timeout
            (Util.with_timer @@ handler sockaddr target)
            request
        in
        match%lwt res with
        | `Return (response, duration) ->
            let%lwt () =
              Logs_lwt.debug (fun k ->
                  k "Response message to %a (in %a):@ %a" Util.pp_sockaddr
                    sockaddr Util.pp_duration duration Json_rpc.Response.pp
                    response)
            in
            Lwt.return @@ response_to_string response
        | `Timeout ->
            let%lwt () =
              Logs_lwt.debug (fun k ->
                  k "Timout while processing request from %a." Util.pp_sockaddr
                    sockaddr)
            in
            let err =
              Json_rpc.Response.(
                error @@ Error.server_error ~code:(-32099) "timeout")
            in
            Lwt.return @@ response_to_string err)
    | Error e ->
        let%lwt () =
          Logs_lwt.debug (fun k ->
              k "The client sent an invalid Request object:@ %a@ error: %s"
                (Y.pretty_print ~std:true) j e)
        in
        let err = Json_rpc.Response.(error @@ Error.invalid_request ()) in
        Lwt.return @@ response_to_string err
  with Yojson.Json_error s ->
    let%lwt () =
      Logs_lwt.debug (fun k ->
          k "The client sent an invalid JSON message:@ %S@ Parser error:@ %s"
            content s)
    in
    Lwt.return @@ response_to_string
    @@ Json_rpc.Response.(error @@ Error.parse_error ())

(* These exceptions should never occur in production. If such an exception
   is raised, it indicates that the user handler has not handled it correctly.
   This will not terminate the server, but the WebSocket connection may be
   lost. *)
let log_ws_handler_exn sockaddr exn =
  Logs.err (fun k ->
      k "Exception raised while processing request for %a:@ %a" Util.pp_sockaddr
        sockaddr Util.pp_exn exn)

let read_full_payload ~total payload k =
  let buf = Bigstringaf.create total in
  let rec on_read ~pos content ~off ~len =
    Bigstringaf.blit content ~src_off:off buf ~dst_off:pos ~len;
    let pos = pos + len in
    if pos < total then schedule_read ~pos else k @@ Bigstringaf.to_string buf
  and schedule_read ~pos =
    Payload.schedule_read payload ~on_eof:ignore ~on_read:(on_read ~pos)
  in
  schedule_read ~pos:0

(* The answers of a client that does not read them are kept in memory: beyond
   this number, its connection is closed. A page waits for a few at a time. *)
let max_unread_answers = 32

let ws_handler ~max_payload_size manager fd rpc_handler sockaddr target wsd =
  let unread = ref 0 in
  let send write =
    (* the client may leave before its answer *)
    if not (Wsd.is_closed wsd) then
      if !unread >= max_unread_answers then Wsd.close wsd
      else (
        incr unread;
        write ();
        Wsd.flushed wsd (fun () -> decr unread))
  in
  let on_read content =
    if not (Wsd.is_closed wsd) then (
      Fd_manager.ping manager fd;
      Lwt.dont_wait
        (fun () ->
          rpc_handler sockaddr target content >|= fun response ->
          let len = String.length response in
          let response = Bigstringaf.of_string ~off:0 ~len response in
          send (fun () -> Wsd.schedule wsd ~kind:`Text response ~off:0 ~len))
        (log_ws_handler_exn sockaddr))
  in
  let frame ~opcode ~is_fin ~len payload =
    if not is_fin then (
      Logs.info (fun k ->
          k "The RPC server does not support fragmented message yet.");
      Wsd.close wsd)
    else
      match (opcode : Httpun_ws.Websocket.Opcode.t) with
      | #Httpun_ws.Websocket.Opcode.standard_non_control ->
          (* the largest lengths of the protocol are read as negative *)
          if len < 0 || len > max_payload_size then (
            Logs.info (fun k -> k "Too long message");
            Wsd.close wsd)
          else read_full_payload ~total:len payload on_read
      | `Connection_close -> Wsd.close wsd
      | `Ping -> send (fun () -> Wsd.send_pong wsd)
      | `Pong | `Other _ -> ()
  in
  (* The client left, with or without a closing frame, or the connection
     failed. The socket is released once the writer is closed; an exception
     raised here would end the server. *)
  let eof ?error:_ () = Wsd.close wsd in
  { Httpun_ws.Websocket_connection.frame; eof }

module Request = Httpun.Request

(* The HTTP request handler only accepts upgrade request to the WebSocket
   protocol. *)
let http_request_handler ws_handler sockaddr
    (reqd : Httpun.Reqd.t Gluten.Reqd.t) =
  let Httpun.Request.{ target; _ } = Reqd.request reqd.reqd in
  Logs.info (fun k ->
      k "Ask for upgrading connection by %a on target %S" Util.pp_sockaddr
        sockaddr target);
  let handler () =
    let ws_conn =
      Httpun_ws.Server_connection.create_websocket (ws_handler sockaddr target)
    in
    reqd.upgrade (Gluten.make (module Httpun_ws.Server_connection) ws_conn)
  in
  match
    Httpun_ws.Handshake.respond_with_upgrade ~sha1:Util.sha1 reqd.reqd handler
  with
  | Ok () ->
      Logs.info (fun k ->
          k "Successful upgrade by %a" Util.pp_sockaddr sockaddr)
  | Error e ->
      (* We immediately close the connection if the client does not pass
         scrunity. *)
      Logs.info (fun k ->
          k "Handshake failed by %a:@ %s" Util.pp_sockaddr sockaddr e);
      let headers = Httpun.Headers.of_list [ ("Connection", "close") ] in
      let response = Response.create ~headers `Bad_request in
      Reqd.respond_with_string reqd.reqd response e

(* In case of HTTP error, we simply return the error to the client. An exception
   only concerns the log. *)
let http_error_handler sockaddr ?request:_ error handle =
  let message =
    match error with
    | `Exn exn ->
        Logs.err (fun k ->
            k "Exception raised while answering %a:@ %a" Util.pp_sockaddr
              sockaddr Util.pp_exn exn);
        Status.to_string `Internal_server_error
    | (#Status.client_error | #Status.server_error) as error ->
        Status.to_string error
  in
  let body = handle Headers.empty in
  Body.Writer.write_string body message;
  Body.Writer.close body

(* If an exception reaches this handler, it should indicate an error while
   establishing the server socket. This is considered an unrecoverable error,
   and the program must terminate. Any other exceptions should be treated as
   bugs, as they should have been handled earlier. *)
let log_server_exn exn =
  Logs.err (fun k -> k "Uncaught exception in the server:@ %a" Util.pp_exn exn);
  raise exn

let resolve_addr interface port =
  Lwt_unix.getaddrinfo interface (Int.to_string port)
    [ Unix.(AI_FAMILY PF_INET) ]

let start ~interface ~port ?max_connection ?idle_timeout ?task_timeout
    ?(tls = false) ?certfile ?keyfile ?max_payload_size user_handler =
  let create_connection_handler =
    match (tls, certfile, keyfile) with
    | true, Some certfile, Some keyfile ->
        fun request_handler ->
          S.TLS.create_connection_handler_with_default ~certfile ~keyfile
            ?config:None ~request_handler ~error_handler:http_error_handler
    | false, _, _ ->
        fun request_handler ->
          S.create_connection_handler ?config:None ~request_handler
            ~error_handler:http_error_handler
    | _ -> Fmt.invalid_arg "start"
  in
  let task_timeout = Option.value ~default:0. task_timeout in
  let max_payload_size = Option.value ~default:max_int max_payload_size in
  let connection_handler fd_manager sockaddr fd =
    if%lwt Fd_manager.add fd_manager fd then
      let request_handler =
        http_request_handler
        @@ ws_handler ~max_payload_size fd_manager fd
        @@ rpc_handler ~task_timeout @@ user_handler
      in
      try%lwt
        Util.protect
          ~finally:(fun () ->
            let%lwt () = Fd_manager.close fd_manager fd in
            Logs_lwt.info (fun k ->
                k "Close connection of %a" Util.pp_sockaddr sockaddr))
          (fun () -> create_connection_handler request_handler sockaddr fd)
      with exn ->
        (* Exceptions can be raised in the client connection handler itself if
           the connection or the TLS negotiation fail. Any other exceptions
           should be treated as bugs, as they should have been handled
           earlier. *)
        Logs_lwt.info (fun k ->
            k "Uncaught exception raised in connection handler of %a:@ %a"
              Util.pp_sockaddr sockaddr Util.pp_exn exn)
    else
      Logs_lwt.info (fun k ->
          k "Refused the connection from %a" Util.pp_sockaddr sockaddr)
  in

  let fd_manager = Fd_manager.make ?max_connection ?idle_timeout () in
  Fd_manager.loop fd_manager;
  Lwt.dont_wait
    (fun () ->
      match%lwt resolve_addr interface port with
      | Unix.{ ai_addr = sockaddr; _ } :: _ ->
          (* FIXME: It seems there is a bug in lwt_ppx with type annotations.
             We should write:
             ```ocaml
             let%lwt (_ : Lwt_io.server) = ...
             ```
             See issue https://github.com/ocsigen/lwt/issues/1085
          *)
          let%lwt server =
            Lwt_io.establish_server_with_client_socket ~no_close:true sockaddr
              (connection_handler fd_manager)
          in
          let _ : Lwt_io.server = server in
          Logs_lwt.info (fun k ->
              k "Server listening on %a..." Util.pp_sockaddr sockaddr)
      | _ -> Logs_lwt.err (fun k -> k "Cannot resolve %s:%d..." interface port))
    log_server_exn
