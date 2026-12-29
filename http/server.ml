(* Copyright (c) 1998-2007 INRIA *)

let src = Logs.Src.create ~doc:"HTTP" "HTTP"

let timestamp_tag : unit Logs.Tag.def =
  Logs.Tag.def "timestamp" ~doc:"POSIX timestamp" Fmt.nop

let timestamp = Logs.Tag.(empty |> add timestamp_tag ())

module Log = (val Logs.src_log src : Logs.LOG)
module Wsa = Geneweb_wsa

type handler = unit -> Unix.sockaddr * string list -> string -> string -> unit

(* global parameters set by command arguments *)
let stop_server = ref "STOP_SERVER"

(* state of a connection request *)
let connection_closed = ref false
let wserver_sock = ref Unix.stdout
let wserver_oc = ref stdout

(* functions to access the connection state *)
let wsocket () = !wserver_sock
let woc () = !wserver_oc
let wflush () = flush !wserver_oc
let cgi = ref false

let skip_possible_remaining_chars fd =
  let b = Bytes.create 4096 in
  let deadline = Unix.gettimeofday () +. 30.0 in
  try
    let rec loop () =
      match Unix.select [ fd ] [] [] 5.0 with
      | [ _ ], [], [] ->
          let len = Unix.read fd b 0 (Bytes.length b) in
          if len > 0 && Unix.gettimeofday () < deadline then loop ()
      | _ -> ()
    in
    loop ()
    (* Read on https://utcc.utoronto.ca/~cks/space/blog/unix/AcceptErrnoProblem:
       These days accept() is standardized to return ECONNABORTED instead of
       ECONNRESET in these circumstances, although this may not be universal.
    *)
  with Unix.Unix_error (Unix.(ECONNRESET | ECONNABORTED), _, _) -> ()

(* The channel is closed even if the client is gone: [flush] then fails with
   ECONNRESET and [shutdown] with ENOTCONN, and a worker, which serves many
   requests, would lose a file descriptor each time. SIGPIPE is ignored
   meanwhile, as closing the channel tries to flush it again. *)
let close_connection () =
  if not !connection_closed then (
    connection_closed := true;
    let sigpipe =
      if Sys.unix then Some (Sys.signal Sys.sigpipe Sys.Signal_ignore) else None
    in
    (try
       wflush ();
       Unix.shutdown !wserver_sock Unix.SHUTDOWN_SEND;
       skip_possible_remaining_chars !wserver_sock
     with _ -> ());
    close_out_noerr !wserver_oc;
    Option.iter (Sys.set_signal Sys.sigpipe) sigpipe)

let printnl () = output_string !wserver_oc "\013\010"

type printing_state = Nothing | Status | Contents

let printing_state = ref Nothing

(* Sent with every response: the browser does not guess another type than the
   one of a file, and gives the other sites the origin of a page, not its URL. *)
let default_headers =
  [
    "X-Content-Type-Options: nosniff";
    "Referrer-Policy: strict-origin-when-cross-origin";
  ]

let deferred_headers = ref default_headers

let take_deferred_headers () =
  let l = List.rev !deferred_headers in
  deferred_headers := [];
  l

let http status =
  if !printing_state <> Nothing then failwith "HTTP Status already sent";
  printing_state := Status;
  if status <> Code.OK || not !cgi then (
    let answer = Code.to_string status in
    if !cgi then (
      output_string !wserver_oc "Status: ";
      output_string !wserver_oc answer)
    else (
      output_string !wserver_oc "HTTP/1.0 ";
      output_string !wserver_oc answer);
    printnl ());
  List.iter
    (fun s ->
      output_string !wserver_oc s;
      printnl ())
    (take_deferred_headers ())

let header s =
  if !printing_state <> Status then
    if !printing_state = Nothing then http Code.OK
    else failwith "Cannot write HTTP headers: page contents already started";
  output_string !wserver_oc s;
  printnl ()

let defer_header s =
  match !printing_state with
  | Nothing -> deferred_headers := s :: !deferred_headers
  | Status -> header s
  | Contents ->
      Log.warn (fun k ->
          k "Deferred header dropped, contents already started: %s" s)

let printf fmt =
  if !printing_state <> Contents then (
    if !printing_state = Nothing then http Code.OK;
    printnl ();
    printing_state := Contents);
  Printf.fprintf !wserver_oc fmt

let print_string s =
  if !printing_state <> Contents then (
    if !printing_state = Nothing then http Code.OK;
    printnl ();
    printing_state := Contents);
  output_string !wserver_oc s

let http_redirect_temporarily url =
  http Code.Moved_Temporarily;
  output_string !wserver_oc "Location: ";
  output_string !wserver_oc url;
  printnl ();
  printnl ();
  wflush ()

let buff = ref (Bytes.create 80)

let store len x =
  if len >= Bytes.length !buff then
    buff := Bytes.extend !buff 0 (Bytes.length !buff);
  Bytes.set !buff len x;
  succ len

let get_buff len = Bytes.sub_string !buff 0 len

exception Payload_too_large of int

(* 256 KiB for the request line and the headers *)
let max_header_size = 262_144

(* 32 MiB for the forms without file *)
let max_form_size = 33_554_432

let get_request strm =
  let rec loop acc total len =
    if total > max_header_size then raise (Payload_too_large total);
    match Stream.peek strm with
    | Some '\010' ->
        Stream.junk strm;
        if len = 0 then List.rev acc
        else loop (get_buff len :: acc) (total + 1) 0
    | Some '\013' ->
        Stream.junk strm;
        loop acc (total + 1) len
    | Some c ->
        Stream.junk strm;
        loop acc (total + 1) (store len c)
    | None -> if len = 0 then List.rev acc else List.rev (get_buff len :: acc)
  in
  loop [] 0 0

let read_content strm len =
  let buf = Buffer.create (min len 65536) in
  for _ = 1 to len do
    Buffer.add_char buf (Stream.next strm)
  done;
  Buffer.contents buf

let get_request_and_content ?max_content ?(on_headers = ignore) strm =
  let request = get_request strm in
  on_headers ();
  let max_content =
    let multipart =
      String.starts_with ~prefix:"multipart/form-data"
        (Header.extract_param "content-type: " '\n' request)
    in
    if multipart then max_content
    else
      Some (min max_form_size (Option.value ~default:max_form_size max_content))
  in
  let content =
    match
      int_of_string_opt (Header.extract_param "content-length: " ' ' request)
    with
    | None -> ""
    | Some len when len <= 0 -> ""
    | Some len -> (
        match max_content with
        | Some limit when len > limit -> raise (Payload_too_large len)
        | Some _ | None -> read_content strm len)
  in
  (request, content)

let timeout_handler ~timeout _ =
  try
    if !printing_state = Nothing then http Code.OK;
    if !printing_state <> Contents then (
      output_string !wserver_oc "Content-type: text/html; charset=iso-8859-1";
      printnl ();
      printnl ();
      printf "<head><title>Time out</title></head>\n";
      printf "<body>");
    printf "<h1>Time out</h1><p>Computation time > %d second(s)</p></body>"
      timeout;
    wflush ();
    exit 0
  with Sys_error _ ->
    (* The client may close the connection before reaching the time limit.
       In this case, we cannot print the timeout message to the socket but
       this is not an error and we must exit normally, even in no-fork mode. *)
    exit 0

let treat_connection ?max_request_size ?on_headers callback client_addr
    client_socket =
  printing_state := Nothing;
  deferred_headers := default_headers;
  let strm = Stream.of_channel (Unix.in_channel_of_descr client_socket) in
  match
    get_request_and_content ?max_content:max_request_size ?on_headers strm
  with
  | exception Payload_too_large len ->
      let from =
        match client_addr with
        | Unix.ADDR_INET (a, _) -> Unix.string_of_inet_addr a
        | Unix.ADDR_UNIX s -> s
      in
      Log.warn (fun k ->
          k ~tags:timestamp "Request of %d bytes from %s refused: too large."
            len from);
      http Code.Payload_Too_Large;
      header "Content-type: text/plain; charset=utf-8";
      header "Connection: close";
      print_string "Request too large.";
      wflush ()
  | request, query ->
      let path, query =
        let url =
          match Header.extract_param "GET /" ' ' request with
          | "" -> Header.extract_param "POST /" ' ' request
          | str -> str
        in
        match String.index_opt url '?' with
        | None -> (url, query)
        | Some i ->
            let q = String.sub url (i + 1) (String.length url - i - 1) in
            let multipart =
              String.starts_with ~prefix:"multipart/form-data"
                (Header.extract_param "content-type: " '\n' request)
            in
            ( String.sub url 0 i,
              if query = "" then q
              else if multipart then query
              else q ^ "&" ^ query )
      in
      callback () (client_addr, request) path query

(* An unexpected exception ends the request, not the server. *)
let report_exception exn =
  let bt = Printexc.get_backtrace () in
  Log.err (fun k ->
      k ~tags:timestamp "Request failed: %s@ %s" (Printexc.to_string exn) bt);
  try
    if !printing_state = Nothing then (
      http Code.Internal_Server_Error;
      header "Content-type: text/plain; charset=utf-8";
      header "Connection: close";
      print_string "Internal server error.");
    wflush ()
  with _ -> ()

let check_stopping () =
  if Sys.file_exists !stop_server then (
    Log.err (fun k -> k "Server stopped by presence of file %s.\n" !stop_server);
    Log.err (fun k -> k "Remove that file to allow servers to run again.");
    exit 0)

let spawn_worker () =
  let fd_in, fd_out = Unix.pipe ~cloexec:false () in
  let env = Array.append (Unix.environment ()) [| "WSERVER=worker" |] in
  match
    Unix.create_process_env Sys.argv.(0) Sys.argv env fd_in Unix.stdout
      Unix.stderr
  with
  | pid ->
      Unix.close fd_in;
      (pid, Unix.out_channel_of_descr fd_out)
  | exception exn ->
      Unix.close fd_in;
      Unix.close fd_out;
      raise exn

let accept_connection_windows socket =
  let client_socket, addr = Unix.accept ~cloexec:true socket in
  check_stopping ();
  try
    let pid, oc, pi =
      Fun.protect
        ~finally:(fun () -> Unix.close client_socket)
        (fun () ->
          Unix.setsockopt client_socket Unix.SO_KEEPALIVE true;
          let pid, oc = spawn_worker () in
          (pid, oc, Wsa.Protocol_info.duplicate_socket client_socket pid))
    in
    Fun.protect
      ~finally:(fun () -> close_out_noerr oc)
      (fun () ->
        Out_channel.set_binary_mode oc true;
        output_value oc addr;
        output_value oc pi);
    ignore (Unix.waitpid [] pid : int * Unix.process_status)
  with Unix.Unix_error _ as exn ->
    Log.err (fun k ->
        k ~tags:timestamp "Request dropped: %s" (Printexc.to_string exn))

let accept_connections_windows socket =
  while true do
    try accept_connection_windows socket with
    | Unix.Unix_error (Unix.ECONNRESET, "accept", _) as e ->
        Log.info (fun k -> k "%s" (Printexc.to_string e))
    | Sys_error msg as e when msg = "Broken pipe" ->
        Log.info (fun k -> k "%s" (Printexc.to_string e))
  done

(* Set a Unix signal with a timeout around the execution of the function [f].
   The signal is properly cleared even if the function [f] raises an exception.

   Since a process can have only one active alarm signal at a time, this
   function should be used only once per fork of the web server.

   This function is supported only on Unix. *)
let with_timeout ~timeout handler f =
  assert Sys.unix;
  if timeout > 0 then (
    Sys.set_signal Sys.sigalrm (Sys.Signal_handle handler);
    let finally () = ignore (Unix.alarm 0 : int) in
    let g () =
      ignore (Unix.alarm timeout : int);
      f ()
    in
    Fun.protect ~finally g)
  else f ()

(* In seconds. A client which sends nothing, or slowly, does not hold a worker
   for the time allowed to compute a page. *)
let headers_timeout = 10

exception Headers_timeout

let accept_connection_unix ~timeout ?max_request_size callback socket pid =
  let client_socket, client_addr = My_unix.accept_noeintr socket in
  Log.debug (fun k -> k "Worker %d got a job" pid);
  Unix.setsockopt client_socket Unix.SO_KEEPALIVE true;
  connection_closed := false;
  wserver_sock := client_socket;
  wserver_oc := Unix.out_channel_of_descr client_socket;
  Fun.protect ~finally:close_connection @@ fun () ->
  let reading_headers = ref (timeout > headers_timeout) in
  let handler n =
    if !reading_headers then raise Headers_timeout
    else timeout_handler ~timeout n
  in
  let on_headers () =
    if !reading_headers then (
      reading_headers := false;
      ignore (Unix.alarm timeout : int))
  in
  with_timeout ~timeout handler @@ fun () ->
  if !reading_headers then ignore (Unix.alarm headers_timeout : int);
  try
    treat_connection ?max_request_size ~on_headers callback client_addr
      client_socket
  with
  | Headers_timeout ->
      Log.debug (fun k -> k "Worker %d: no request received in time" pid)
  | Unix.Unix_error (Unix.EMFILE, _, _) as exn ->
      report_exception exn;
      raise exn
  | exn -> report_exception exn

let accept_connections_unix ~timeout ?max_request_size ~n_workers callback
    socket =
  if n_workers > 0 then
    Pool.start n_workers
      (accept_connection_unix ~timeout ?max_request_size callback socket)
  else
    (* We avoid forking in the case, which is helpful for debugging. *)
    while true do
      accept_connection_unix ~timeout ?max_request_size callback socket
        (Unix.getpid ())
    done

let accept_connections ~timeout ?max_request_size ~n_workers callback socket =
  if Sys.unix then
    accept_connections_unix ~timeout ?max_request_size ~n_workers callback
      socket
  else accept_connections_windows socket

let resolve_addr ?addr port =
  let port = string_of_int port in
  let hints = [ Unix.AI_SOCKTYPE Unix.SOCK_STREAM ] in
  match addr with
  | Some a -> Unix.getaddrinfo a port hints
  | None -> Unix.getaddrinfo "" port (Unix.AI_PASSIVE :: hints)

let pp_sockaddr ppf s =
  match s with
  | Unix.ADDR_UNIX _ ->
      (* Cannot happen as these addresses are discarded in [try_addresses]. *)
      assert false
  | ADDR_INET (a, p) ->
      let addr = Unix.string_of_inet_addr a in
      if Unix.is_inet6_addr a then Fmt.pf ppf "[%s]:%d" addr p
      else Fmt.pf ppf "%s:%d" addr p

let enable_dual_stack ai_addr socket =
  match ai_addr with
  | Unix.ADDR_INET (a, _) when a = Unix.inet6_addr_any ->
      Unix.setsockopt socket Unix.IPV6_ONLY false
  | _ -> ()

let try_addresses l =
  let rec loop l =
    match l with
    | Unix.{ ai_family = Unix.PF_UNIX; _ } :: l -> loop l
    | Unix.{ ai_family; ai_socktype; ai_addr; _ } :: l -> (
        match Unix.socket ai_family ai_socktype 0 with
        | exception Unix.Unix_error (e, _, _) ->
            Log.debug (fun k ->
                k "failed to create socket for %a: %s" pp_sockaddr ai_addr
                  (Unix.error_message e));
            loop l
        | socket -> (
            Unix.setsockopt socket Unix.SO_REUSEADDR true;
            enable_dual_stack ai_addr socket;
            match Unix.bind socket ai_addr with
            | exception Unix.Unix_error (e, _, _) ->
                Log.debug (fun k ->
                    k "failed to bind socket to %a: %s" pp_sockaddr ai_addr
                      (Unix.error_message e));
                Unix.close socket;
                loop l
            | () -> Some (ai_addr, socket)))
    | [] -> None
  in
  loop l

let is_lan_candidate = function
  | Unix.ADDR_INET (a, _) when not (Unix.is_inet6_addr a) ->
      a <> Unix.inet_addr_any
      && not (String.starts_with ~prefix:"127." (Unix.string_of_inet_addr a))
  | _ -> false

let lan_urls port =
  match resolve_addr ~addr:(Unix.gethostname ()) port with
  | exception Unix.Unix_error (_, _, _) -> []
  | l ->
      List.filter_map
        (fun Unix.{ ai_addr; _ } ->
          if is_lan_candidate ai_addr then
            Some (Fmt.str "http://%a" pp_sockaddr ai_addr)
          else None)
        l
      |> List.sort_uniq String.compare

let pp_urls = Fmt.vbox (Fmt.list ~sep:Fmt.cut Fmt.string)

let pp_url ppf s =
  match Unix.getnameinfo s [ NI_NAMEREQD ] with
  | { ni_hostname; _ } -> Fmt.pf ppf "http://%a (%s)" pp_sockaddr s ni_hostname
  | exception Not_found -> Fmt.pf ppf "http://%a" pp_sockaddr s

let windows_worker ?max_request_size callback =
  In_channel.set_binary_mode stdin true;
  let addr = input_value stdin in
  let client_socket = Wsa.Protocol_info.to_socket @@ input_value stdin in
  let oc = Unix.out_channel_of_descr client_socket in
  wserver_sock := client_socket;
  wserver_oc := oc;
  let shutdown () =
    try
      wflush ();
      Unix.shutdown client_socket Unix.SHUTDOWN_SEND;
      skip_possible_remaining_chars client_socket;
      Unix.shutdown client_socket Unix.SHUTDOWN_RECEIVE;
      close_out oc
    with _ -> ()
  in
  Fun.protect ~finally:shutdown (fun () ->
      try
        ignore (treat_connection ?max_request_size callback addr client_socket)
      with
      | Sys_error _ as e -> Log.info (fun k -> k "%s" (Printexc.to_string e))
      | exn -> report_exception exn)

let start ?addr ~port ?(timeout = 0) ?max_request_size ~max_pending_requests
    ~n_workers callback =
  match Sys.getenv "WSERVER" with
  | exception Not_found -> (
      check_stopping ();
      match resolve_addr ?addr port with
      | (exception _) | [] ->
          (* TODO: move this code in `gwd.ml` *)
          Log.err (fun k ->
              k "Cannot resolve the interface %a:%i."
                Fmt.(option ~none:(const string "any") string)
                addr port);
          exit 2
      | l -> (
          match try_addresses l with
          | None ->
              (* TODO: move this code in `gwd.ml` *)
              Log.err (fun k ->
                  k "Cannot bind any interface for %a:%i."
                    Fmt.(option ~none:(const string "any") string)
                    addr port);
              exit 2
          | Some (addr, socket) ->
              Unix.listen socket max_pending_requests;
              (match addr with
              | Unix.ADDR_INET (a, p)
                when a = Unix.inet6_addr_any || a = Unix.inet_addr_any ->
                  Log.info (fun k ->
                      k ~tags:timestamp
                        "The server listens on every network interface.");
                  Log.info (fun k ->
                      k "Ready on %a" pp_urls
                        (Printf.sprintf "http://127.0.0.1:%d" p :: lan_urls p))
              | _ ->
                  Log.info (fun k ->
                      k ~tags:timestamp "Ready on %a." pp_url addr));
              if n_workers = 0 then
                ignore @@ Sys.signal Sys.sigpipe Sys.Signal_ignore;
              accept_connections ~timeout ?max_request_size ~n_workers callback
                socket))
  | _ ->
      windows_worker ?max_request_size callback;
      exit 0

module Pool = Pool
