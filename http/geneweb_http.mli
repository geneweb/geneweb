(* Copyright (c) 1998-2007 INRIA *)

module Code : sig
  type status =
    | OK (* 200 *)
    | Moved_Temporarily (* 302 *)
    | Bad_Request (* 400 *)
    | Unauthorized (* 401 *)
    | Forbidden (* 403 *)
    | Not_Found (* 404 *)
    | Conflict (* 409 *)
    | Payload_Too_Large (* 413 *)
    | Unsupported_Media_Type (* 415 *)
    | Internal_Server_Error (* 500 *)
    | Service_Unavailable (* 503 *)

  val status_code : status -> int
  val pp : status Fmt.t
  val to_string : status -> string
end

module Header : sig
  val extract_param : string -> char -> string list -> string
  (** [extract_param name stopc request] can be used to extract some parameter
      from a browser [request] (list of strings); [name] is a string which
      should match the beginning of a request line, [stopc] is a character
      ending the request line. For example, the string request has been obtained
      by: [extract_param "GET /" ' ']. Answers the empty string if the parameter
      is not found. *)

  val extract_params : string -> char -> string list -> string list
  (** Like [extract_param], but returns the values of all the lines starting
      with [name], in request order. A header field may be repeated; for
      list-valued fields (X-Forwarded-For...) the occurrences form one list. *)

  val hostname : string -> string
  (** [hostname host] is the value [host] of a Host header in lower case and
      without its port. An IPv6 address keeps its brackets. *)

  val is_local_host : string -> bool
  (** [is_local_host host] tells whether [host], given by {!hostname}, is an IP
      address, the name of this computer or a name of the local network: no site
      of the Internet can have it. A site may make its own name point to a
      computer of the local network (DNS rebinding), where the browser then
      takes the pages for those of the site. No host, as sent by no browser, is
      taken as local. *)
end

module Connection : sig
  type t

  val of_out_channel : cgi:bool -> Out_channel.t -> t

  val close : t -> unit
  (** Closes the current socket *)

  val is_cgi : t -> bool

  val woc : t -> out_channel
  (** Return the out_channel associated to the socket *)

  val wsocket : t -> Unix.file_descr
  (** Returns the last used socket *)

  val pp_sockaddr : Format.formatter -> Unix.sockaddr -> unit
  (** Formats an [ADDR_INET] as [ip:port], bracketing the address when it is
      IPv6. Must not be called with [ADDR_UNIX]. *)

  val is_lan_candidate : Unix.sockaddr -> bool
  (** [true] for a non-loopback, non-wildcard IPv4 [ADDR_INET]; [false] for
      IPv6, [ADDR_UNIX], the loopback, and the wildcard address. *)

  val wflush : t -> unit
  (** Flushes the content of the current socket *)
  (* To flush page contents print. *)

  val header : t -> string -> unit
  (** Prints a header; cannot be called if part of content part already has been
      sent *)

  val http : t -> Code.status -> unit
  (** [Output.status conf answer] sends the http header where [answer]
      represents the answer status. *)

  val defer_header : t -> string -> unit
  (** [defer_header conn h] queues the header line [h] to be sent with the
      response, right after its status line, whatever that status is. Unlike
      [header], it does not commit the response to [200 OK]: the request handler
      can still choose the status (404, 401, redirect...). If the status has
      already been sent, [h] is written immediately. *)

  val take_deferred_headers : t -> string list
  (** Returns and clears the headers queued by [defer_header] that have not been
      sent yet. For output paths that write the status line themselves instead
      of calling [http]. *)

  val http_redirect_temporarily : t -> string -> unit
  (** [Output.status conf_redirect url] sends the http header where [url]
      represents the Location where the request needs to be redirected. *)

  val printf : t -> ('a, out_channel, unit) format -> 'a
  (** Formatter printing in the out channel associated to the connected socket
  *)
  (* To be called to print page contents. *)

  val print_string : t -> string -> unit
  (** Prints a string in the out channel associated to the socket *)
  (* To be called to print page contents. *)
end

module Server : sig
  type handler =
    Connection.t -> Unix.sockaddr * string list -> string -> string -> unit

  val timestamp_tag : unit Logs.Tag.def

  val start :
    ?addr:string ->
    port:int ->
    ?timeout:int ->
    ?max_request_size:int ->
    max_pending_requests:int ->
    n_workers:int ->
    handler ->
    unit
  (** [Wserver.start ~secret_salt ?addr ~port ?timeout ~n_workers callback]
      starts a HTTP 1.1 server that listens on the address [addr] and port
      [port].

      On Unix, worker jobs managed by [n_workers] workers have a time limit of
      [timeout]. If [timeout] is [0], there is no limit. This is the default.

      The [max_pending_requests] argument specified the maximum number of
      pending requests that the server can store. If the queue is full, new
      requests are ignored until space becomes available.

      A request whose [Content-Length] exceeds [max_request_size] bytes is
      answered with [413 Payload Too Large] and logged; its content is not read
      and [callback] is not invoked. Without [max_request_size], there is no
      limit.

      When a client connects, [callback] is invoked with the arguments
      [(addr, request) path query] where:
      - [addr] is the client address,
      - [request] is the client request,
      - [path] is the path of the request,
      - [query] is the query content.

      Listening on ports < 1024 may require root privileges. *)

  (* To print an http header line *)

  exception Payload_too_large of int
  (** Raised by [get_request_and_content] with the [Content-Length] of the
      refused request, or the size read of its headers. *)

  val get_request_and_content :
    ?max_content:int ->
    ?on_headers:(unit -> unit) ->
    char Stream.t ->
    string list * string
  (** [get_request_and_content ?max_content ?on_headers strm] returns the header
      lines and the content of the request read from the stream [strm] of a
      socket. [on_headers] is called between the two.

      @raise Payload_too_large
        if the [Content-Length] of the request exceeds [max_content] bytes, or
        32 MiB for a request which is not [multipart/form-data], or if its
        headers exceed 256 KiB. The rest of the request is then left unread. *)

  val stop_server : string ref
  (** Name of the file whose presence tells the server to stop (at least one
      request is necessary to unfreeze the server to make it check that this
      file exits. Default "STOP_SERVER". Can have relative or absolute path. *)

  (* Example:

    - Source program "foo.ml":
         Wserver.f
           (fun _ -> prerr_endline)
           None 2371 60 None
           (fun _ s _ ->
              Output.status conf Wserver.OK;
              Output.print_sstring conf "You said: %s...\n" s);;
    - Compilation:
         ocamlc -custom unix.cma -cclib -lunix wserver.cmo foo.ml
    - Run:
         ./a.out
    - Launch a Web browser and open the location:
         http://localhost:2368/hello   (but see the remark below)
    - You should see a new page displaying the text:
         You said: hello...

   Possible problem: if the browser says that it cannot connect to
       "localhost:2368",
   try:
       "localhost.domain:2368" (the domain where your machine is)
       "127.0.0.1:2368"
       "machine:2368"          (your machine name)
       "machine.domain:2368"   (your machine name)
       "addr:2368"             (your machine internet address)
*)
end
