type log = Stdout | Stderr | File of string | Syslog
type plugin = { name : string } [@@unboxed]
type plugins = All | List of plugin list

type t = {
  (* Directories *)
  bases_dir : string;
  gw_prefix : string;
  etc_prefix : string;
  images_prefix : string;
  images_dir : string;
  (* Data management *)
  cache_databases : string list;
  lexicon_files : string list;
  cache_langs : string list;
  particles_file : string option;
  no_lock : bool;
  (* Security *)
  authorization_file : string option;
  login_timeout : int;
  secret_salt : string option;
  wizard_just_friend : bool;
  wizard_password : string option;
  friend_password : string option;
  digest_password : bool;
  allowed_tags_file : string option;
  allowed_addresses : string list;
  allowed_hosts : string list;
  trusted_proxies : Ipaddr.Prefix.t list;
  ban_threshold : (int * int) option;
  (* HTTP server *)
  interface : string;
  redirect_interface : string option;
  port : int;
  connection_timeout : int;
  max_pending_requests : int;
  max_request_size : int;
  n_workers : int;
  cgi : bool;
  daemon : bool;
  (* Web interface *)
  default_lang : string;
  (* Plugin *)
  plugins : plugins;
  (* Tracing & debugging *)
  debug : bool;
  check : bool;
  predictable_mode : bool;
  verbosity : int;
  log : log;
  trace_failed_password : bool;
}

val parse : unit -> t Cmdliner.Cmd.eval_exit
(** [parse ()] parses the [argv] and either produces a structure of type [t] or
    requests an exit, e.g. on [--help], [--version] or a parsing error. *)

(* These default values and parsers are exposed in order to be used by
   the legacy CLI. *)

val default_images_dir : string
val default_connection_timeout : int
val default_login_timeout : int
val default_default_lang : string
val default_verbosity : int
val default_max_pending_requests : int
val default_max_request_size : int
val default_n_workers : int
val default_port : int
