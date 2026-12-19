val enabled : (string * string) list -> bool
(** [enabled base_env] is [true] when [oidc_provider_url] is set for the base,
    i.e. OIDC is turned on (even if other required keys are still missing). *)

val valid_p_mod : string -> bool
(** Accept [zz] or one to fifteen lowercase ASCII letter/digit pairs. *)

val cookie_access :
  secret:string ->
  string list ->
  string ->
  (char * string * string * int * string) option
(** Access ([w]/[f], user, username), absolute session deadline ([0] = no
    absolute limit) and preferred [p_mod] (empty when unset) from a valid signed
    OIDC session cookie in [request] for the base, or [None]. [secret] keys the
    cookie's HMAC. *)

val session_timeout : (string * string) list -> int
(** OIDC session lifetime in seconds: [oidc_session_timeout] from the base
    environment when set to a positive integer, otherwise the global
    [login_timeout]. *)

val session_max_age : (string * string) list -> int
(** Absolute OIDC session lifetime in seconds: [oidc_session_max_age] from the
    base environment when set to a positive integer, otherwise [0] (no absolute
    limit). *)

val renew_session :
  Geneweb_http.Connection.t ->
  Geneweb.Config.config ->
  bname:string ->
  acc:char ->
  user:string ->
  username:string ->
  deadline:int ->
  p_mod:string ->
  unit
(** Re-issue the OIDC session cookie with a renewed expiry (sliding session) and
    the unchanged absolute [deadline] and [p_mod], so the idle timeout applies
    to inactivity while the absolute lifetime bounds the session. *)

val handle_mode :
  Geneweb_http.Connection.t -> Geneweb.Config.config -> string option -> bool
(** Handle the OIDC modes (login, callback, logout) and auto-detected callbacks.
    Returns [true] if the request was OIDC and has been handled. *)
