(** Limits the attempts to guess a password: after 10 failures from the same
    address within 15 minutes, its logins are refused until the oldest failure
    is past this delay. The sessions already opened are not affected.

    The failures are kept in the file [login_failures] of the cnt directory. *)

val blocked : float -> string -> bool
(** [blocked tm addr] tells if a login from the client address [addr] has to be
    refused at time [tm], without looking at its password. *)

val record : float -> string -> string -> unit
(** [record tm addr user] logs and records a login failure of [user] from the
    client address [addr] at time [tm]. *)
