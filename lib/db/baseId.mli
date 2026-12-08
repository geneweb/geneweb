(** Identity of the numbering of the persons and families of a base, in the file
    {i base_id} of its directory.

    It changes when the persons and families may be numbered anew: a base built
    from scratch (gwc, ged2gwb) or garbage collected (gwgc). A rewrite of the
    base that keeps their numbers (consang, gwfixbase) keeps it. What is built
    from the numbers of a base, as the notes corpus of [m=NOTES_SEARCH], records
    it and is outdated when it changes. *)

val read : string -> string option
(** [read bpath] is the identity of the base of directory [bpath], [None] if it
    has none (base written by an earlier version). *)

val renew : string -> string
(** [renew bpath] gives the base of directory [bpath] a new identity, and
    returns it. *)

val ensure : string -> string
(** [ensure bpath] is the identity of the base of directory [bpath], given one
    first if it has none. *)
