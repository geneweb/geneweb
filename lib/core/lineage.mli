(** Distinct ancestors and descendants of every person of a base, counted on
    flat arrays of the persons read once.

    The persons named "? ?" are traversed but not counted, as by {!Inbreeding}.
*)

type t

val make : Geneweb_db.Driver.base -> t
(** [make base] reads the parents of every person of [base] (ascends and couples
    are best loaded) and indexes the children of each. *)

val ancestors : t -> Geneweb_db.Driver.iper -> int * int
(** [ancestors l ip] is the number of distinct ancestors of [ip] and the number
    of those reached through several of its children or its own parents: its
    implexes. *)

val descendants : t -> Geneweb_db.Driver.iper -> int
(** [descendants l ip] is the number of distinct descendants of [ip]. *)

val compute : ?progress:(int -> int -> unit) -> Geneweb_db.Driver.base -> unit
(** [compute base] writes to the index of the consanguinities the implexes, the
    distinct ancestors and descendants of every person, with the generations of
    their longest lines, and dates the count. The ancestors are counted once per
    family, shared by its children. [progress done total] follows the
    computation. *)
