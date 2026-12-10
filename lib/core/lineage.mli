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

type record = Geneweb_db.Driver.iper * int * int
(** A person, a number of persons and of generations. *)

type records = {
  ancestors : record list;
  descendants : record list;
  line : Geneweb_db.Driver.iper * Geneweb_db.Driver.iper * int;
  ancestor_sizes : int array;
  descendant_sizes : int array;
}
(** The ten persons with the most distinct ancestors and descendants, with their
    generations, and the longest line of the base: its first person, its last
    one and its number of generations. A person is not retained when it is an
    ancestor or a descendant of a person retained before it, so that one lineage
    does not fill a list. The persons named "? ?" are not retained.
    [ancestor_sizes.(k)] and [descendant_sizes.(k)] are the numbers of persons,
    "? ?" excepted, with from [10^k] to [10^(k+1) - 1] distinct ancestors and
    descendants. *)

val compute :
  ?progress:(int -> int -> unit) -> Geneweb_db.Driver.base -> records
(** [compute base] writes to the index of the consanguinities the implexes, the
    distinct ancestors and descendants of every person, with the generations of
    their longest lines, and dates the count. The ancestors are counted once per
    family, shared by its children. [progress done total] follows the
    computation. Returns the records of the base. *)
