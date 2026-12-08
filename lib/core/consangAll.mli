(* Copyright (c) 2006-2007 INRIA *)

val compute : ?verbosity:int -> ?write_to_disk:bool -> Gwdb.base -> bool -> bool
(** [compute ?verbosity ?write_to_disk base from_scratch]
    [?verbosity] may be 0, 1 or 2 (default is 2).
    [?write_to_disk] specifies whether committed patches should be written
    to disk files (default is true).
    Compute consanguinity for each person in the base. If [from_scratch] is set then recompute
    consanguinity for entire database.
    Return [true] if base has been patched, [false] otherwise.
*)
