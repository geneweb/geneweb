(* Copyright (c) 2006-2007 INRIA *)

val compute :
  ?verbosity:int ->
  ?progress:(int -> int -> unit) ->
  Geneweb_db.Driver.base ->
  bool ->
  bool
(** [compute base from_scratch] [?verbosity] may be 0, 1 or 2 (default is 2)
    Compute consanguinity for each person in the base. If [from_scratch] is set
    then recompute consanguinity for entire database; otherwise for the persons
    whose consanguinity is unknown or outdated in the index of the
    consanguinities, those of its journal, whose ancestry changed, and their
    descendants. The coefficients are also written to this index, unrounded,
    their counts of implexes and ancestors cleared, and the index is dated. The
    persons are done in one pass, the ancestors of each before it.
    [progress done total] replaces the progress bar of [verbosity] 1 and the
    counter of [verbosity] 2. Return [true] if base has been patched, [false]
    otherwise. Patches are committed in memory only: the caller must [sync] the
    base when [true] is returned.

    @raise Consang.TopologicalSortError if a person is his own ancestor.
    @raise Sys.Break
      if interrupted, once what is done is committed in memory: a [sync] keeps
      it, and a later [compute] without [from_scratch] goes on from there. *)

val max_consang :
  Geneweb_db.Driver.base -> (float * Geneweb_db.Driver.person) option
(** The highest consanguinity of the base and a person who has it, [None] if
    every consanguinity is 0 or unknown. *)
