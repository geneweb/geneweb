val print :
  Config.config -> Geneweb_db.Driver.base -> Geneweb_db.Driver.person -> unit
(** [print conf base p] displays the form [m=DEATH_STATUS]: the relatives of [p]
    whose death is not known, [p] included, up to the degree of kinship [v] (4
    by default), with their spouses ({!CousinsDisplay.relatives}). Each one is
    given with a choice, left on "don't know", between alive, dead and "of
    course dead". Are left out the unknown persons "? ?", those having an event
    that attests their death and those proven dead by their dates or their
    family ({!Lifespan.proven_dead}), which gwfixbase [-infer-death] records. *)

val print_ok :
  Config.config -> Geneweb_db.Driver.base -> Geneweb_db.Driver.person -> unit
(** [print_ok conf base p] records the choices sent by the form of {!print},
    then displays it again with a notification of their number. The relatives
    are searched again: a choice is recorded only for a person still listed,
    under the same index and key, so neither a change made by another wizard nor
    a rebuild of the base in the meantime gives a status to the wrong person.
    Each person modified has its line in the history ([mp]) and its revision. *)
