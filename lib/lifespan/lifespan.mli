(** Persons proven dead, or presumed alive, from the dates of the base.

    An imprecise date counts by its bounds ([Date.gregorian_interval]): "after"
    has no latest day and "before" no first day, "or" and "between" extend from
    the first to the last of their dates, "about" and "perhaps" are widened by
    10 years on both sides. A date given by its year or month only counts from
    its first to its last day, and a partial date of another calendar is
    converted. A text date proves nothing. *)

val max_age : int
(** Age in years beyond which a person is dead (125). *)

val older_than : today:Adef.dmy -> int -> Adef.cdate -> bool
(** [older_than ~today years cd] tells whether [cd] is certainly more than
    [years] years ago; [false] without date. *)

val dead_by_dates :
  ?age:int ->
  today:Adef.dmy ->
  birth:Adef.cdate ->
  baptism:Adef.cdate ->
  unit ->
  bool
(** [dead_by_dates ~today ~birth ~baptism ()] tells whether a person born and
    baptised at these dates is certainly more than [age] years old
    ({!val:max_age} by default). Dates that contradict each other (a baptism
    more than a year before the birth, or more than 80 years after it) prove
    nothing. *)

val presumed_alive :
  today:Adef.dmy ->
  max_age:int ->
  birth:Adef.cdate ->
  baptism:Adef.cdate ->
  bool
(** [presumed_alive ~today ~max_age ~birth ~baptism] tells whether a person is
    certainly at most [max_age] years old, from its birth, or its baptism when
    it has no birth date. *)

type t
(** A base and the results already computed on its persons. *)

val make : ?age:int -> today:Adef.dmy -> Geneweb_db.Driver.base -> t
(** [make ~today base] is used by {!proven_dead}, [age] being the number of
    years beyond which a person is dead ({!val:max_age} by default). *)

val proven_dead : t -> Geneweb_db.Driver.person -> bool
(** [proven_dead t p] tells whether [p] is certainly born more than {!max_age}
    years ago, or the [age] given to {!make}.

    The birth or baptism date of [p] decides when it has a latest day, and [p]
    is then never dead because of its family. Otherwise [p] is born at the
    latest:
    - at its own death or burial, at any of its marriages, at the death or
      burial of a spouse;
    - at the birth of each of its children, itself found this way;
    - at the death of its mother, a year after that of its father, when its
      mother was 60 years old or its father 100, their births being found this
      way too, up the ascendants.

    The age of the parents is a limit, not an average: a person whose mother was
    born 150 years ago, or whose parents married 130 years ago, may be alive.

    A date of a person or of a relative is left out when it disagrees with the
    others by more than a year, so that a year mistyped by a century does not
    kill a family: born after it, or before a parent; married, baptised or
    parent more than 80 years after its birth, or a year after its death. A loop
    in the base proves nothing. The death statuses are not read, only the dates.
*)

val proven_dead_nearby : t -> Geneweb_db.Driver.person -> bool
(** Same as {!proven_dead}, going no further than two generations: down to the
    grandchildren, up to the grandparents, brothers and sisters included. *)

val bare_death : Geneweb_db.Driver.person -> bool
(** [bare_death p] tells whether [p] is dead and nothing else is known of it:
    neither date, place, note, source nor witness of its death, nor burial. *)

(** {2 Statistics of the tools}

    A tool may set the status of millions of persons: only their number is
    logged. *)

type tally
(** Number of persons set dead, by former status. *)

val tally : unit -> tally

val count : tally -> Def.death -> unit
(** [count tally death] counts a person whose status was [death]: [NotDead],
    [OfCourseDead] or [DontKnowIfDead]. *)

val total : tally -> int

val summary : tally -> string
(** ["4 persons set dead (2 alive, 1 of course dead, 1 unknown until now)"],
    ["unchanged"] without any. *)
