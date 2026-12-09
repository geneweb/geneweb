(** Inbreeding coefficient and implexes of a person, computed on its ancestry
    and kept in the index of consanguinities ({!Geneweb_db.ConsangIndex}).

    A value is read from the index when it holds one, and the coefficient
    otherwise from the base, as [consang] left it. What is missing or outdated
    is computed on the graph of the ancestors, read once from the base, and
    stored for the next readers: the kinship of the parents is obtained with
    {!Kinship} on this graph, ranked by the longest path from the person instead
    of the topological sort of the whole base, after the coefficients of its
    ancestors missing in the index and the base, the oldest first.

    The index is a snapshot dated by [consang]: a commit changing the ancestry
    of persons outdates them only, so that they are computed again here, and
    their descendants keep the values of the snapshot until the next [consang].
*)

type t = {
  coefficient : float option;
      (** Kinship of the parents; [None] when it was given up, see {!budget}. *)
  implexes : int;
      (** Ancestors reached through several children of the ancestry, the
          persons named "? ?" excepted, as by {!Implex.structure}. *)
  ancestors : int * int;
      (** Distinct ancestors, the persons named "? ?" excepted, and the
          generations of the longest line. *)
  descendants : (int * int) option;
      (** Distinct descendants and the generations of the longest line, as
          counted by the last [consang -counts]: never computed here. *)
}

type graph
(** Ancestry of a person, read once from the base: the person, its ancestors,
    their parents, and which of them are named "? ?". The persons named "? ?"
    are part of it: their parents are ancestors. *)

val graph : Geneweb_db.Driver.base -> Geneweb_db.Driver.iper -> graph
(** [graph base ip] reads the ancestry of [ip]. *)

val root : graph -> Geneweb_db.Driver.iper
(** [root g] is the person whose ancestry [g] is. *)

val parents : graph -> Geneweb_db.Driver.iper -> Geneweb_db.Driver.iper list
(** [parents g ip] is the father and the mother of [ip], a person of [g], or
    [[]] when it has no parents. *)

val unknown : graph -> Geneweb_db.Driver.iper -> bool
(** [unknown g ip] tells whether [ip], a person of [g], is named "? ?". *)

val budget : int
(** Ancestors that one call may visit ({!Kinship.visited}), all its computations
    added up. Beyond it the call gives up: on a large ancestry whose
    coefficients were never computed, the work is the one of [consang]. The
    coefficients obtained are stored, and the person asked for is marked so that
    the next calls do not try again before [consang] ran or its ancestry
    changed. *)

val is_unknown : Geneweb_db.Driver.person -> bool
(** Tells whether the first name and the surname of the person are "?". *)

val stored : Geneweb_db.Driver.base -> Geneweb_db.Driver.iper -> float option
(** [stored base ip] is the coefficient of [ip] held by the index or by the
    base, [None] when missing or outdated: nothing is computed. *)

val of_person : Geneweb_db.Driver.base -> Geneweb_db.Driver.iper -> t
(** [of_person base ip] is one read of the index when it holds the coefficient,
    the implexes and the ancestors; otherwise the missing ones are computed and
    stored. *)

val of_ancestry :
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.iper ->
  (graph -> (Geneweb_db.Driver.iper -> float option) -> 'a) ->
  'a
(** [of_ancestry base ip k] calls [k] with the graph of the ancestry of [ip] and
    the coefficients of [ip] and of its ancestors, computed on this graph and
    stored when [k] returns; [None] for any other person and beyond the
    {!budget}. *)
