(** The relationship of the parents of each person, for its consanguinity.

    It is the computation of {!Consang.relationship_and_links} without its
    branches (Didier Rémy's algorithm), on flat arrays of the persons: no
    allocation per ancestor visited. The ancestors are visited and summed in the
    same order, so that the results are the same floats. *)

type t

val create :
  father:int array ->
  mother:int array ->
  rank:int array ->
  consang:Float.Array.t ->
  t
(** [create ~father ~mother ~rank ~consang] works on persons numbered from 0:
    [father.(i)] and [mother.(i)] are the parents of [i], -1 without parents; an
    ancestor has a higher rank than its descendants; [consang] holds the
    consanguinity of each person, 0 when unknown. The arrays are not copied:
    [consang] is the one {!set_consang_index} changes. *)

val make :
  Geneweb_db.Driver.base ->
  (Geneweb_db.Driver.iper, int) Geneweb_db.Collection.Marker.t ->
  (Geneweb_db.Driver.iper -> float) ->
  t
(** [make base tstab consang] reads the parents of every person of [base]
    (ascends and couples are best loaded), [tstab] being the topological sort of
    {!Consang.topological_sort}, with its consanguinity [consang ip], 0 when
    unknown: the persons are numbered by [Driver.Iper.hash]. *)

val set_consang : t -> Geneweb_db.Driver.iper -> float -> unit
(** [set_consang k ip x] records the new consanguinity [x] of [ip]: it counts in
    the relationship of its descendants. *)

val relationship :
  t -> Geneweb_db.Driver.iper -> Geneweb_db.Driver.iper -> float
(** [relationship k ip1 ip2] is
    [fst (Consang.relationship_and_links base tab false ip1 ip2)]. *)

val set_consang_index : t -> int -> float -> unit
(** [set_consang_index k i x] records the consanguinity [x] of the person
    numbered [i]. *)

val relationship_index : t -> int -> int -> float
(** [relationship_index k i1 i2] is the relationship of the persons numbered
    [i1] and [i2], that is the consanguinity of their children. *)

val visited : t -> int
(** [visited k] is the number of ancestors visited by all the calls so far: the
    cost of the computations. *)
