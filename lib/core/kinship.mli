(** The relationship of the parents of each person, for its consanguinity.

    It is the computation of {!Consang.relationship_and_links} without its
    branches (Didier Rémy's algorithm), on flat arrays of the persons: no
    allocation per ancestor visited. The ancestors are visited and summed in the
    same order, so that the results are the same floats. *)

type t

val make :
  Geneweb_db.Driver.base ->
  (Geneweb_db.Driver.iper, int) Geneweb_db.Collection.Marker.t ->
  t
(** [make base tstab] reads the parents and the consanguinity of every person of
    [base] (ascends and couples are best loaded), [tstab] being the topological
    sort of {!Consang.topological_sort}. *)

val set_consang : t -> Geneweb_db.Driver.iper -> Adef.fix -> unit
(** [set_consang k ip c] records the new consanguinity [c] of [ip]: it counts in
    the relationship of its descendants. *)

val relationship :
  t -> Geneweb_db.Driver.iper -> Geneweb_db.Driver.iper -> float
(** [relationship k ip1 ip2] is
    [fst (Consang.relationship_and_links base tab false ip1 ip2)]. *)
