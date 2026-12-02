(* Copyright (c) 1998-2007 INRIA *)

open Def

(* TODOOCP: doc *)

type anc_stat
(** Relation with ancestor status *)

type relationship = {
  mutable weight1 : float;
  mutable weight2 : float;
  mutable relationship : float;
  mutable lens1 : (int * int * Geneweb_db.Driver.iper list) list;
  mutable lens2 : (int * int * Geneweb_db.Driver.iper list) list;
  mutable inserted : int;
  mutable elim_ancestors : bool;
  mutable anc_stat1 : anc_stat;
  mutable anc_stat2 : anc_stat;
}
(** Consanguinity information attached to person (relationship between parents)
*)

type relationship_info = {
  tstab : (Geneweb_db.Driver.iper, int) Geneweb_db.Collection.Marker.t;
  reltab :
    (Geneweb_db.Driver.iper, relationship) Geneweb_db.Collection.Marker.t;
  mutable queue :
    (Geneweb_db.Driver.iper * Geneweb_db.Driver.ifam option) list array;
}
(** Computation consanguinity state for every person in the base *)

exception TopologicalSortError of Geneweb_db.Driver.person
(** Error that could occure while topological sorting, and raised when person is
    ancestor of himself. *)

val topological_sort :
  Geneweb_db.Driver.base ->
  (Geneweb_db.Driver.base -> Geneweb_db.Driver.iper -> Geneweb_db.Driver.person) ->
  (Geneweb_db.Driver.iper, int) Geneweb_db.Collection.Marker.t
(** Returns result of topological sort of persons. Result is represented as
    marker that associates to every person in the base his topologic rank (let's
    suppose [r]). Global rule is : if person p1 is ancestor of p2 then r(p1) >
    r(p2). For example, all leaf persons (without children) have rank 0, their
    parents (if no another child that has child themself)
    - rank 1, parents of their parents - rank 2, etc.

    @raise TopologicalSortError
      if person is directly or undirectly is ancestor of himself (cycle). *)

val make_relationship_info :
  Geneweb_db.Driver.base ->
  (Geneweb_db.Driver.iper, int) Geneweb_db.Collection.Marker.t ->
  relationship_info
(** Initialise relationship info. *)

val relationship_and_links :
  Geneweb_db.Driver.base ->
  relationship_info ->
  bool ->
  Geneweb_db.Driver.iper ->
  Geneweb_db.Driver.iper ->
  float * (Geneweb_db.Driver.iper * Geneweb_db.Driver.ifam) list
(** Returns relationship rate between two persons and common ancestors with
    their family index (ifam). *)

val check_noloop :
  Geneweb_db.Driver.base -> (Geneweb_db.Driver.person error -> unit) -> unit
(** [check_noloop base onerror] scans database person's oriented graph (vertex
    is a person and edge is parenthood from child to parent). If cycle is found
    (person is directly or undirectly is ancestor of himself) calls [onerror]
    with [OwnAncestor] error. Array of ascendants should be load in the memory.
*)

val check_noloop_for_person_list :
  Geneweb_db.Driver.base ->
  (Geneweb_db.Driver.person error -> unit) ->
  Geneweb_db.Driver.iper list ->
  unit
(** Same as [check_noloop] but scans only specified list of persons and their
    ancestors instead of entire database. *)

val check_noloop_family :
  Geneweb_db.Driver.base ->
  (Geneweb_db.Driver.person error -> unit) ->
  parents:Geneweb_db.Driver.iper list ->
  children:Geneweb_db.Driver.iper list ->
  unit
(** [check_noloop_family base onerror ~parents ~children] calls [onerror] with
    [OwnAncestor] if a family of [parents] and [children], the rest of the base
    being without loop, makes a person his own ancestor: if a child is an
    ancestor of a parent. The ancestors of the parents and the descendants of
    the children are searched in turn, one person at a time from the side with
    the fewer persons left to visit, until they meet or one side is exhausted:
    the cost is bounded by the smaller of both, not by the whole ascendance of
    the parents. *)
