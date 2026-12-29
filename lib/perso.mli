(* $Id: perso.mli,v 5.7 2007-03-30 18:57:19 ddr Exp $ *)
(* Copyright (c) 1998-2007 INRIA *)

open Config

type generation_person =
  | GP_person of
      Geneweb_sosa.t * Geneweb_db.Driver.iper * Geneweb_db.Driver.ifam option
  | GP_same of Geneweb_sosa.t * Geneweb_sosa.t * Geneweb_db.Driver.iper
  | GP_interv of
      (Geneweb_sosa.t
      * Geneweb_sosa.t
      * (Geneweb_sosa.t * Geneweb_sosa.t) option)
      option
  | GP_missing of Geneweb_sosa.t * Geneweb_db.Driver.iper

val interp_templ :
  string -> config -> Geneweb_db.Driver.base -> Geneweb_db.Driver.person -> unit

val print : config -> Geneweb_db.Driver.base -> Geneweb_db.Driver.person -> unit
(** Displays the HTML page of a Geneweb_db.Driver.person *)

val simple_person_text :
  ?short:bool ->
  config ->
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.person ->
  bool ->
  Adef.safe_string
(** [simple_person_text conf base p p_auth] The name of [p] as [%xx;] prints it:
    masked when its names are hidden. With [short], when [p_auth], as
    [%xx.titled_name;] prints it before the main title of [p]: see
    {!Util.titled_person_text}. *)

val linked_page_text :
  Config.config ->
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.person ->
  string ->
  'a ->
  Adef.safe_string ->
  (Geneweb_db.Driver.iper, Geneweb_db.Driver.ifam) Def.NLDB.page
  * ('b * ('a * Def.NLDB.ind) list) ->
  Adef.safe_string

(**)

val adopted_children :
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.family ->
  Geneweb_db.Driver.iper list
(** [adopted_children base fam] is the list of the children adopted by the
    couple of [fam], or by one of them when the adoption names a single parent
    having no other family; the children of [fam] are excluded. *)

val sole_adopted_children :
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.person ->
  Geneweb_db.Driver.iper list
(** [sole_adopted_children base p] is the list of the children adopted by [p]
    alone when [p] has no family or several. *)

val make_desc_level_table :
  config ->
  Geneweb_db.Driver.base ->
  int ->
  Geneweb_db.Driver.person ->
  (Geneweb_db.Driver.ifam, int) Hashtbl.t * (int * int) array
(** [make_desc_level_table conf base max_level p] walks the descendants of [p]
    breadth-first down to [max_level], along the male or female line only with
    [t=M] or [t=F], adopted children included. Returns the level at which each
    reached family was first met and, at each level, the number of distinct
    descendants by birth and the number of those reached through an adoption
    (adopted children and their descendants), [p] being alone at level 0. A
    person reached both ways at the same level counts by birth. *)

type dup =
  | DupFam of Geneweb_db.Driver.ifam * Geneweb_db.Driver.ifam
  | DupInd of Geneweb_db.Driver.iper * Geneweb_db.Driver.iper
  | NoDup

type excl_dup =
  (Geneweb_db.Driver.iper * Geneweb_db.Driver.iper) list
  * (Geneweb_db.Driver.ifam * Geneweb_db.Driver.ifam) list

val excluded_possible_duplications : config -> excl_dup

val first_possible_duplication :
  Geneweb_db.Driver.base -> Geneweb_db.Driver.iper -> excl_dup -> dup

val nobility_titles_list :
  config ->
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.person ->
  (int
  * Geneweb_db.Driver.istr Def.gen_title_name
  * Geneweb_db.Driver.istr list
  * Geneweb_db.Driver.istr list
  * (Adef.date option * Adef.date option) list)
  list
(** [nobility_titles_list conf base p] is the titles of [p] shown on its page,
    merged when they differ only by their dates, then by their place, then by
    their title for a same single place: [(nth, name, titles, places, dates)]. A
    merged title takes the place of its first occurrence, and its parts keep the
    order of the titles of [p]. Nothing is merged in a right-to-left language.
*)

val print_isolated : config -> Geneweb_db.Driver.base -> unit
(** Display persons with no parents and no families, grouped into truly
    isolated, linked by relation (rparents), and referenced by other persons
    (related/witnesses). *)
