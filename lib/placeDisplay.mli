val print_all_places_surnames : Config.config -> Geneweb_db.Driver.base -> unit
(** m=PLACES: the places by levels, read from the index of the book of places
    ([lv]: the level, its terms country first); [k]: a search in the terms of
    every place; [display=long]: the places of a level with their surnames. The
    page is a shell filled by places.js; [json=list] sends the places of the
    list asked, whole up to 10000 rows (else the page asked, sorted), and
    [json=sn] the surnames of groups of places ([g], POST), with the graph of
    their persons when [r=on]. *)

val level_persons :
  Config.config ->
  Geneweb_db.Driver.base ->
  (string * Geneweb_db.Driver.istr list * Geneweb_db.Driver.person list) option
(** m=L for a level [lv] of m=PLACES: its label, its last term first, its places
    and the persons using them, at the events chosen (bi, ba, de, bu, ma; none:
    any); [None] when the level has too many mentions to be listed. *)

val at_places : Geneweb_db.Driver.istr list -> Geneweb_db.Driver.istr -> bool
(** [at_places istrs] Whether a place is one of [istrs]. *)

val events_at :
  Geneweb_db.Driver.base ->
  (Geneweb_db.Driver.istr -> bool) ->
  Geneweb_db.Driver.person ->
  bool list
(** [events_at base at p] Whether the birth, the baptism, a marriage, the death
    and the burial of [p] are at a place [at], in this order. *)

val event_letters :
  Geneweb_db.Driver.base ->
  (Geneweb_db.Driver.istr -> bool) ->
  Geneweb_db.Driver.person ->
  string
(** [event_letters base at p] The letters N B M D S of the events of [p] at a
    place [at] ({!events_at}). *)

val rlm_query :
  Config.config ->
  (Geneweb_db.Driver.iper -> string) ->
  Geneweb_db.Driver.iper list ->
  string
(** [rlm_query conf tag ipl] The query of the relationship graph (m=RLM) of the
    persons [ipl], each with its text [tag]; [""] below 2 persons or from
    [max_rlm_nbr]. *)
