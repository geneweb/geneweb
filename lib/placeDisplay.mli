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
  (string * Geneweb_db.Driver.person list) option
(** m=L for a level [lv] of m=PLACES: its label, its last term first, and the
    persons using its places, at the events chosen (bi, ba, de, bu, ma; none:
    any); [None] when the level has too many mentions to be listed. *)
