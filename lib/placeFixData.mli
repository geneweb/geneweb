(** The word lists of the bulk corrections of places ({!PlaceFix}), as written
    in the places: compared by {!PlaceTerms.cluster_key} unless said otherwise.
*)

val departements : string list
(** The French departments, current (Paris excepted: it is mostly a town in the
    places) and former, in their official spelling. *)

val numbered : (int * string) list
(** The departments by number, 1 to 95, the former ones with the number they
    had; 2A and 2B are 201 and 202, 20 the former Corse and both. *)

val aliases : (string * string) list
(** Other spellings of departments: the spelling and the department. *)

val higher_levels : string list
(** Levels above a department: France, regions current and former, old
    provinces, overseas terms. *)

val road_words : string list
(** The first words of a street (rue, avenue, boulevard...). *)

val church_words : string list
(** The first words of a parish or a church. *)

val english : string list
(** English-speaking countries and their parts, where "St " is "Street". *)

val french_parts : string list
(** French-speaking parts of English-speaking countries. *)

val suburb_words : string list
(** Common words of a suburb in their right spelling (allée, église, moulin,
    rue...), compared by {!Name.lower}. *)

val foreign_countries : string list
(** Foreign countries, current and former, in French and English. *)
