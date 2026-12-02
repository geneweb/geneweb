(** The word lists of the bulk corrections of places ({!PlaceFix}), as written
    in the places: compared by {!PlaceTerms.cluster_key} unless said otherwise.
*)

val aliases : (string * string) list
(** Other spellings of departments: the spelling and the department. *)

val other_levels : string list
(** Levels above a department that are no region: France, overseas terms, old
    provinces. *)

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

val departments : string list Lazy.t
(** The names of the departments of {!Geneweb_geo.FrenchDivisions}, current and
    former, metropolitan and overseas, all their names over time, those outside
    today's borders left out; Paris left out too, mostly a town in the places.
*)

val not_departments : string list
(** Department names that are mostly towns in the places: Paris. *)

val regions : string list Lazy.t
(** The names of the regions of {!Geneweb_geo.FrenchDivisions}, current and
    former, all their names over time. *)

val names_of_number : int -> string list
(** The names of the department of number [n], 1 to 95 (201 and 202 for 2A and
    2B): the names of the current department of that code still in force in 1940
    or later, when the numbers came (Seine-Inférieure for 76, not
    Mayenne-et-Loire for 49), and the former departments that had that number
    (20 Corse, 75 Seine, 78 Seine-et-Oise). *)
