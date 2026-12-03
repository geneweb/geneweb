(* Copyright (c) 1998-2007 INRIA *)

(** Place-string manipulation for the Places-Persons-Surnames (PPS) index.

    A GeneWeb place string has the shape

    {[
    [ suburb ] - town subdivision, region, country
    ]}

    where the bracketed suburb and the parenthesised subdivision are optional.
    This module splits such strings into their components and normalises them;
    it does not read the base. *)

open Config

val split_suburb : string -> string * string
(** [split_suburb "[foo-bar] - boobar (baz)"] is [("foo-bar", "boobar (baz)")].
    A string with no bracketed suburb yields [("", s)]. *)

val only_suburb : string -> string
(** [only_suburb "[foo-bar] - boobar (baz)"] is ["foo-bar"];
    [only_suburb "boobar (baz)"] is [""]. *)

val without_suburb : string -> string
(** [without_suburb "[foo-bar] - boobar (baz)"] is ["boobar (baz)"]; a string
    with no suburb is returned unchanged. *)

val of_input : suburb:string -> string -> string
(** [of_input ~suburb place] is the place recorded from a place field of the
    update forms and its subplace field [suburb], both trimmed. A non-empty
    [suburb] replaces the suburb of [place]: [of_input ~suburb:"foo" "bar"] and
    [of_input ~suburb:"foo" "[baz] - bar"] are ["[foo] - bar"]. Otherwise
    [place] is kept as typed, except that ["foo|bar"] is ["[foo] - bar"]. The
    suburb loses its brackets, and a suburb without place is the place. *)

val normalize : string -> string
(** [normalize s] rewrites a bracketed suburb into a leading comma-separated
    component: ["[foo] - bar"] becomes ["foo, bar"]. Strings with no suburb are
    returned unchanged. *)

val compare_places : string -> string -> int
(** Total order on raw place strings: compares the comma-separated components of
    the suburb-stripped part first, then the suburbs. *)

val fold_place_long : bool -> string -> string list * string
(** [fold_place_long inverted s] parses [s] into [(components, suburb)]. The
    suburb is dropped from [components]; the remainder is split on commas and on
    a trailing parenthesised subdivision, so ["town (sub)"] yields
    [[sub; town]]. When [inverted] is [true] the component list is reversed (for
    bases that record places country-first, [places_inverted=yes] in the
    [.gwf]). *)

type component = {
  text : string;  (** the component as stored, e.g. ["Paris"] *)
  pos : int;  (** byte offset of [text] in the raw place string *)
  len : int;  (** byte length of [text] *)
  suburb : bool;  (** [true] for the bracketed suburb *)
}
(** One term of a raw place string, with its span in that string. *)

val components : bool -> string -> component list
(** [components inverted s] splits [s] exactly like {!fold_place_long}, but
    keeps each component's span in [s]. The list is root-first (country first),
    the same order as [fst (fold_place_long inverted s)]; the suburb, if any,
    comes last as the finest level. Example (not inverted):
    ["[Boileau] - Paris (75)"] gives ["75"; "Paris"; "Boileau"]. *)

val places_to_string : bool -> string list -> string
(** [places_to_string inverse pl] renders a component list back to a
    comma-separated string. When [inverse] is [true] the list is reversed before
    rendering. *)

val split_terms : string -> string list
(** [split_terms s] The comma-separated terms of [s], trimmed, the empty ones
    dropped. *)

val terms : bool -> string -> string list
(** [terms inverted s] The terms of the place [s], country first, as the keys of
    the book of places ({!Geneweb_db.Dict.last_terms}); with [inverted] (a base
    recording its places country first), its terms as written. The suburb is
    dropped. *)

val normalize_place : bool -> string -> string
(** [normalize_place inverted s] The place [s] as m=PLACES labels it, its last
    term first: {!terms} in the reverse order. The m=L markers compare it with
    the place chosen. Examples: ["Paris (75)"] -> ["Paris, 75"],
    ["Granville (Manche), France"] -> ["Granville, Manche, France"]. *)

val places_inverted : config -> bool
(** [places_inverted conf] is [true] when the base records place components
    parent-first ([places_inverted=yes] in the [.gwf]) — the [inverted] flag
    threaded through {!fold_place_long}, {!terms} and {!normalize_place}. *)

val max_rlm_nbr : config -> int
(** Maximum number of persons for which an m=RLM relationship graph is computed.
    Read from the ["rlm"] or ["max_rlm_nbr"] request parameter, else
    {!max_rlm_nbr_of_base}; bounded by {!max_rlm_nbr_max}. *)

val max_rlm_nbr_of_base : config -> int
(** The default of {!max_rlm_nbr}: [max_rlm_nbr] of the [.gwf], else 80. *)

val max_rlm_nbr_max : int
(** 100: the links to m=L carry one parameter per person. *)

val search_key : string -> string
(** [search_key s] The form of [s] compared by the search of places:
    {!Name.lower}, the typographic apostrophes (’ ‘ ʼ) taken as the straight
    one, so that "Val-d’Oise", "Val d’Oise" and "Val-d'Oise" match each other.
*)

val find_in : config -> string list -> string -> bool
(** [find_in conf components ini] tests whether the query [ini] matches the
    place [components], each part of [ini] matching any component. Honours the
    ["word"] (whole word) and ["start"] (a term starting with the query) request
    parameters, and splits [ini] on commas or a parenthesised tail so a
    multi-part query can match across components. *)

val match_depth : config -> string list -> string -> int
(** [match_depth conf components ini] The number of leading [components] down to
    the deepest one matched by a part of the query [ini], as in {!find_in}; [0]
    if none matches. m=PLACES shows a place found by a deeper term
    ("Châteaumeillant" in "Cher, Châteaumeillant") at that depth. *)
