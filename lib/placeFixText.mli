(** Text helpers of the bulk corrections of places ({!PlaceFix}): splitting a
    place, street numbers, punctuation, Levenshtein distance and filters. *)

(** {1 Splitting a place} *)

val has_delims : string -> bool
(** [s] contains a bracket or a parenthesis. *)

val skip_spaces : string -> int -> int
(** The first position from [i] that is not a space. *)

val separator : string -> int -> int option
(** The end of a separator starting at [i]: spaces, or a comma or a dash (-, –
    or —) with optional spaces around; [None] when there is none. *)

val trailing_paren : string -> (string * string) option
(** [Some (before, inside)] when [s] ends with parentheses: ["a (b)"] gives
    [("a ", "b")]. *)

val last_comma : string -> (string * string) option
(** [Some (before, after)] around the last comma of [s]. *)

val split_terms : string -> (string list * string) option
(** ["t1, ..., tn, D"] or ["t1, ..., tn (D)"] split in [([t1; ...; tn], D)]: at
    least one term before [D], no empty term, no other bracket or parenthesis.
*)

val split_info : string -> (string * string) option
(** ["rest (info)"] or ["rest, info"]: [Some (rest, info)]. *)

val last_term : string -> string
(** The last term of a place: in its final parentheses, or after its last comma,
    trimmed; the whole place without either. *)

val suburb_and_terms : string -> (string * string list) option
(** The suburb part ["[x] - "] (empty without suburb) and the terms of the rest,
    each ["a (b)"] read as ["a, b"]; [None] with an empty term or another
    bracket or parenthesis. *)

val unstutter : string -> string
(** [", ("] read as [" ("]: ["t, (D)"] is ["t (D)"]. *)

val take_drop : int -> 'a list -> ('a list * 'a list) option
(** The first [k] elements and the rest; [None] when there are fewer. *)

val town_of : string -> string
(** The town of a place written ["..., town (D)"] or ["[x] - town (D)"]: the
    last term before the department. *)

(** {1 Words and street numbers} *)

val word_keys : string list -> string list Lazy.t
(** The {!PlaceTerms.cluster_key} of words. *)

val starts_with_word : string list Lazy.t -> string -> bool
(** The first word of [s] (before its first space) has one of the keys. *)

val number_only : string -> bool
(** [s] is a street number and nothing else: ["12"], ["12-14"], ["12 bis"],
    ["12b"], ["n° 12"]. *)

val leading_number : string -> (string * string) option
(** [Some (number, rest)] when [s] starts with a street number, then a space or
    a comma. *)

val trailing_number : string -> (string * string) option
(** [Some (street, number)] when [s] ends with a street number after a space:
    ["rue X 12"], ["rue X n° 12 bis"]. *)

val word_byte : char -> bool
(** A byte of a word: an ASCII letter or digit, or a byte of a non-ASCII
    character. *)

(** {1 Punctuation, distance and filters} *)

val punct_at : string -> int -> int
(** The length of the apostrophe, dash or no-break space starting at [i] in [s]
    (see {!filter_key}), 0 if none. *)

val punct_before : string -> int -> int
(** The same for the one ending at [j]. *)

val fold_punct : string -> string
(** The apostrophes, dashes and no-break spaces of {!filter_key} written in
    ASCII. *)

val filter_key : string -> string
(** [s] lowered for the filters: the key of the search of places
    ({!Place.search_key}: case and accents ignored, the apostrophes ’ ‘ ʼ read
    as '), once the other apostrophes (ʻ ´ ′), the dashes (‐ ‒ – — −) and the
    no-break spaces are folded too; they all separate words: ["l’Église"] and
    ["L'eglise"] give ["l eglise"], ["Saint—Pair"] and ["Saint-Pair"]
    ["saint pair"]. *)

val within : int -> string -> string -> bool
(** [within d a b]: [a] and [b] are at a Levenshtein distance of [d] at most
    (letters inserted, removed or replaced). *)

val allowed : int -> string -> int
(** [allowed dist key]: the distance allowed for a key, at most [dist]: none
    below 4 letters, 1 at most below 8. *)

val exact_key : string -> string
(** As {!filter_key}, its accents kept: case and punctuation ignored, ["Berné"]
    differs from ["Berne"]. *)

val has_word : ?exact:bool -> ?dist:int -> string -> string -> bool
(** [has_word w s]: [s] contains the word, or the words, [w] as whole words,
    compared by {!filter_key} (case and accents ignored); with [dist], they may
    differ by that many letters ({!allowed}), a space added or lost counting as
    one. With [exact], compared by {!exact_key} (the accents count), [dist]
    ignored. *)

val same_name : ?exact:bool -> ?dist:int -> string -> string -> bool
(** The same name, compared by {!PlaceTerms.cluster_key} once the punctuation of
    {!filter_key} is made ASCII; with [dist], as in {!has_word}. With [exact],
    compared by {!exact_key}. *)

val spacing : string -> string
(** The spaces of [s] made regular: no space at the ends, nor two in a row, nor
    before a comma, a closing parenthesis or bracket, nor after an opening one;
    one space after a comma and before an opening parenthesis:
    ["[ Le Bourg ]  -  Granville ,Manche(50 )"] becomes
    ["[Le Bourg] - Granville, Manche (50)"]. *)
