val compare : string -> string -> int
(** [compare a b] compares the UTF-8 encoded strings [a] and [b] as the Unicode
    collation algorithm with its default table (DUCET), at three levels: the
    letters without accents nor case over the whole strings first, then the
    accents, then the case of each letter, a digraph (ǅ, ch) counting its two
    letters, lowercase first (uppercase first where the language asks for it),
    the strings themselves deciding last. The letters of the Latin, Greek and
    Cyrillic scripts, their ligatures, superscript and fullwidth forms included,
    and the combining marks have the weights of the table, each character and
    the combining marks following it being decomposed together, in the canonical
    order of the marks (NFD); spaces, punctuation, symbols and digits come
    before the letters, in the order of the table for the common blocks (from
    Basic Latin to Cyrillic, General Punctuation, Currency Symbols, Letterlike
    Symbols, Number Forms), the other spaces, punctuation and symbols just
    before the digits, by code point, the invisible characters and the modifier
    letters ʻ ʾ ʿ being ignored; the letters and digits of other scripts come
    after the letters, by code point. The sort key of each string is computed
    once and kept, up to 100,000 strings, until the language changes. *)

val initial : string -> string
(** [initial s] is the letter, in uppercase, under which a list sorted by
    [compare] shows [s]: the one of its first primary weight, so that a letter
    never comes twice in such a list. The accents and the ligatures are not
    letters of their own (E for Élise, A for Ægir, O for Œdipe), unless the
    alphabet of the language set by [set_lang] says so (Å and Ä in Swedish, Ñ in
    Spanish, Ch in Czech). It is the first character of [s] itself for a digit,
    a symbol or another script, and "…" for an empty string. *)

val letters : string -> string list
(** [letters s] lists the letters of [s], in uppercase, each as [initial] gives
    the first one: two strings that [compare] only tells apart by their accents
    or their case have the same letters. A ligature gives its two letters (O and
    E for œ), a digraph of the alphabet of the language a single one (Ch in
    Czech); spaces, punctuation and digits count as letters, the ignored
    characters do not. *)

val of_letters : string list -> string
(** [of_letters l] writes the letters [l] in a single form, the first one of
    each word in uppercase: ["Saint-Etienne"] for the letters of
    ["SAINT-ÉTIENNE"]. A letter whose lowercase is another letter stays in
    uppercase (I in Turkish), so that [letters (of_letters l)] is [l] for the
    letters of a string. *)

val completions : string -> string list
(** [completions s] lists the strings beginning with [s] in which a digraph of
    the alphabet of the language begins at the end of [s] and goes past it:
    ["Ch"] and ["CH"] for ["C"] in Czech. The last letter of [s] is another one
    there. It is empty for a language without digraphs. *)

val set_lang : string -> unit
(** [set_lang lang] makes [compare] follow the alphabet of the language [lang]
    (ISO 639 code, region ignored), as tailored by the Common Locale Data
    Repository (CLDR): Afrikaans, Albanian, Breton, Croatian, Czech, Danish,
    Esperanto, Estonian, Faroese, Finnish, Hungarian, Icelandic, Latvian,
    Lithuanian, Lower and Upper Sorbian, Maltese, Norwegian, Polish, Romanian,
    Slovak, Slovenian, Spanish, Swedish, Turkish, Welsh, and Bulgarian and
    Russian (Cyrillic first). Other languages follow the common order. *)
