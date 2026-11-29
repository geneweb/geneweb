(** Note: in this module, decoding a character means translating an UTF8
    character to an ASCII representation.

    Its table feeds [Name.lower], hence the keys of the persons, the name
    indexes and the files named after the keys (portraits, carrousels, history):
    changing an output changes the keys of existing bases. Some outputs are
    conventions kept on purpose: French transliteration of Cyrillic (Ч "TCH", У
    "OU", Ю "YOU"); the Cyrillic soft and hard signs are silent (Ь, Ъ), except
    the Bulgarian vowel Ъ, "A" before a consonant; the apostrophes are not
    decoded, their code points being distinct in the keys. *)

val nbc : char -> int
(** For a given byte, returns how many bytes compose the UTF8 character. *)

val former : bool ref
(** When set, [decode] decodes as before the corrections of 2026-11: by the
    table alone, without the decoding of the characters missing from it, and
    with the former outputs of the corrected entries (e.g. ß as "sz"). It lets
    gwc build a base from a [.gw] whose persons get the same key with the
    current decoding, and [gwfixbase -unidecode-keys] compute the former keys.
*)

val decode :
  (int -> string -> 'a) ->
  (int -> char -> 'a) ->
  (int -> 'a) ->
  string ->
  int ->
  int ->
  'a
(** [decode fns fnc unsupported s i len]

    [s] is the source string, [len] its length, and [i] the offset of the byte
    where the character you want to decode starts.

    If its representation is a char, e.g. "À" -> 'A', [fnc] will be called with
    that char.

    If its representation is a string, e.g. "Ч" -> "TCH", [fns] will be called
    with that string.

    The letters missing from the table and listed in the module (Latin,
    Cyrillic, Armenian, Georgian, Hebrew and Arabic letters added in 2026-11)
    are decoded as listed. A character missing from both is decoded as its base
    letter (Ș, ǰ, ї, ἀ) or its other case (ſ, ʉ, Ь) when they are decoded; a
    combining mark shared by the scripts or of the Hebrew and Arabic scripts is
    decoded as the empty string. The ligatures, digraphs, ordinals, modifier
    letters, superscripts, subscripts and Roman numerals of the Latin, Greek and
    Armenian scripts, and the Arabic presentation forms, are decoded as their
    compatibility decomposition (ﬁ "fi", Ǆ "DZ", ᵉ "e", Ⅻ "XII", ﻻ "la"). The
    hard sign Ъ ъ is decoded as "A" "a" before a Cyrillic consonant (Bulgarian),
    as the empty string otherwise.

    In case of un supported char, [unsupported] will be called.

    In all of these 3 cases, the first argument is the offset of the next byte
    starting a new character in the original string. *)

val decode_string :
  ?unsupported:(Bytes.t -> int -> int -> int ref -> unit) -> string -> string
(** [decode_string str] Return a version of [str] where all characters has been
    decoded using [decode].

    If [str] already is an ASCII string, [str] itself is returned. *)
