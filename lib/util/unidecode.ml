(* Copyright (c) 1998-2007 INRIA *)
(* Copyright (c) 2018-2019 Geneanet *)

let nbc c =
  if Char.code c < 0x80 then 1
  else if Char.code c < 0xC0 then invalid_arg "nbc"
  else if Char.code c < 0xE0 then 2
  else if Char.code c < 0xF0 then 3
  else if Char.code c < 0xF8 then 4
  else if Char.code c < 0xFC then 5
  else if Char.code c < 0xFE then 6
  else invalid_arg "nbc"

let decode_table (fns : int -> string -> 'a) (fnc : int -> char -> 'a)
    (unsupported : int -> 'a) (s : string) (i : int) (len : int) : 'a =
  let c = String.unsafe_get s i in
  let nbc = try nbc c with Invalid_argument _ -> -1 in
  let n = i + nbc in
  if nbc < 0 || n > len then fnc (i + 1) c
  else
    match Char.code c with
    (* A..Z *)
    | ( 0x41 | 0x42 | 0x43 | 0x44 | 0x45 | 0x46 | 0x47 | 0x48 | 0x49 | 0x4A
      | 0x4B | 0x4C | 0x4D | 0x4E | 0x4F | 0x50 | 0x51 | 0x52 | 0x53 | 0x54
      | 0x55 | 0x56 | 0x57 | 0x58 | 0x59 | 0x5A
      (* a..z *)
      | 0x61 | 0x62 | 0x63 | 0x64 | 0x65 | 0x66 | 0x67 | 0x68 | 0x69 | 0x6A
      | 0x6B | 0x6C | 0x6D | 0x6E | 0x6F | 0x70 | 0x71 | 0x72 | 0x73 | 0x74
      | 0x75 | 0x76 | 0x77 | 0x78 | 0x79 | 0x7A
      (* 0..9 *)
      | 0x30 | 0x31 | 0x32 | 0x33 | 0x34 | 0x35 | 0x36 | 0x37 | 0x38 | 0x39 ) as
      c ->
        fnc n (Char.unsafe_chr c)
    | 0xC2 -> unsupported n
    | 0xC3 ->
        begin match Char.code @@ String.unsafe_get s (i + 1) with
        | 0x80 | 0x81 | 0x82 | 0x83 | 0x84 | 0x85 -> fnc n 'A'
        | 0x86 -> fns n "AE"
        | 0x87 -> fnc n 'C'
        | 0x88 | 0x89 | 0x8A | 0x8B -> fnc n 'E'
        | 0x8C | 0x8D | 0x8E | 0x8F -> fnc n 'I'
        | 0x90 -> fnc n 'D'
        | 0x91 -> fnc n 'N'
        | 0x92 | 0x93 | 0x94 | 0x95 | 0x96 | 0x98 -> fnc n 'O'
        | 0x99 | 0x9A | 0x9B | 0x9C -> fnc n 'U'
        | 0x9D -> fnc n 'Y'
        | 0x9E -> fns n "TH"
        | 0x9F -> fns n "ss"
        | 0xA0 | 0xA1 | 0xA2 | 0xA3 | 0xA4 | 0xA5 -> fnc n 'a'
        | 0xA6 -> fns n "ae"
        | 0xA7 -> fnc n 'c'
        | 0xA8 | 0xA9 | 0xAA | 0xAB -> fnc n 'e'
        | 0xAC | 0xAD | 0xAE | 0xAF -> fnc n 'i'
        | 0xB0 -> fnc n 'd'
        | 0xB1 -> fnc n 'n'
        | 0xB2 | 0xB3 | 0xB4 | 0xB5 | 0xB6 | 0xB8 -> fnc n 'o'
        | 0xB9 | 0xBA | 0xBB | 0xBC -> fnc n 'u'
        | 0xBD | 0xBF -> fnc n 'y'
        | 0xBE -> fns n "th"
        | _ -> unsupported n
        end
    | 0xC4 ->
        begin match Char.code @@ String.unsafe_get s (i + 1) with
        | 0x80 | 0x82 | 0x84 -> fnc n 'A'
        | 0x81 | 0x83 | 0x85 -> fnc n 'a'
        | 0x86 | 0x88 | 0x8A | 0x8C -> fnc n 'C'
        | 0x87 | 0x89 | 0x8B | 0x8D -> fnc n 'c'
        | 0x8E | 0x90 -> fnc n 'D'
        | 0x8F | 0x91 -> fnc n 'd'
        | 0x92 | 0x94 | 0x96 | 0x98 | 0x9A -> fnc n 'E'
        | 0x93 | 0x95 | 0x97 | 0x99 | 0x9B -> fnc n 'e'
        | 0x9C | 0x9E | 0xA0 | 0xA2 -> fnc n 'G'
        | 0x9D | 0x9F | 0xA1 | 0xA3 -> fnc n 'g'
        | 0xA4 | 0xA6 -> fnc n 'H'
        | 0xA5 | 0xA7 -> fnc n 'h'
        | 0xA8 | 0xAA | 0xAC | 0xAE | 0xB0 -> fnc n 'I'
        | 0xA9 | 0xAB | 0xAD | 0xAF | 0xB1 -> fnc n 'i'
        | 0xB2 -> fns n "IJ"
        | 0xB3 -> fns n "ij"
        | 0xB4 -> fnc n 'J'
        | 0xB5 -> fnc n 'j'
        | 0xB6 -> fnc n 'K'
        | 0xB7 | 0xB8 -> fnc n 'k'
        | 0xB9 | 0xBB | 0xBD | 0xBF -> fnc n 'L'
        | 0xBA | 0xBC | 0xBE -> fnc n 'l'
        | _ -> unsupported n
        end
    | 0xC5 ->
        begin match Char.code @@ String.unsafe_get s (i + 1) with
        | 0x80 | 0x82 -> fnc n 'l'
        | 0x81 -> fnc n 'L'
        | 0x83 | 0x85 | 0x87 -> fnc n 'N'
        | 0x84 | 0x86 | 0x88 | 0x89 -> fnc n 'n'
        (* Ŋ ŋ (eng) sound "ng" in Sami and African languages, as in
           avian2/unidecode since its version 1.4.0 (formerly 'N' 'n'). *)
        | 0x8A -> fns n "NG"
        | 0x8B -> fns n "ng"
        | 0x8C | 0x8E | 0x90 -> fnc n 'O'
        | 0x8D | 0x8F | 0x91 -> fnc n 'o'
        | 0x92 -> fns n "OE"
        | 0x93 -> fns n "oe"
        | 0x94 | 0x96 | 0x98 -> fnc n 'R'
        | 0x95 | 0x97 | 0x99 -> fnc n 'r'
        | 0x9A | 0x9C | 0x9E | 0xA0 -> fnc n 'S'
        | 0x9B | 0x9D | 0x9F | 0xA1 -> fnc n 's'
        | 0xA2 | 0xA4 | 0xA6 -> fnc n 'T'
        | 0xA3 | 0xA5 | 0xA7 -> fnc n 't'
        | 0xA8 | 0xAA | 0xAC | 0xAE | 0xB0 | 0xB2 -> fnc n 'U'
        | 0xA9 | 0xAB | 0xAD | 0xAF | 0xB1 | 0xB3 -> fnc n 'u'
        | 0xB4 -> fnc n 'W'
        | 0xB5 -> fnc n 'w'
        | 0xB6 | 0xB8 -> fnc n 'Y'
        | 0xB7 -> fnc n 'y'
        | 0xB9 | 0xBB | 0xBD -> fnc n 'Z'
        | 0xBA | 0xBC | 0xBE -> fnc n 'z'
        | _ -> unsupported n
        end
    | 0xC6 ->
        begin match Char.code @@ String.unsafe_get s (i + 1) with
        | 0x86 | 0x9F | 0xA0 -> fnc n 'O'
        | 0x90 -> fnc n 'E'
        | 0x91 -> fnc n 'F'
        | 0x92 -> fnc n 'f'
        | 0x96 | 0x97 -> fnc n 'I'
        | 0xA1 -> fnc n 'o'
        | 0xAF | 0xB1 -> fnc n 'U'
        | 0xB0 -> fnc n 'u'
        | 0xB3 -> fnc n 'Y'
        | 0xB4 -> fnc n 'y'
        | _ -> unsupported n
        end
    | 0xC7 ->
        begin match Char.code @@ String.unsafe_get s (i + 1) with
        | 0x8D | 0x9E | 0xA0 | 0xBA -> fnc n 'A'
        | 0x8E | 0x9F | 0xA1 | 0xBB -> fnc n 'a'
        | 0x8F -> fnc n 'I'
        | 0x90 -> fnc n 'i'
        | 0x91 | 0xAA | 0xAC | 0xBE -> fnc n 'O'
        | 0x92 | 0xAB | 0xAD | 0xBF -> fnc n 'o'
        | 0x93 | 0x95 | 0x97 | 0x99 | 0x9B -> fnc n 'U'
        | 0x94 | 0x96 | 0x98 | 0x9A | 0x9C -> fnc n 'u'
        | 0xBC | 0xA2 -> fns n "AE"
        | 0xBD | 0xA3 -> fns n "ae"
        | _ -> unsupported n
        end
    | 0xC8 ->
        begin match Char.code @@ String.unsafe_get s (i + 1) with
        | 0x80 | 0x82 | 0xA6 | 0xBA -> fnc n 'A'
        | 0x81 | 0x83 | 0xA7 -> fnc n 'a'
        | 0x84 | 0x86 | 0xA8 -> fnc n 'E'
        | 0x85 | 0x87 | 0xA9 -> fnc n 'e'
        | 0x88 | 0x8A -> fnc n 'I'
        | 0x89 | 0x8B -> fnc n 'i'
        | 0x8C | 0x8E | 0xAA | 0xAC | 0xAE | 0xB0 -> fnc n 'O'
        | 0x8D | 0x8F | 0xAB | 0xAD | 0xAF | 0xB1 -> fnc n 'o'
        | 0x94 | 0x96 -> fnc n 'U'
        | 0x95 | 0x97 -> fnc n 'u'
        | 0xA2 -> fns n "OU"
        | 0xA3 -> fns n "ou"
        | 0xB2 -> fnc n 'Y'
        | 0xB3 -> fnc n 'y'
        | _ -> unsupported n
        end
    | 0xC9 ->
        begin match Char.code @@ String.unsafe_get s (i + 1) with
        | 0x84 -> fnc n 'U'
        | 0x86 -> fnc n 'E'
        | 0x87 | 0x9B -> fnc n 'e'
        | 0x8E -> fnc n 'Y'
        | 0x8F -> fnc n 'y'
        | 0x94 -> fnc n 'o'
        | 0xA8 | 0xA9 | 0xAA -> fnc n 'i'
        | 0xAE -> fnc n 'l'
        | _ -> unsupported n
        end
    | 0xCA ->
        begin match Char.code @@ String.unsafe_get s (i + 1) with
        | 0x84 -> fnc n 'j'
        | _ -> unsupported n
        end
    (* diacritical marks *)
    | 0xCC -> fns n ""
    (* diacritical marks *)
    | 0xCD when Char.code @@ String.unsafe_get s (i + 1) <= 0xAF -> fns n ""
    | 0xCE ->
        (* Greek *)
        begin match Char.code @@ String.unsafe_get s (i + 1) with
        | 0x86 -> fnc n 'A'
        | 0x88 -> fnc n 'E'
        | 0x89 -> fnc n 'E'
        | 0x8A -> fnc n 'I'
        | 0x8C -> fnc n 'O'
        | 0x8E -> fnc n 'U'
        | 0x8F -> fnc n 'O'
        | 0x90 -> fnc n 'i'
        | 0x91 -> fnc n 'A'
        | 0x92 -> fnc n 'B'
        | 0x93 -> fnc n 'G'
        | 0x94 -> fnc n 'D'
        | 0x95 -> fnc n 'E'
        (* Ζ ζ (zeta) is "z" in ISO 843, ELOT 743 and the modern usage, as
           the other Greek letters of the table (formerly "DZ" "dz", the
           ancient pronunciation). *)
        | 0x96 -> fnc n 'Z'
        | 0x97 -> fnc n 'E'
        | 0x98 -> fns n "TH"
        | 0x99 -> fnc n 'I'
        | 0x9A -> fnc n 'K'
        | 0x9B -> fnc n 'L'
        | 0x9C -> fnc n 'M'
        | 0x9D -> fnc n 'N'
        | 0x9E -> fnc n 'X'
        | 0x9F -> fnc n 'O'
        | 0xA0 -> fnc n 'P'
        | 0xA1 -> fnc n 'R'
        | 0xA2 | 0xA3 -> fnc n 'S'
        | 0xA4 -> fnc n 'T'
        | 0xA5 -> fnc n 'U'
        | 0xA6 -> fns n "PH"
        | 0xA7 -> fns n "KH"
        | 0xA8 -> fns n "PS"
        | 0xA9 -> fnc n 'O'
        | 0xAA -> fnc n 'I'
        | 0xAB -> fnc n 'U'
        | 0xAC -> fnc n 'a'
        | 0xAD -> fnc n 'e'
        | 0xAE -> fnc n 'e'
        | 0xAF -> fnc n 'i'
        | 0xB0 -> fnc n 'u'
        | 0xB1 -> fnc n 'a'
        | 0xB2 -> fnc n 'b'
        | 0xB3 -> fnc n 'g'
        | 0xB4 -> fnc n 'd'
        | 0xB5 -> fnc n 'e'
        | 0xB6 -> fnc n 'z'
        | 0xB7 -> fnc n 'e'
        | 0xB8 -> fns n "th"
        | 0xB9 -> fnc n 'i'
        | 0xBA -> fnc n 'k'
        | 0xBB -> fnc n 'l'
        | 0xBC -> fnc n 'm'
        | 0xBD -> fnc n 'n'
        | 0xBE -> fnc n 'x'
        | 0xBF -> fnc n 'o'
        | _ -> unsupported n
        end
    | 0xCF ->
        begin match Char.code @@ String.unsafe_get s (i + 1) with
        | 0x80 -> fnc n 'p'
        | 0x81 -> fnc n 'r'
        | 0x82 | 0x83 -> fnc n 's'
        | 0x84 -> fnc n 't'
        | 0x85 -> fnc n 'u'
        | 0x86 -> fns n "ph"
        | 0x87 -> fns n "kh"
        | 0x88 -> fns n "ps"
        | 0x89 | 0x8C | 0x8E -> fnc n 'o'
        | 0x8A -> fnc n 'i'
        | 0x8B | 0x8D -> fnc n 'u'
        | _ -> unsupported n
        end
    | 0xD0 ->
        (* Cyrillic *)
        begin match Char.code @@ String.unsafe_get s (i + 1) with
        | 0x81 -> fnc n 'E'
        | 0x82 -> fnc n 'D'
        | 0x85 -> fns n "DZ"
        | 0x86 -> fnc n 'I'
        | 0x88 -> fnc n 'J'
        | 0x89 -> fns n "LJ"
        | 0x8A -> fns n "NJ"
        | 0x8B -> fnc n 'C'
        | 0x8F -> fns n "DZ"
        | 0x90 -> fnc n 'A'
        | 0x91 -> fnc n 'B'
        | 0x92 -> fnc n 'V'
        | 0x93 -> fnc n 'G'
        | 0x94 -> fnc n 'D'
        | 0x95 -> fnc n 'E'
        | 0x96 -> fnc n 'J'
        | 0x97 -> fnc n 'Z'
        | 0x98 | 0x99 -> fnc n 'I'
        | 0x9A -> fnc n 'K'
        | 0x9B -> fnc n 'L'
        | 0x9C -> fnc n 'M'
        | 0x9D -> fnc n 'N'
        | 0x9E -> fnc n 'O'
        | 0x9F -> fnc n 'P'
        | 0xA0 -> fnc n 'R'
        | 0xA1 -> fnc n 'S'
        | 0xA2 -> fnc n 'T'
        | 0xA3 -> fns n "OU"
        | 0xA4 -> fnc n 'F'
        | 0xA5 -> fns n "KH"
        | 0xA6 -> fns n "TS"
        | 0xA7 -> fns n "TCH"
        | 0xA8 -> fns n "CH"
        | 0xA9 -> fns n "CHT"
        | 0xAB -> fnc n 'Y'
        | 0xAD -> fnc n 'E'
        | 0xAE -> fns n "YOU"
        | 0xAF -> fns n "YA"
        | 0xB0 -> fnc n 'a'
        | 0xB1 -> fnc n 'b'
        | 0xB2 -> fnc n 'v'
        | 0xB3 -> fnc n 'g'
        | 0xB4 -> fnc n 'd'
        | 0xB5 -> fnc n 'e'
        | 0xB6 -> fnc n 'j'
        | 0xB7 -> fnc n 'z'
        | 0xB8 | 0xB9 -> fnc n 'i'
        | 0xBA -> fnc n 'k'
        | 0xBB -> fnc n 'l'
        | 0xBC -> fnc n 'm'
        | 0xBD -> fnc n 'n'
        | 0xBE -> fnc n 'o'
        | 0xBF -> fnc n 'p'
        | _ -> unsupported n
        end
    | 0xD1 ->
        begin match Char.code @@ String.unsafe_get s (i + 1) with
        | 0x80 -> fnc n 'r'
        | 0x81 -> fnc n 's'
        | 0x82 -> fnc n 't'
        | 0x83 -> fns n "ou"
        | 0x84 -> fnc n 'f'
        | 0x85 -> fns n "kh"
        | 0x86 -> fns n "ts"
        | 0x87 -> fns n "tch"
        | 0x88 -> fns n "ch"
        | 0x89 -> fns n "cht"
        | 0x8B -> fnc n 'y'
        (* ь (soft sign) is a silent letter marking the palatalization of the
           consonant before it, omitted by the French usage (Игорь Igor,
           Ольга Olga, Гоголь Gogol): decoded as nothing, so that the keys
           match the Latin spellings (formerly '\'', an apostrophe kept in
           the keys while the ASCII one separates their words). Ь decodes as
           its lowercase. *)
        | 0x8C -> fns n ""
        | 0x8D -> fnc n 'e'
        | 0x8E -> fns n "you"
        | 0x8F -> fns n "ya"
        | 0x91 -> fnc n 'e'
        | 0x92 -> fnc n 'd'
        | 0x95 -> fns n "dz"
        | 0x98 -> fnc n 'j'
        | 0x99 -> fns n "lj"
        | 0x9A -> fns n "nj"
        | 0x9B -> fnc n 'c'
        | 0x9F -> fns n "dz"
        | _ -> unsupported n
        end
    | 0xD2 ->
        begin match Char.code @@ String.unsafe_get s (i + 1) with
        | 0x90 -> fnc n 'G'
        | 0x91 -> fnc n 'g'
        | 0xAf -> fnc n 'u'
        | _ -> unsupported n
        end
    | 0xD3 ->
        begin match Char.code @@ String.unsafe_get s (i + 1) with
        | 0x80 -> fnc n 'I'
        | 0x95 -> fns n "ae"
        | _ -> unsupported n
        end
    | 0xD4 ->
        (* Armenian *)
        begin match Char.code @@ String.unsafe_get s (i + 1) with
        | 0xB1 -> fnc n 'A'
        | 0xB2 -> fnc n 'B'
        | 0xB3 -> fnc n 'G'
        | 0xB4 -> fnc n 'D'
        | 0xB5 -> fnc n 'E'
        | 0xB6 -> fnc n 'Z'
        | 0xB7 -> fnc n 'E'
        | 0xB8 -> fnc n 'E'
        | 0xB9 -> fnc n 'T'
        | 0xBA -> fnc n 'Z'
        | 0xBB -> fnc n 'I'
        | 0xBC -> fnc n 'L'
        | 0xBD -> fnc n 'X'
        | 0xBE -> fnc n 'C'
        | 0xBF -> fnc n 'K'
        | _ -> unsupported n
        end
    | 0xD5 ->
        begin match Char.code @@ String.unsafe_get s (i + 1) with
        | 0x80 -> fnc n 'H'
        | 0x81 -> fnc n 'J'
        | 0x82 -> fnc n 'L'
        | 0x83 -> fnc n 'C'
        | 0x84 -> fnc n 'M'
        | 0x85 -> fnc n 'Y'
        | 0x86 -> fnc n 'N'
        | 0x87 -> fnc n 'S'
        | 0x88 -> fnc n 'O'
        | 0x89 -> fnc n 'C'
        | 0x8A -> fnc n 'P'
        | 0x8B -> fnc n 'J'
        | 0x8C -> fnc n 'R'
        | 0x8D -> fnc n 'S'
        | 0x8E -> fnc n 'V'
        | 0x8F -> fnc n 'T'
        | 0x90 -> fnc n 'R'
        | 0x91 -> fnc n 'C'
        | 0x92 -> fnc n 'W'
        | 0x93 -> fnc n 'P'
        | 0x94 -> fnc n 'K'
        | 0x95 -> fnc n 'O'
        | 0x96 -> fnc n 'F'
        | 0xA1 -> fnc n 'a'
        | 0xA2 -> fnc n 'b'
        | 0xA3 -> fnc n 'g'
        | 0xA4 -> fnc n 'd'
        | 0xA5 -> fnc n 'e'
        | 0xA6 -> fnc n 'z'
        | 0xA7 -> fnc n 'e'
        | 0xA8 -> fnc n 'e'
        | 0xA9 -> fnc n 't'
        | 0xAA -> fnc n 'z'
        | 0xAB -> fnc n 'i'
        | 0xAC -> fnc n 'l'
        | 0xAD -> fnc n 'x'
        | 0xAE -> fnc n 'c'
        | 0xAF -> fnc n 'k'
        | 0xB0 -> fnc n 'h'
        | 0xB1 -> fnc n 'j'
        | 0xB2 -> fnc n 'l'
        | 0xB3 -> fnc n 'c'
        | 0xB4 -> fnc n 'm'
        | 0xB5 -> fnc n 'y'
        | 0xB6 -> fnc n 'n'
        | 0xB7 -> fnc n 's'
        | 0xB8 -> fnc n 'o'
        | 0xB9 -> fnc n 'c'
        | 0xBA -> fnc n 'p'
        | 0xBB -> fnc n 'j'
        | 0xBC -> fnc n 'r'
        | 0xBD -> fnc n 's'
        | 0xBE -> fnc n 'v'
        | 0xBF -> fnc n 't'
        | _ -> unsupported n
        end
    | 0xD6 ->
        begin match Char.code @@ String.unsafe_get s (i + 1) with
        | 0x80 -> fnc n 'r'
        | 0x81 -> fnc n 'c'
        | 0x82 -> fnc n 'w'
        | 0x83 -> fnc n 'p'
        | 0x84 -> fnc n 'k'
        | 0x85 -> fnc n 'o'
        | 0x86 -> fnc n 'f'
        | _ -> unsupported n
        end
    | 0xE1 ->
        (* Vietnamese *)
        begin match Char.code @@ String.unsafe_get s (i + 1) with
        | 0xB5 ->
            begin match Char.code @@ String.unsafe_get s (i + 2) with
            | 0xAB -> fns n "ue"
            | 0xBC -> fnc n 'i'
            | 0xBF -> fnc n 'u'
            | _ -> unsupported n
            end
        | 0xB6 ->
            begin match Char.code @@ String.unsafe_get s (i + 2) with
            | 0x8F | 0x90 -> fnc n 'a'
            | 0x92 -> fnc n 'e'
            | 0x96 -> fnc n 'i'
            | 0x97 -> fnc n 'o'
            | 0x99 -> fnc n 'u'
            | _ -> unsupported n
            end
        | 0xB8 ->
            begin match Char.code @@ String.unsafe_get s (i + 2) with
            | 0x80 -> fnc n 'A'
            | 0x81 -> fnc n 'a'
            | 0x82 -> fnc n 'B'
            | 0x83 -> fnc n 'b'
            | 0x84 -> fnc n 'B'
            | 0x85 -> fnc n 'b'
            | 0x86 -> fnc n 'B'
            | 0x87 -> fnc n 'b'
            | 0x88 -> fnc n 'C'
            | 0x89 -> fnc n 'c'
            | 0x8A -> fnc n 'D'
            | 0x8B -> fnc n 'd'
            | 0x8C -> fnc n 'D'
            | 0x8D -> fnc n 'd'
            | 0x8E -> fnc n 'D'
            | 0x8F -> fnc n 'd'
            | 0x90 -> fnc n 'D'
            | 0x91 -> fnc n 'd'
            | 0x92 -> fnc n 'D'
            | 0x93 -> fnc n 'd'
            | 0x94 -> fnc n 'E'
            | 0x95 -> fnc n 'e'
            | 0x96 -> fnc n 'E'
            | 0x97 -> fnc n 'e'
            | 0x98 -> fnc n 'E'
            | 0x99 -> fnc n 'e'
            | 0x9A -> fnc n 'E'
            | 0x9B -> fnc n 'e'
            | 0x9C -> fnc n 'E'
            | 0x9D -> fnc n 'e'
            | 0x9E -> fnc n 'F'
            | 0x9F -> fnc n 'f'
            | 0xA0 -> fnc n 'G'
            | 0xA1 -> fnc n 'g'
            | 0xA2 -> fnc n 'H'
            | 0xA3 -> fnc n 'h'
            | 0xA4 -> fnc n 'H'
            | 0xA5 -> fnc n 'h'
            | 0xA6 -> fnc n 'H'
            | 0xA7 -> fnc n 'h'
            | 0xA8 -> fnc n 'H'
            | 0xA9 -> fnc n 'h'
            | 0xAA -> fnc n 'H'
            | 0xAB -> fnc n 'h'
            | 0xAC -> fnc n 'I'
            | 0xAD -> fnc n 'i'
            | 0xAE -> fnc n 'I'
            | 0xAF -> fnc n 'i'
            | 0xB0 -> fnc n 'K'
            | 0xB1 -> fnc n 'k'
            | 0xB2 -> fnc n 'K'
            | 0xB3 -> fnc n 'k'
            | 0xB4 -> fnc n 'K'
            | 0xB5 -> fnc n 'k'
            | 0xB6 -> fnc n 'L'
            | 0xB7 -> fnc n 'l'
            | 0xB8 -> fnc n 'L'
            | 0xB9 -> fnc n 'l'
            | 0xBA -> fnc n 'L'
            | 0xBB -> fnc n 'l'
            | 0xBC -> fnc n 'L'
            | 0xBD -> fnc n 'l'
            | 0xBE -> fnc n 'M'
            | 0xBF -> fnc n 'm'
            | _ -> unsupported n
            end
        | 0xB9 ->
            begin match Char.code @@ String.unsafe_get s (i + 2) with
            | 0x80 -> fnc n 'M'
            | 0x81 -> fnc n 'm'
            | 0x82 -> fnc n 'M'
            | 0x83 -> fnc n 'm'
            | 0x84 -> fnc n 'N'
            | 0x85 -> fnc n 'n'
            | 0x86 -> fnc n 'N'
            | 0x87 -> fnc n 'n'
            | 0x88 -> fnc n 'N'
            | 0x89 -> fnc n 'n'
            | 0x8A -> fnc n 'N'
            | 0x8B -> fnc n 'n'
            | 0x8C -> fnc n 'O'
            | 0x8D -> fnc n 'o'
            | 0x8E -> fnc n 'O'
            | 0x8F -> fnc n 'o'
            | 0x90 -> fnc n 'O'
            | 0x91 -> fnc n 'o'
            | 0x92 -> fnc n 'O'
            | 0x93 -> fnc n 'o'
            | 0x94 -> fnc n 'P'
            | 0x95 -> fnc n 'p'
            | 0x96 -> fnc n 'P'
            | 0x97 -> fnc n 'p'
            | 0x98 -> fnc n 'R'
            | 0x99 -> fnc n 'r'
            | 0x9A -> fnc n 'R'
            | 0x9B -> fnc n 'r'
            | 0x9C -> fnc n 'R'
            | 0x9D -> fnc n 'r'
            | 0x9E -> fnc n 'R'
            | 0x9F -> fnc n 'r'
            | 0xA0 -> fnc n 'S'
            | 0xA1 -> fnc n 's'
            | 0xA2 -> fnc n 'S'
            | 0xA3 -> fnc n 's'
            | 0xA4 -> fnc n 'S'
            | 0xA5 -> fnc n 's'
            | 0xA6 -> fnc n 'S'
            | 0xA7 -> fnc n 's'
            | 0xA8 -> fnc n 'S'
            | 0xA9 -> fnc n 's'
            | 0xAA -> fnc n 'T'
            | 0xAB -> fnc n 't'
            | 0xAC -> fnc n 'T'
            | 0xAD -> fnc n 't'
            | 0xAE -> fnc n 'T'
            | 0xAF -> fnc n 't'
            | 0xB0 -> fnc n 'T'
            | 0xB1 -> fnc n 't'
            | 0xB2 -> fnc n 'U'
            | 0xB3 -> fnc n 'u'
            | 0xB4 -> fnc n 'U'
            | 0xB5 -> fnc n 'u'
            | 0xB6 -> fnc n 'U'
            | 0xB7 -> fnc n 'u'
            | 0xB8 -> fnc n 'U'
            | 0xB9 -> fnc n 'u'
            | 0xBA -> fnc n 'U'
            | 0xBB -> fnc n 'u'
            | 0xBC -> fnc n 'V'
            | 0xBD -> fnc n 'v'
            | 0xBE -> fnc n 'V'
            | 0xBF -> fnc n 'v'
            | _ -> unsupported n
            end
        | 0xBA ->
            begin match Char.code @@ String.unsafe_get s (i + 2) with
            | 0x80 -> fnc n 'W'
            | 0x81 -> fnc n 'w'
            | 0x82 -> fnc n 'W'
            | 0x83 -> fnc n 'w'
            | 0x84 -> fnc n 'W'
            | 0x85 -> fnc n 'w'
            | 0x86 -> fnc n 'W'
            | 0x87 -> fnc n 'w'
            | 0x88 -> fnc n 'W'
            | 0x89 -> fnc n 'w'
            | 0x8A -> fnc n 'X'
            | 0x8B -> fnc n 'x'
            | 0x8C -> fnc n 'X'
            | 0x8D -> fnc n 'x'
            | 0x8E -> fnc n 'Y'
            | 0x8F -> fnc n 'y'
            | 0x90 -> fnc n 'Z'
            | 0x91 -> fnc n 'z'
            | 0x92 -> fnc n 'Z'
            | 0x93 -> fnc n 'z'
            | 0x94 -> fnc n 'Z'
            | 0x95 -> fnc n 'z'
            | 0x96 -> fnc n 'h'
            | 0x97 -> fnc n 't'
            | 0x98 -> fnc n 'w'
            | 0x99 -> fnc n 'y'
            | 0x9A -> fnc n 'a'
            | 0x9B -> fnc n 's'
            | 0x9C -> fnc n 's'
            | 0x9D -> fnc n 's'
            | 0x9E -> fns n "SS"
            | 0x9F -> fnc n 'd'
            | 0xA0 -> fnc n 'A'
            | 0xA1 -> fnc n 'a'
            | 0xA2 -> fnc n 'A'
            | 0xA3 -> fnc n 'a'
            | 0xA4 -> fnc n 'A'
            | 0xA5 -> fnc n 'a'
            | 0xA6 -> fnc n 'A'
            | 0xA7 -> fnc n 'a'
            | 0xA8 -> fnc n 'A'
            | 0xA9 -> fnc n 'a'
            | 0xAA -> fnc n 'A'
            | 0xAB -> fnc n 'a'
            | 0xAC -> fnc n 'A'
            | 0xAD -> fnc n 'a'
            | 0xAE -> fnc n 'A'
            | 0xAF -> fnc n 'a'
            | 0xB0 -> fnc n 'A'
            | 0xB1 -> fnc n 'a'
            | 0xB2 -> fnc n 'A'
            | 0xB3 -> fnc n 'a'
            | 0xB4 -> fnc n 'A'
            | 0xB5 -> fnc n 'a'
            | 0xB6 -> fnc n 'A'
            | 0xB7 -> fnc n 'a'
            | 0xB8 -> fnc n 'E'
            | 0xB9 -> fnc n 'e'
            | 0xBA -> fnc n 'E'
            | 0xBB -> fnc n 'e'
            | 0xBC -> fnc n 'E'
            | 0xBD -> fnc n 'e'
            | 0xBE -> fnc n 'E'
            | 0xBF -> fnc n 'e'
            | _ -> unsupported n
            end
        | 0xBB ->
            begin match Char.code @@ String.unsafe_get s (i + 2) with
            | 0x80 -> fnc n 'E'
            | 0x81 -> fnc n 'e'
            | 0x82 -> fnc n 'E'
            | 0x83 -> fnc n 'e'
            | 0x84 -> fnc n 'E'
            | 0x85 -> fnc n 'e'
            | 0x86 -> fnc n 'E'
            | 0x87 -> fnc n 'e'
            | 0x88 -> fnc n 'I'
            | 0x89 -> fnc n 'i'
            | 0x8A -> fnc n 'I'
            | 0x8B -> fnc n 'i'
            | 0x8C -> fnc n 'O'
            | 0x8D -> fnc n 'o'
            | 0x8E -> fnc n 'O'
            | 0x8F -> fnc n 'o'
            | 0x90 -> fnc n 'O'
            | 0x91 -> fnc n 'o'
            | 0x92 -> fnc n 'O'
            | 0x93 -> fnc n 'o'
            | 0x94 -> fnc n 'O'
            | 0x95 -> fnc n 'o'
            | 0x96 -> fnc n 'O'
            | 0x97 -> fnc n 'o'
            | 0x98 -> fnc n 'O'
            | 0x99 -> fnc n 'o'
            | 0x9A -> fnc n 'O'
            | 0x9B -> fnc n 'o'
            | 0x9C -> fnc n 'O'
            | 0x9D -> fnc n 'o'
            | 0x9E -> fnc n 'O'
            | 0x9F -> fnc n 'o'
            | 0xA0 -> fnc n 'O'
            | 0xA1 -> fnc n 'o'
            | 0xA2 -> fnc n 'O'
            | 0xA3 -> fnc n 'o'
            | 0xA4 -> fnc n 'U'
            | 0xA5 -> fnc n 'u'
            | 0xA6 -> fnc n 'U'
            | 0xA7 -> fnc n 'u'
            | 0xA8 -> fnc n 'U'
            | 0xA9 -> fnc n 'u'
            | 0xAA -> fnc n 'U'
            | 0xAB -> fnc n 'u'
            | 0xAC -> fnc n 'U'
            | 0xAD -> fnc n 'u'
            | 0xAE -> fnc n 'U'
            | 0xAF -> fnc n 'u'
            | 0xB0 -> fnc n 'U'
            | 0xB1 -> fnc n 'u'
            | 0xB2 -> fnc n 'Y'
            | 0xB3 -> fnc n 'y'
            | 0xB4 -> fnc n 'Y'
            | 0xB5 -> fnc n 'y'
            | 0xB6 -> fnc n 'Y'
            | 0xB7 -> fnc n 'y'
            | 0xB8 -> fnc n 'Y'
            | 0xB9 -> fnc n 'y'
            | 0xBE -> fnc n 'Y'
            | 0xBF -> fnc n 'y'
            | _ -> unsupported n
            end
        | _ -> unsupported n
        end
        (* 0xE1 *)
    | 0xE2 ->
        begin match Char.code @@ String.unsafe_get s (i + 1) with
        | 0x80 ->
            begin match Char.code @@ String.unsafe_get s (i + 2) with
            | 0x90 | 0x91 | 0x92 | 0x93 -> fnc n '-'
            | 0x94 | 0x95 -> fns n "--"
            | _ -> unsupported n
            end
        | 0x84 ->
            begin match Char.code @@ String.unsafe_get s (i + 2) with
            | 0xB4 -> fnc n 'o'
            | _ -> unsupported n
            end
        | 0xB1 ->
            begin match Char.code @@ String.unsafe_get s (i + 2) with
            | 0xA5 -> fnc n 'a'
            | 0xAD -> fnc n 'A'
            | 0xBA -> fnc n 'o'
            | 0xB8 -> fnc n 'e'
            | _ -> unsupported n
            end
        | _ -> unsupported n
        end
    | 0xEA ->
        begin match Char.code @@ String.unsafe_get s (i + 1) with
        | 0x9D ->
            begin match Char.code @@ String.unsafe_get s (i + 2) with
            | 0x8A | 0x8C -> fnc n 'O'
            | 0x8B | 0x8D -> fnc n 'o'
            | 0x8F -> fns n "oo"
            | 0x8E -> fns n "OO"
            | 0xB8 -> fns n "um"
            | _ -> unsupported n
            end
        | 0x9E ->
            begin match Char.code @@ String.unsafe_get s (i + 2) with
            | 0xB6 -> fnc n 'O'
            | 0xB7 -> fnc n 'o'
            | _ -> unsupported n
            end
        | 0xAC ->
            begin match Char.code @@ String.unsafe_get s (i + 2) with
            | 0xBF -> fnc n 'o'
            | _ -> unsupported n
            end
        | 0xAD ->
            begin match Char.code @@ String.unsafe_get s (i + 2) with
            | 0x80 | 0xA2 -> fns n "oe"
            | 0x8E | 0x8F | 0x92 -> fnc n 'u'
            | 0x90 -> fns n "ui"
            | 0x9A -> fnc n 'y'
            | 0xA3 -> fns n "uo"
            | _ -> unsupported n
            end
        | _ -> unsupported n
        end
    | _ -> unsupported n

(* The letters below were added in 2026-11 after a comparison of the table
   with avian2/unidecode, the maintained Python Unidecode
   (https://github.com/avian2/unidecode). That library transliterates any
   text into ASCII; this module only folds the names of the persons into
   their keys, so that its outputs were not taken as they are: no output
   holds an ASCII punctuation, which would split the words of a key (avian2
   decodes Ə as "@", Ґ as "G'", თ as "t`"), and the names keep the French
   conventions of the table. Each pair is a letter and its output, a capital
   giving a capital as in the table. These letters are decoded outside
   [decode_table], before the fallback, so that the former folding
   ([decode_former]) leaves them undecoded, as it did. *)

(* Latin letters with a hook, a stroke, a tail, a curl, a belt or a bar,
   small capitals and medieval letters (Latin Extended-B to -E, IPA and
   Phonetic Extensions), without decomposition: their Unicode name "LATIN
   CAPITAL|SMALL LETTER X WITH ..." or "LATIN LETTER SMALL CAPITAL X" gives
   their output X. Among them Ɓ ɓ Ɗ ɗ Ƙ ƙ of Hausa and Fula, Ƶ ƶ of Polish,
   Ǥ ǥ of Sami, ꝑ ꝗ of the medieval abbreviations. *)
let added_latin =
  [
    ("ƀ", "b");
    ("Ɓ", "B");
    ("Ƃ", "B");
    ("ƃ", "b");
    ("Ƈ", "C");
    ("ƈ", "c");
    ("Ɗ", "D");
    ("Ƌ", "D");
    ("ƌ", "d");
    ("Ɠ", "G");
    ("ƕ", "hv");
    ("Ƙ", "K");
    ("ƙ", "k");
    ("ƚ", "l");
    ("Ɲ", "N");
    ("ƞ", "n");
    ("Ƣ", "OI");
    ("ƣ", "oi");
    ("Ƥ", "P");
    ("ƥ", "p");
    ("ƫ", "t");
    ("Ƭ", "T");
    ("ƭ", "t");
    ("Ʈ", "T");
    ("Ʋ", "V");
    ("Ƶ", "Z");
    ("ƶ", "z");
    ("Ǥ", "G");
    ("ǥ", "g");
    ("Ƞ", "N");
    ("ȡ", "d");
    ("Ȥ", "Z");
    ("ȥ", "z");
    ("ȴ", "l");
    ("ȵ", "n");
    ("ȶ", "t");
    ("Ȼ", "C");
    ("ȼ", "c");
    ("Ƚ", "L");
    ("Ⱦ", "T");
    ("ȿ", "s");
    ("ɀ", "z");
    ("Ƀ", "B");
    ("Ɉ", "J");
    ("ɉ", "j");
    ("ɋ", "q");
    ("Ɍ", "R");
    ("ɍ", "r");
    ("ɓ", "b");
    ("ɕ", "c");
    ("ɖ", "d");
    ("ɗ", "d");
    ("ɠ", "g");
    ("ɢ", "g");
    ("ɦ", "h");
    ("ɫ", "l");
    ("ɬ", "l");
    ("ɭ", "l");
    ("ɱ", "m");
    ("ɲ", "n");
    ("ɳ", "n");
    ("ɴ", "n");
    ("ɶ", "oe");
    ("ɼ", "r");
    ("ɽ", "r");
    ("ɾ", "r");
    ("ʀ", "r");
    ("ʂ", "s");
    ("ʈ", "t");
    ("ʋ", "v");
    ("ʏ", "y");
    ("ʐ", "z");
    ("ʑ", "z");
    ("ʙ", "b");
    ("ʛ", "g");
    ("ʜ", "h");
    ("ʝ", "j");
    ("ʟ", "l");
    ("ʠ", "q");
    ("ᴀ", "a");
    ("ᴁ", "ae");
    ("ᴄ", "c");
    ("ᴅ", "d");
    ("ᴇ", "e");
    ("ᴊ", "j");
    ("ᴋ", "k");
    ("ᴌ", "l");
    ("ᴍ", "m");
    ("ᴏ", "o");
    ("ᴕ", "ou");
    ("ᴘ", "p");
    ("ᴛ", "t");
    ("ᴜ", "u");
    ("ᴠ", "v");
    ("ᴡ", "w");
    ("ᴢ", "z");
    ("ᵬ", "b");
    ("ᵭ", "d");
    ("ᵮ", "f");
    ("ᵯ", "m");
    ("ᵰ", "n");
    ("ᵱ", "p");
    ("ᵲ", "r");
    ("ᵳ", "r");
    ("ᵴ", "s");
    ("ᵵ", "t");
    ("ᵶ", "z");
    ("ᵺ", "th");
    ("ᵽ", "p");
    ("ᶀ", "b");
    ("ᶁ", "d");
    ("ᶂ", "f");
    ("ᶃ", "g");
    ("ᶄ", "k");
    ("ᶅ", "l");
    ("ᶆ", "m");
    ("ᶇ", "n");
    ("ᶈ", "p");
    ("ᶉ", "r");
    ("ᶊ", "s");
    ("ᶌ", "v");
    ("ᶍ", "x");
    ("ᶎ", "z");
    ("ᶑ", "d");
    ("Ⱡ", "L");
    ("ⱡ", "l");
    ("Ɫ", "L");
    ("Ᵽ", "P");
    ("Ɽ", "R");
    ("ⱦ", "t");
    ("Ⱨ", "H");
    ("ⱨ", "h");
    ("Ⱪ", "K");
    ("ⱪ", "k");
    ("Ⱬ", "Z");
    ("ⱬ", "z");
    ("Ɱ", "M");
    ("ⱱ", "v");
    ("Ⱳ", "W");
    ("ⱳ", "w");
    ("ⱴ", "v");
    ("Ȿ", "S");
    ("Ɀ", "Z");
    ("Ꜩ", "TZ");
    ("ꜩ", "tz");
    ("ꜰ", "f");
    ("ꜱ", "s");
    ("Ꜳ", "AA");
    ("ꜳ", "aa");
    ("Ꜵ", "AO");
    ("ꜵ", "ao");
    ("Ꜷ", "AU");
    ("ꜷ", "au");
    ("Ꜹ", "AV");
    ("ꜹ", "av");
    ("Ꜻ", "AV");
    ("ꜻ", "av");
    ("Ꜽ", "AY");
    ("ꜽ", "ay");
    ("Ꝁ", "K");
    ("ꝁ", "k");
    ("Ꝃ", "K");
    ("ꝃ", "k");
    ("Ꝅ", "K");
    ("ꝅ", "k");
    ("Ꝉ", "L");
    ("ꝉ", "l");
    ("Ꝑ", "P");
    ("ꝑ", "p");
    ("Ꝓ", "P");
    ("ꝓ", "p");
    ("Ꝕ", "P");
    ("ꝕ", "p");
    ("Ꝗ", "Q");
    ("ꝗ", "q");
    ("Ꝙ", "Q");
    ("ꝙ", "q");
    ("Ꝟ", "V");
    ("ꝟ", "v");
    ("Ꝡ", "VY");
    ("ꝡ", "vy");
    ("Ꝫ", "ET");
    ("ꝫ", "et");
    ("Ꝭ", "IS");
    ("ꝭ", "is");
    ("ꞎ", "l");
    ("Ꞑ", "N");
    ("ꞑ", "n");
    ("Ꞓ", "C");
    ("ꞓ", "c");
    ("ꞔ", "c");
    ("ꞕ", "h");
    ("Ꞗ", "B");
    ("ꞗ", "b");
    ("Ꞙ", "F");
    ("ꞙ", "f");
    ("Ꞡ", "G");
    ("ꞡ", "g");
    ("Ꞣ", "K");
    ("ꞣ", "k");
    ("Ꞥ", "N");
    ("ꞥ", "n");
    ("Ꞧ", "R");
    ("ꞧ", "r");
    ("Ꞩ", "S");
    ("ꞩ", "s");
    ("Ɦ", "H");
    ("Ɬ", "L");
    ("ꞯ", "q");
    ("Ʝ", "J");
    ("Ꞹ", "U");
    ("ꞹ", "u");
    ("Ꞔ", "C");
    ("Ʂ", "S");
    ("Ᶎ", "Z");
    ("Ꟈ", "D");
    ("ꟈ", "d");
    ("Ꟊ", "S");
    ("ꟊ", "s");
    ("ꬴ", "e");
    ("ꬷ", "l");
    ("ꬸ", "l");
    ("ꬹ", "l");
    ("ꬺ", "m");
    ("ꬻ", "n");
    ("ꭆ", "r");
    ("ꭉ", "r");
    ("ꭖ", "x");
    ("ꭗ", "x");
    ("ꭘ", "x");
    ("ꭙ", "x");
  ]

(* Latin letters whose output follows the spelling of the names rather than
   their Unicode name:
   - Ə ə (schwa) "A" "a": Azerbaijani, Əliyev is written Aliyev;
   - Ǝ ǝ (reversed and turned e) "E" "e": Pan-Nigerian;
   - Ȝ ȝ (yogh) "Z" "z": the Scottish names written with it are now
     written with z (Menȝies Menzies, Dalȝell Dalziel, Mackenȝie);
   - Ʒ ʒ ƺ (ezh) "Z" "z": Sami, and a form of ȝ and z in print; Ǯ ǯ
     decompose into them;
   - Ƿ ƿ (wynn) "W" "w", Ƕ (hwair) "HV": Old English and Gothic;
   - Ʃ ʃ (esh) "CH" "ch": Ewe, as the French transliteration of Ш;
   - Ɣ ɣ (Latin gamma) "G" "g", Ɖ (African D) "D": Ewe and Fon;
   - the insular letters Ꝺ ꝺ Ꝼ ꝼ Ᵹ ᵹ Ꞃ ꞃ Ꞅ ꞅ Ꞇ ꞇ, r rotunda Ꝛ ꝛ,
     Visigothic z Ꝣ ꝣ and the thorns with stroke Ꝥ ꝥ Ꝧ ꝧ "TH" "th" of the
     medieval manuscripts;
   - Ɐ ɐ (turned a) "A" "a", ʁ ɹ ɺ ɻ "r", ɸ "f", ȷ ɟ (dotless j) "j" and ɡ
     (script g, found in print) "g";
   - Volapük Ꞛ ꞛ Ꞝ ꞝ Ꞟ ꞟ "AE" "OE" "UE". *)
let added_latin_spelling =
  [
    ("Ɖ", "D");
    ("Ǝ", "E");
    ("Ə", "A");
    ("Ɣ", "G");
    ("Ʃ", "CH");
    ("Ʒ", "Z");
    ("ƺ", "z");
    ("ƿ", "w");
    ("ǝ", "e");
    ("Ƕ", "HV");
    ("Ƿ", "W");
    ("Ȝ", "Z");
    ("ȝ", "z");
    ("ȷ", "j");
    ("ɐ", "a");
    ("ə", "a");
    ("ɟ", "j");
    ("ɡ", "g");
    ("ɣ", "g");
    ("ɸ", "f");
    ("ɹ", "r");
    ("ɺ", "r");
    ("ɻ", "r");
    ("ʁ", "r");
    ("ʃ", "ch");
    ("ʒ", "z");
    ("ᵹ", "g");
    ("Ɐ", "A");
    ("Ꝛ", "R");
    ("ꝛ", "r");
    ("Ꝣ", "Z");
    ("ꝣ", "z");
    ("Ꝥ", "TH");
    ("ꝥ", "th");
    ("Ꝧ", "TH");
    ("ꝧ", "th");
    ("Ꝺ", "D");
    ("ꝺ", "d");
    ("Ꝼ", "F");
    ("ꝼ", "f");
    ("Ᵹ", "G");
    ("Ꞃ", "R");
    ("ꞃ", "r");
    ("Ꞅ", "S");
    ("ꞅ", "s");
    ("Ꞇ", "T");
    ("ꞇ", "t");
    ("Ꞛ", "AE");
    ("ꞛ", "ae");
    ("Ꞝ", "OE");
    ("ꞝ", "oe");
    ("Ꞟ", "UE");
    ("ꞟ", "ue");
  ]

(* Cyrillic letters missing from the table:
   - Є є (Ukrainian ie) "YE" "ye", as Я "YA" and Ю "YOU";
   - the letters removed by the reforms of 1918 (Russian) and 1945
     (Bulgarian), and those of Church Slavonic, decode as the letter that
     replaced them, so that the old and new spellings of a name share a key
     (Ѳедоръ and Федор give fedor): Ѣ ѣ (yat) "E" "e", Ѳ ѳ (fita) "F" "f",
     Ѵ ѵ (izhitsa) "I" "i", Ѧ ѧ Ѩ ѩ Ѭ ѭ (little and iotified yus) "YA" "ya",
     Ѫ ѫ (big yus, the Bulgarian ъ) "A" "a", Ѥ ѥ "YE" "ye", Ѡ ѡ Ѻ ѻ Ѽ ѽ
     (omegas) "O" "o", Ѿ ѿ "OT" "ot", Ѯ ѯ "KS" "ks", Ѱ ѱ "PS" "ps", Ѹ ѹ (uk)
     "OU" "ou";
   - the letters of Kazakh, Tatar, Bashkir, Uzbek, Tajik, Abkhaz and the
     other languages of Russia and Central Asia decode as the Russian letter
     of their base, as their names are spelled in Russian: Ә "A", Ө "O", Ғ Ҕ
     "G", Қ Ҝ Ҟ Ҡ Ӄ "K", Ң Ӈ "N", Ҥ "NG", Ұ "OU", Һ Ҩ "H", Ҳ "KH", Ҷ Ҹ Ӌ Ҽ Ҿ
     "TCH", Җ "J", Ҙ "Z", Ҫ "S", Ҭ "T", Ҧ "P", Ҵ "TS", Ӡ "DZ", Ҏ "R";
   - Ҍ ҍ (semisoft sign) decodes as nothing, as ь. *)
let added_cyrillic =
  [
    ("Є", "YE");
    ("є", "ye");
    ("Ѣ", "E");
    ("ѣ", "e");
    ("Ѳ", "F");
    ("ѳ", "f");
    ("Ѵ", "I");
    ("ѵ", "i");
    ("Ѥ", "YE");
    ("ѥ", "ye");
    ("Ѧ", "YA");
    ("ѧ", "ya");
    ("Ѩ", "YA");
    ("ѩ", "ya");
    ("Ѫ", "A");
    ("ѫ", "a");
    ("Ѭ", "YA");
    ("ѭ", "ya");
    ("Ѡ", "O");
    ("ѡ", "o");
    ("Ѻ", "O");
    ("ѻ", "o");
    ("Ѽ", "O");
    ("ѽ", "o");
    ("Ѿ", "OT");
    ("ѿ", "ot");
    ("Ѯ", "KS");
    ("ѯ", "ks");
    ("Ѱ", "PS");
    ("ѱ", "ps");
    ("Ѹ", "OU");
    ("ѹ", "ou");
    ("Ә", "A");
    ("ә", "a");
    ("Ө", "O");
    ("ө", "o");
    ("Ғ", "G");
    ("ғ", "g");
    ("Ҕ", "G");
    ("ҕ", "g");
    ("Қ", "K");
    ("қ", "k");
    ("Ҝ", "K");
    ("ҝ", "k");
    ("Ҟ", "K");
    ("ҟ", "k");
    ("Ҡ", "K");
    ("ҡ", "k");
    ("Ӄ", "K");
    ("ӄ", "k");
    ("Ң", "N");
    ("ң", "n");
    ("Ӈ", "N");
    ("ӈ", "n");
    ("Ҥ", "NG");
    ("ҥ", "ng");
    ("Ұ", "OU");
    ("ұ", "ou");
    ("Һ", "H");
    ("һ", "h");
    ("Ҳ", "KH");
    ("ҳ", "kh");
    ("Ҷ", "TCH");
    ("ҷ", "tch");
    ("Ҹ", "TCH");
    ("ҹ", "tch");
    ("Ӌ", "TCH");
    ("ӌ", "tch");
    ("Ҽ", "TCH");
    ("ҽ", "tch");
    ("Ҿ", "TCH");
    ("ҿ", "tch");
    ("Җ", "J");
    ("җ", "j");
    ("Ҙ", "Z");
    ("ҙ", "z");
    ("Ҫ", "S");
    ("ҫ", "s");
    ("Ҭ", "T");
    ("ҭ", "t");
    ("Ҧ", "P");
    ("ҧ", "p");
    ("Ҩ", "H");
    ("ҩ", "h");
    ("Ҵ", "TS");
    ("ҵ", "ts");
    ("Ӡ", "DZ");
    ("ӡ", "dz");
    ("Ҏ", "R");
    ("ҏ", "r");
    ("Ҍ", "");
    ("ҍ", "");
  ]

(* Armenian ligature և "ev" (Երևան Yerevan), its decomposition ե ւ giving
   "ew". *)
let added_armenian = [ ("և", "ev") ]

(* Georgian letters (mkhedruli, the modern script). The French conventions of
   the Cyrillic of the table, which are also how Russian spells the Georgian
   names, so that a person written in Georgian or in Russian has the same key
   (შევარდნაძე and Шеварднадзе give chevardnadze, ჯუღაშვილი and Джугашвили
   djougachvili): შ "ch", ჩ ჭ "tch", ჟ "j", ჯ "dj", ხ "kh", ც წ "ts", ძ "dz",
   უ "ou", ღ "g" and ყ "k" as in Russian; the aspirated and ejective
   consonants merge (თ ტ "t", ფ პ "p", ქ კ "k"), without apostrophes. The
   archaic letters ჱ ჲ ჳ ჴ ჵ ჶ ჷ ჹ decode as their sound. The capitals
   (mtavruli, since Unicode 11) decode as their lowercase by the fallback. *)
let added_georgian =
  [
    ("ა", "a");
    ("ბ", "b");
    ("გ", "g");
    ("დ", "d");
    ("ე", "e");
    ("ვ", "v");
    ("ზ", "z");
    ("თ", "t");
    ("ი", "i");
    ("კ", "k");
    ("ლ", "l");
    ("მ", "m");
    ("ნ", "n");
    ("ო", "o");
    ("პ", "p");
    ("ჟ", "j");
    ("რ", "r");
    ("ს", "s");
    ("ტ", "t");
    ("უ", "ou");
    ("ფ", "p");
    ("ქ", "k");
    ("ღ", "g");
    ("ყ", "k");
    ("შ", "ch");
    ("ჩ", "tch");
    ("ც", "ts");
    ("ძ", "dz");
    ("წ", "ts");
    ("ჭ", "tch");
    ("ხ", "kh");
    ("ჯ", "dj");
    ("ჰ", "h");
    ("ჱ", "e");
    ("ჲ", "i");
    ("ჳ", "ou");
    ("ჴ", "kh");
    ("ჵ", "o");
    ("ჶ", "f");
    ("ჷ", "e");
    ("ჹ", "g");
  ]

(* Hebrew letters. Hebrew notes few vowels, so that their decoding gives the
   consonants of a name, which the crushing of the names for the search
   ([Name.crush]) compares with its Latin spellings, as it drops their vowels
   and h: כהן gives "khn", crushed as Cohen ("cn"), אברהם "abrhm" as Abraham.
   The French conventions are kept (ש "ch", צ "ts", ח "h" as in Haïm),
   without apostrophes. א and ע decode as "a", a vowel at the start of a name
   being kept by the crushing; ב כ פ decode as "b" "k" "p" whatever their dot
   (the biblical names of the French, Abraham, Jacob), their final forms ך ף
   as their only sound "kh" "f"; the Yiddish ligatures װ ױ ײ as "v" "oy"
   "ey". The vowel points and cantillation marks decode as nothing (see
   [fallback]). *)
let added_hebrew =
  [
    ("א", "a");
    ("ב", "b");
    ("ג", "g");
    ("ד", "d");
    ("ה", "h");
    ("ו", "v");
    ("ז", "z");
    ("ח", "h");
    ("ט", "t");
    ("י", "y");
    ("ך", "kh");
    ("כ", "k");
    ("ל", "l");
    ("ם", "m");
    ("מ", "m");
    ("ן", "n");
    ("נ", "n");
    ("ס", "s");
    ("ע", "a");
    ("ף", "f");
    ("פ", "p");
    ("ץ", "ts");
    ("צ", "ts");
    ("ק", "k");
    ("ר", "r");
    ("ש", "ch");
    ("ת", "t");
    ("װ", "v");
    ("ױ", "oy");
    ("ײ", "ey");
  ]

(* Arabic letters, with the letters added by Persian and Urdu. As Hebrew,
   their decoding gives the consonants of a name, crushed as its Latin
   spellings (محمد gives "mhmd", crushed as Mohamed), with the French
   conventions (ج "dj", ش "ch", خ "kh", و "ou" as in Djamel, Chérif,
   Mouloud), without apostrophes: ء (hamza) and the tatweel ـ decode as
   nothing, ا (alif), ع (ayn), ة (ta marbuta) and ى (alif maqsura) as "a",
   ق as "k", ي as "y". The letters with hamza or madda (أ إ آ ؤ ئ) decompose
   into these letters, their vowel marks (harakat) decode as nothing, and
   their presentation forms as their letter (see [compatibility]). *)
let added_arabic =
  [
    ("ء", "");
    ("ا", "a");
    ("ب", "b");
    ("ت", "t");
    ("ث", "th");
    ("ج", "dj");
    ("ح", "h");
    ("خ", "kh");
    ("د", "d");
    ("ذ", "dh");
    ("ر", "r");
    ("ز", "z");
    ("س", "s");
    ("ش", "ch");
    ("ص", "s");
    ("ض", "d");
    ("ط", "t");
    ("ظ", "z");
    ("ع", "a");
    ("غ", "gh");
    ("ف", "f");
    ("ق", "k");
    ("ك", "k");
    ("ل", "l");
    ("م", "m");
    ("ن", "n");
    ("ه", "h");
    ("و", "ou");
    ("ي", "y");
    ("ة", "a");
    ("ى", "a");
    ("ـ", "");
    ("پ", "p");
    ("چ", "tch");
    ("ژ", "j");
    ("گ", "g");
    ("ک", "k");
    ("ی", "y");
    ("ڤ", "v");
    ("ٹ", "t");
    ("ڈ", "d");
    ("ڑ", "r");
    ("ں", "n");
    ("ھ", "h");
    ("ے", "y");
  ]

let added =
  List.concat
    [
      added_latin;
      added_latin_spelling;
      added_cyrillic;
      added_armenian;
      added_georgian;
      added_hebrew;
      added_arabic;
    ]
  |> List.to_seq
  |> Seq.map (fun (c, t) ->
      (Uchar.utf_decode_uchar (String.get_utf_8_uchar c 0), t))
  |> Hashtbl.of_seq

let table_output u =
  let b = Buffer.create 4 in
  Buffer.add_utf_8_uchar b u;
  let s = Buffer.contents b in
  decode_table
    (fun _ t -> Some t)
    (fun _ c -> Some (String.make 1 c))
    (fun _ -> None)
    s 0 (String.length s)

let known u =
  match table_output u with
  | Some _ as t -> t
  | None -> Hashtbl.find_opt added u

let case_output u =
  let single m =
    match m with `Uchars [ c ] -> Some c | `Self | `Uchars _ -> None
  in
  List.find_map known
    (List.filter_map single
       [ Uucp.Case.Map.to_lower u; Uucp.Case.Map.to_upper u ])

let decompose form u =
  let n = Uunf.create form in
  let rec add acc v =
    match Uunf.add n v with
    | `Uchar c -> add (c :: acc) `Await
    | `Await | `End -> acc
  in
  List.rev (add (add [] (`Uchar u)) `End)

(* The compatibility characters of the Latin, Greek and Armenian scripts
   decode as their compatibility decomposition (NFKD), every character of
   which must decode: the Latin and Armenian ligatures (ﬁ "fi", ﬃ "ffi", ﬆ
   "st", ﬓ "mn", found in texts copied from print), the digraphs Ǆ ǅ ǆ Ǉ ǈ ǉ
   Ǌ ǋ ǌ Ǳ ǲ ǳ (Croatian), the ordinals ª º (Mª José), the modifier letters,
   superscripts and subscripts (ᵉ ʳ ᵗ ₐ in Sᵗ or Mᵉ, typing errors more
   often than not, that the search then finds so that they are corrected),
   the Roman numerals (Ⅻ "XII", as typed) and the Greek symbol forms (ϐ ϑ ϕ
   ϰ ϱ ϲ ϵ). The Arabic presentation forms of the letters and of the
   ligature lam-alef decode as their letters (ﻻ "la"); the longer ligatures
   are left out, their decoding exceeding twice their size, the bound of
   [decode_string]. The other compatibility characters, mathematical, fullwidth,
   circled or squared letters and digits, are left undecoded: they are not
   names. *)
let compatibility_ranges =
  [
    (0x00AA, 0x00AA);
    (0x00BA, 0x00BA);
    (0x01C4, 0x01CC);
    (0x01F1, 0x01F3);
    (0x02B0, 0x02B8);
    (0x02E0, 0x02E4);
    (0x03D0, 0x03D6);
    (0x03F0, 0x03F5);
    (0x03F9, 0x03F9);
    (0x1D2C, 0x1D6A);
    (0x1D78, 0x1D78);
    (0x1D9B, 0x1DBF);
    (0x2070, 0x209C);
    (0x2160, 0x2188);
    (0xFB00, 0xFB06);
    (0xFB13, 0xFB17);
    (0xFB50, 0xFBB1);
    (0xFE70, 0xFEFC);
  ]

let compatibility u =
  let c = Uchar.to_int u in
  if List.exists (fun (lo, hi) -> lo <= c && c <= hi) compatibility_ranges then
    let outputs =
      List.map known (List.filter (fun c -> Uunf.ccc c = 0) (decompose `NFKD u))
    in
    match outputs with
    | _ :: _ when List.for_all Option.is_some outputs ->
        Some (String.concat "" (List.map Option.get outputs))
    | _ -> None
  else None

(* The decoding of a character missing from the table and from [added]:
   nothing for a combining mark shared by the scripts (as U+0300..U+036F in
   the table) or of the Hebrew and Arabic scripts (vowel points, cantillation
   and Quranic marks); the decoding of its base letter for a letter
   decomposed into one letter and combining marks (Ș, ǰ, ї, ἀ, Ǯ); the
   decoding of its compatibility decomposition for the characters of
   [compatibility]; the decoding of its other case (ſ, ʉ, Ь, the Georgian
   mtavruli).
   Syllables (Hangul) and letters whose marks change the sound (kana) are
   left undecoded. *)
let fallback u =
  if Uunf.ccc u > 0 then
    match Uucp.Script.script u with
    | `Zinh | `Hebr | `Arab -> Some ""
    | _ -> None
  else
    let base =
      match List.filter (fun c -> Uunf.ccc c = 0) (decompose `NFD u) with
      | [ c ] when not (Uchar.equal c u) -> (
          match known c with Some _ as t -> t | None -> case_output c)
      | [] | _ :: _ -> None
    in
    match base with
    | Some _ as t -> t
    | None -> (
        match compatibility u with Some _ as t -> t | None -> case_output u)

(* The outputs of the table before its corrections of 2026-11, for the code
   points whose output changed: [Some] former output, or [None] for a code
   point then missing from the table, hence left undecoded. With
   [decode_table] for the others, they rebuild the former folding of the
   names ([former]), from which the bases made before are migrated. The
   letters added after the comparison with avian2/unidecode are not listed:
   they are decoded outside [decode_table], which [decode_former] ignores, as
   the fallback. *)
let former_outputs =
  [
    (0x00DF, Some "sz");
    (0x0191, None);
    (0x0192, None);
    (0x026A, None);
    (0x026E, Some "i");
    (0x0284, Some "u");
    (0x0389, Some "H");
    (0x038E, Some "Y");
    (0x0390, Some "I");
    (0x03AB, Some "Y");
    (0x03AE, Some "n");
    (0x03B0, Some "a");
    (0x0402, None);
    (0x0405, None);
    (0x0408, None);
    (0x0409, None);
    (0x040A, None);
    (0x040B, None);
    (0x040F, None);
    (0x044E, Some "yu");
    (0x0452, None);
    (0x0455, None);
    (0x0458, None);
    (0x0459, None);
    (0x045A, None);
    (0x045B, None);
    (0x045F, None);
    (0x0490, None);
    (0x0491, None);
    (0x1E20, Some "F");
    (0x1E21, Some "f");
    (0x1E22, Some "G");
    (0x1E23, Some "g");
    (0x1E9D, Some "r");
    (0x1E9E, Some "s");
    (0x014A, Some "N");
    (0x014B, Some "n");
    (0x0396, Some "DZ");
    (0x03B6, Some "dz");
    (0x044C, Some "'");
  ]
  |> List.to_seq |> Hashtbl.of_seq

let former = ref false

let decode_former fns fnc unsupported s i len =
  let d = String.get_utf_8_uchar s i in
  match
    if Uchar.utf_decode_is_valid d then
      Hashtbl.find_opt former_outputs (Uchar.to_int (Uchar.utf_decode_uchar d))
    else None
  with
  | Some t -> (
      let n = i + Uchar.utf_decode_length d in
      match t with Some t -> fns n t | None -> unsupported n)
  | None -> decode_table fns fnc unsupported s i len

(* Ъ ъ (hard sign) are silent in Russian, at the end of the words before
   1918 (Петръ, Иванъ) or before a vowel (объект), and a vowel noted "a" in
   Bulgarian (Търново Tarnovo, Бъчваров Bachvarov, България), where they come
   before a consonant: decoded as "a" before a consonant of the Russian and
   Bulgarian alphabets, as nothing otherwise. The only decoding depending on
   the next character, [n] being its offset in [s]. *)
let hard_sign s n len u =
  let consonant () =
    n < len
    &&
    let d = String.get_utf_8_uchar s n in
    Uchar.utf_decode_is_valid d
    &&
    let c = Uchar.to_int (Uchar.utf_decode_uchar d) in
    let c = if c >= 0x0410 && c <= 0x042F then c + 0x20 else c in
    List.exists
      (fun (lo, hi) -> lo <= c && c <= hi)
      [
        (0x0431, 0x0434);
        (0x0436, 0x0437);
        (0x0439, 0x043D);
        (0x043F, 0x0442);
        (0x0444, 0x0449);
      ]
  in
  match Uchar.to_int u with
  | 0x042A -> Some (if consonant () then "A" else "")
  | 0x044A -> Some (if consonant () then "a" else "")
  | _ -> None

let decode fns fnc unsupported s i len =
  if !former then decode_former fns fnc unsupported s i len
  else
    decode_table fns fnc
      (fun n ->
        let d = String.get_utf_8_uchar s i in
        if
          Char.code (String.unsafe_get s i) < 0x80
          || (not (Uchar.utf_decode_is_valid d))
          || i + Uchar.utf_decode_length d <> n
        then unsupported n
        else
          let u = Uchar.utf_decode_uchar d in
          match Hashtbl.find_opt added u with
          | Some t -> fns n t
          | None -> (
              match hard_sign s n len u with
              | Some t -> fns n t
              | None -> (
                  match fallback u with
                  | Some t -> fns n t
                  | None -> unsupported n)))
      s i len

(* [string_forall fn s] is [true] iff [fn] holds for every byte of [s]
   (vacuously [true] for [""]). Used as an ASCII fast path in
   [decode_string]: a pure-ASCII string is returned unchanged.
   Every byte is checked, including the last one, so a trailing
   non-ASCII byte still goes through [decode] and the [unsupported]
   callback. *)
let string_forall fn s =
  let len = String.length s in
  let rec loop i = i = len || (fn (String.unsafe_get s i) && loop (i + 1)) in
  loop 0

let decode_string ?unsupported s =
  if string_forall (fun c -> Char.code c < 128) s then s
  else begin
    let b = Bytes.create (String.length s * 2) in
    let unsupported =
      match unsupported with
      | Some fn -> fn
      | None ->
          fun b i n o ->
            Bytes.blit_string s i b !o (n - i);
            o := !o + n - i
    in
    let o = ref 0 in
    (* decode returns at max a string of 3 characters instead of 2
       (e.g. "\xd0\xa7" -> "TCH" *)
    let len = String.length s in
    let rec loop i =
      if i >= len then Bytes.sub_string b 0 !o
      else
        loop
        @@ decode
             (fun n s ->
               Bytes.blit_string s 0 b !o (String.length s);
               o := !o + String.length s;
               n)
             (fun n c ->
               Bytes.unsafe_set b !o c;
               incr o;
               n)
             (fun n ->
               unsupported b i n o;
               n)
             s i len
    in
    loop 0
  end
