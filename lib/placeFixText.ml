(* Text helpers of the bulk corrections of places ({!PlaceFix}): splitting a
   place, street numbers, punctuation, Levenshtein distance and filters. *)

(* ---- splitting a place ---- *)

let has_delims s =
  String.exists (fun c -> c = '(' || c = ')' || c = '[' || c = ']') s

(* a dash: "-", or the en dash or em dash (3 bytes in UTF-8) *)
let dash_len s i =
  let n = String.length s in
  if i < n && s.[i] = '-' then 1
  else if
    i + 2 < n
    && s.[i] = '\xE2'
    && s.[i + 1] = '\x80'
    && (s.[i + 2] = '\x93' || s.[i + 2] = '\x94')
  then 3
  else 0

let rec skip_spaces s i =
  if i < String.length s && s.[i] = ' ' then skip_spaces s (i + 1) else i

(* the end of the separator starting at [i], [None] when there is none *)
let separator s i =
  let j = skip_spaces s i in
  let k =
    if j < String.length s && s.[j] = ',' then j + 1 else j + dash_len s j
  in
  let k = skip_spaces s k in
  if k > i then Some k else None

(* [Some (before, inside)] when [s] ends with parentheses: "a (b)" gives
   ("a ", "b") *)
let trailing_paren s =
  let n = String.length s in
  if n > 0 && s.[n - 1] = ')' then
    match String.rindex_opt s '(' with
    | Some i -> Some (String.sub s 0 i, String.sub s (i + 1) (n - i - 2))
    | None -> None
  else None

(* [Some (before, after)] around the last comma of [s] *)
let last_comma s =
  match String.rindex_opt s ',' with
  | Some i ->
      Some (String.sub s 0 i, String.sub s (i + 1) (String.length s - i - 1))
  | None -> None

(* "t1, ..., tn, D" or "t1, ..., tn (D)" split in ([t1; ...; tn], D) *)
let split_terms rest =
  let body =
    match trailing_paren rest with
    | Some (before, inside) -> before ^ "," ^ inside
    | None -> rest
  in
  if has_delims body then None
  else
    let terms = List.map String.trim (String.split_on_char ',' body) in
    if List.exists (fun t -> t = "") terms then None
    else
      match List.rev terms with
      | d :: (_ :: _ as rev_terms) -> Some (List.rev rev_terms, d)
      | [ _ ] | [] -> None

(* "rest, info" or "rest (info)": [Some (rest, info)] *)
let split_info s =
  match trailing_paren s with Some _ as r -> r | None -> last_comma s

(* the last term of a place: after the last comma, or in the parentheses
   ending it *)
let last_term s =
  let s = String.trim s in
  match split_info s with Some (_, t) -> String.trim t | None -> s

(* "a (b)" read as "a, b" *)
let unparen seg =
  let seg = String.trim seg in
  match trailing_paren seg with
  | Some (before, inside) -> [ before; inside ]
  | None -> [ seg ]

(* the suburb part "[x] - " kept as is, and the terms of the rest, each
   "a (b)" read as "a, b" *)
let suburb_and_terms s =
  let sub, rest = Place.split_suburb s in
  let prefix = if sub = "" then "" else "[" ^ sub ^ "] - " in
  let terms =
    List.concat_map unparen (String.split_on_char ',' rest)
    |> List.map String.trim
  in
  if List.exists (fun t -> t = "" || has_delims t) terms then None
  else Some (prefix, terms)

(* ", (" read as " (": "t, (D)" is "t (D)" *)
let unstutter tail =
  let n = String.length tail in
  let rec loop i acc =
    if i >= n then String.concat "" (List.rev acc)
    else if tail.[i] = ',' then
      let j = skip_spaces tail (i + 1) in
      if j < n && tail.[j] = '(' then loop j (" " :: acc)
      else loop (i + 1) ("," :: acc)
    else loop (i + 1) (String.make 1 tail.[i] :: acc)
  in
  loop 0 []

let take_drop k l =
  let rec aux k acc l =
    if k = 0 then Some (List.rev acc, l)
    else match l with x :: l -> aux (k - 1) (x :: acc) l | [] -> None
  in
  aux k [] l

(* ---- words and street numbers ---- *)

let word_keys words = lazy (List.map PlaceTerms.cluster_key words)

(* the first word of [s] is one of [keys] *)
let starts_with_word keys s =
  let w =
    match String.index_opt s ' ' with Some i -> String.sub s 0 i | None -> s
  in
  w <> "" && List.mem (PlaceTerms.cluster_key w) (Lazy.force keys)

let is_digit c = c >= '0' && c <= '9'

(* the end of a street number starting at [i0] in [s]: "12", "12-14",
   "12 bis", "12bis", "12b", after an optional "n°" *)
let number_end s i0 =
  let n = String.length s in
  let i0 =
    if i0 + 2 < n && s.[i0] = 'n' && String.sub s (i0 + 1) 2 = "\xC2\xB0" then
      skip_spaces s (i0 + 3)
    else i0
  in
  let rec digits i = if i < n && is_digit s.[i] then digits (i + 1) else i in
  let i = digits i0 in
  if i = i0 then None
  else
    let i =
      if i + 1 < n && s.[i] = '-' && is_digit s.[i + 1] then digits (i + 1)
      else i
    in
    let lower = String.lowercase_ascii s in
    let at_end j = j = n || s.[j] = ' ' || s.[j] = ',' in
    let suffix =
      List.find_opt
        (fun x ->
          let l = String.length x in
          i + l <= n && String.sub lower i l = x && at_end (i + l))
        [ " quater"; " bis"; " ter"; "quater"; "bis"; "ter" ]
    in
    match suffix with
    | Some x -> Some (i + String.length x)
    | None ->
        if i < n && lower.[i] >= 'a' && lower.[i] <= 'z' && at_end (i + 1) then
          Some (i + 1)
        else if at_end i then Some i
        else None

(* [t] is a street number and nothing else *)
let number_only t =
  let t = String.trim t in
  number_end t 0 = Some (String.length t)

(* [Some (number, rest)] when [s] starts with a number, then a space or a
   comma *)
let leading_number s =
  let n = String.length s in
  match number_end s 0 with
  | None -> None
  | Some j ->
      let k = skip_spaces s j in
      let k = if k < n && s.[k] = ',' then skip_spaces s (k + 1) else k in
      if k = j || k >= n then None
      else Some (String.trim (String.sub s 0 j), String.sub s k (n - k))

(* [Some (street, number)] when [s] ends with a number after a space:
   "rue X 12", "rue X n° 12 bis" *)
let trailing_number s =
  let s = String.trim s in
  let n = String.length s in
  let rec try_from i =
    if i <= 0 then None
    else
      match String.rindex_from_opt s (i - 1) ' ' with
      | None -> None
      | Some k ->
          let nb = String.trim (String.sub s (k + 1) (n - k - 1)) in
          let street = String.trim (String.sub s 0 k) in
          if number_only nb && street <> "" then
            let street =
              (* "rue X n° 12": "n°" alone before the number *)
              let l = String.length street in
              if l > 3 && String.sub street (l - 3) 3 = "n\xC2\xB0" then
                String.trim (String.sub street 0 (l - 3))
              else street
            in
            Some (street, nb)
          else try_from k
  in
  try_from n

(* ---- punctuation, distance and filters ---- *)

(* the apostrophes, dashes and non-breaking spaces of the filters: UTF-8
   encodings and their ASCII equivalent *)
let punct =
  [
    ("\xE2\x80\x99", "'") (* ’ *);
    ("\xE2\x80\x98", "'") (* ‘ *);
    ("\xCA\xBC", "'") (* ʼ *);
    ("\xCA\xBB", "'") (* ʻ *);
    ("\xC2\xB4", "'") (* ´ *);
    ("\xE2\x80\xB2", "'") (* ′ *);
    ("\xE2\x80\x90", "-") (* ‐ *);
    ("\xE2\x80\x91", "-") (* non-breaking hyphen *);
    ("\xE2\x80\x92", "-") (* ‒ *);
    ("\xE2\x80\x93", "-") (* – *);
    ("\xE2\x80\x94", "-") (* — *);
    ("\xE2\x88\x92", "-") (* − *);
    ("\xC2\xA0", " ") (* no-break space *);
    ("\xE2\x80\xAF", " ") (* narrow no-break space *);
  ]

(* the length of the punctuation of [punct] starting at [i] in [s], 0 if
   none *)
let punct_at s i =
  let n = String.length s in
  match
    List.find_opt
      (fun (e, _) ->
        let l = String.length e in
        i + l <= n && String.sub s i l = e)
      punct
  with
  | Some (e, _) -> String.length e
  | None -> 0

(* the same for the punctuation ending at [j] *)
let punct_before s j =
  match
    List.find_opt
      (fun (e, _) ->
        let l = String.length e in
        j - l >= 0 && String.sub s (j - l) l = e)
      punct
  with
  | Some (e, _) -> String.length e
  | None -> 0

let fold_punct s =
  let n = String.length s in
  let b = Buffer.create n in
  let rec loop i =
    if i < n then
      match punct_at s i with
      | 0 ->
          Buffer.add_char b s.[i];
          loop (i + 1)
      | l ->
          Buffer.add_string b (List.assoc (String.sub s i l) punct);
          loop (i + l)
  in
  loop 0;
  Buffer.contents b

(* the punctuation of [punct] that {!Place.search_key} does not fold: the
   apostrophes ’ ‘ ʼ are its own *)
let more_punct =
  List.filter
    (fun (e, _) ->
      not (List.mem e [ "\xE2\x80\x99"; "\xE2\x80\x98"; "\xCA\xBC" ]))
    punct

let fold_more s =
  let n = String.length s in
  let b = Buffer.create n in
  let rec loop i =
    if i < n then
      match
        List.find_opt
          (fun (e, _) ->
            let l = String.length e in
            i + l <= n && String.sub s i l = e)
          more_punct
      with
      | None ->
          Buffer.add_char b s.[i];
          loop (i + 1)
      | Some (e, a) ->
          Buffer.add_string b a;
          loop (i + String.length e)
  in
  loop 0;
  Buffer.contents b

(* lowered for the filters: the key of the search of places
   ({!Place.search_key}), the other apostrophes, the dashes and the no-break
   spaces folded first *)
let filter_key s = Place.search_key (fold_more s)

(* [a] and [b] are at a Levenshtein distance of [d] at most *)
let within d a b =
  if d <= 0 then a = b
  else
    let la = String.length a and lb = String.length b in
    if abs (la - lb) > d then false
    else
      let prev = Array.init (lb + 1) Fun.id and cur = Array.make (lb + 1) 0 in
      let rec rows i =
        if i > la then prev.(lb) <= d
        else (
          cur.(0) <- i;
          let best = ref cur.(0) in
          for j = 1 to lb do
            let cost = if a.[i - 1] = b.[j - 1] then 0 else 1 in
            cur.(j) <-
              min (min (prev.(j) + 1) (cur.(j - 1) + 1)) (prev.(j - 1) + cost);
            if cur.(j) < !best then best := cur.(j)
          done;
          Array.blit cur 0 prev 0 (lb + 1);
          (* no cell of the row is within [d]: the distance is greater *)
          !best <= d && rows (i + 1))
      in
      rows 1

(* the distance allowed for a key: none below 4 letters, at most 1 below 8 *)
let allowed dist key =
  let l = String.length key in
  if l < 4 then 0 else if l < 8 then min dist 1 else min dist 2

(* as [filter_key], its accents kept: "Berné" is not "Berne"; an accented
   letter is kept in capital, for its case to be ignored *)
let exact_key s =
  let s = fold_more s in
  let n = String.length s in
  let b = Buffer.create n in
  let space () =
    if Buffer.length b > 0 && Buffer.nth b (Buffer.length b - 1) <> ' ' then
      Buffer.add_char b ' '
  in
  let rec loop i =
    if i < n then (
      let c = s.[i] in
      if Char.code c < 0x80 then (
        (match c with
        | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' ->
            Buffer.add_char b (Char.lowercase_ascii c)
        | _ -> space ());
        loop (i + 1))
      else
        let rec skip j =
          if j < n && Char.code s.[j] land 0xC0 = 0x80 then skip (j + 1) else j
        in
        let j = skip (i + 1) in
        let ch = String.sub s i (j - i) in
        let u = Name.lower ch in
        if
          String.exists
            (function 'a' .. 'z' | '0' .. '9' -> true | _ -> false)
            u
        then
          if u = ch then Buffer.add_string b u
          else Buffer.add_string b (Utf8.uppercase ch)
        else space ();
        loop j)
  in
  loop 0;
  String.trim (Buffer.contents b)

let has_word ?(exact = false) ?(dist = 0) w s =
  let key = if exact then exact_key else filter_key in
  let w = key w in
  w <> ""
  &&
  let d = if exact then 0 else allowed dist w in
  if d = 0 then
    let s = " " ^ key s ^ " " and w = " " ^ w ^ " " in
    let n = String.length s and l = String.length w in
    let rec at i = i + l <= n && (String.sub s i l = w || at (i + 1)) in
    at 0
  else
    (* every run of words of [s], as many as in [w] give or take one (a
       space added or lost is a difference too) *)
    let words = Array.of_list (String.split_on_char ' ' (filter_key s)) in
    let k = List.length (String.split_on_char ' ' w) in
    let n = Array.length words in
    let run i len = String.concat " " (Array.to_list (Array.sub words i len)) in
    let rec at i =
      i < n
      && (List.exists
            (fun len -> len >= 1 && i + len <= n && within d (run i len) w)
            [ k; k - 1; k + 1 ]
         || at (i + 1))
    in
    at 0

let same_name ?(exact = false) ?(dist = 0) a b =
  if exact then exact_key a = exact_key b
  else
    let a = PlaceTerms.cluster_key (fold_punct a)
    and b = PlaceTerms.cluster_key (fold_punct b) in
    within (allowed dist b) a b

let town_of s =
  (* the new place "..., town (D)" or "[x] - town (D)": town *)
  let s = Place.without_suburb (String.trim s) in
  let s =
    match trailing_paren s with
    | Some (before, _) -> String.trim before
    | None -> s
  in
  match last_comma s with Some (_, t) -> String.trim t | None -> s

(* a byte of a word: an ASCII letter or digit, or a byte of a non-ASCII
   character *)
let word_byte c =
  match c with
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' -> true
  | c -> Char.code c >= 0x80

let spacing s =
  let n = String.length s in
  let b = Buffer.create (n + 8) in
  let last () =
    let k = Buffer.length b in
    if k = 0 then None else Some (Buffer.nth b (k - 1))
  in
  (* [pending]: a space to write before the next character, if it allows
     one *)
  let rec loop i pending =
    if i < n then
      match s.[i] with
      | ' ' -> loop (i + 1) true
      | (',' | ')' | ']') as c ->
          Buffer.add_char b c;
          loop (i + 1) (c = ',')
      | '(' ->
          (match last () with
          | None | Some ('(' | '[' | ' ') -> ()
          | Some _ -> Buffer.add_char b ' ');
          Buffer.add_char b '(';
          loop (i + 1) false
      | c ->
          (match last () with
          | Some ('(' | '[') | None -> ()
          | Some _ -> if pending then Buffer.add_char b ' ');
          Buffer.add_char b c;
          loop (i + 1) false
  in
  loop 0 false;
  Buffer.contents b
