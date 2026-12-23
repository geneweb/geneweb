(* Bulk corrections of places: the rules. The text helpers are in
   {!PlaceFixText}, the word lists in {!PlaceFixData}. *)

open PlaceFixText
module D = PlaceFixData
module Driver = Geneweb_db.Driver

type rule =
  | Dept_suffix
  | Dept_info_last
  | Dept_number
  | Address
  | Saint
  | Words
  | Commune
  | Term

let rules =
  [
    Dept_suffix;
    Dept_info_last;
    Dept_number;
    Address;
    Saint;
    Words;
    Commune;
    Term;
  ]

let rule_of_string s =
  match s with
  | "dept" -> Some Dept_suffix
  | "dept-info" -> Some Dept_info_last
  | "dept-num" -> Some Dept_number
  | "addr" -> Some Address
  | "saint" -> Some Saint
  | "words" -> Some Words
  | "commune" -> Some Commune
  | "term" -> Some Term
  | _ -> None

let string_of_rule r =
  match r with
  | Dept_suffix -> "dept"
  | Dept_info_last -> "dept-info"
  | Dept_number -> "dept-num"
  | Address -> "addr"
  | Saint -> "saint"
  | Words -> "words"
  | Commune -> "commune"
  | Term -> "term"

(* ---- departments ---- *)

let higher_keys =
  lazy (List.map PlaceTerms.cluster_key (D.other_levels @ Lazy.force D.regions))

let keys =
  lazy
    (List.map
       (fun d -> (PlaceTerms.cluster_key d, d))
       (Lazy.force D.departments)
    @ List.map (fun (a, d) -> (PlaceTerms.cluster_key a, d)) D.aliases)

let departement t =
  let t = PlaceTerms.clean_term t in
  if t = "" then None
  else List.assoc_opt (PlaceTerms.cluster_key t) (Lazy.force keys)

(* [t] is the name of a commune of the department [d] in [communes] *)
let commune_in communes t d =
  match communes with
  | Some r ->
      List.exists
        (fun (c : FrCommunes.commune) ->
          PlaceTerms.cluster_key c.dept = PlaceTerms.cluster_key d)
        (FrCommunes.find_communes r t)
  | None -> false

(* ---- words of a suburb ---- *)

(* the key of a word: lower case, without accents, "œ" read "oe" *)
let word_key w = Name.lower (Mutil.normalize_utf_8 w)
let suburb_word_keys = lazy (List.map (fun w -> (word_key w, w)) D.suburb_words)
let articles = [ "le"; "la"; "les"; "l"; "du"; "des"; "au"; "aux" ]

(* the words of [s] in [PlaceFixData.suburb_words] written as there, case and accents.
   A word joined to another by a dash is part of a name ("Pont-Hébert",
   "Château-Gontier") and is kept. *)
let fix_words s =
  let n = String.length s in
  let b = Buffer.create (n + 8) in
  (* a separator: an ASCII character other than a letter, a digit or a dash,
     or the right single quotation mark *)
  let sep_len i =
    if i + 2 < n && String.sub s i 3 = "\xE2\x80\x99" then 3
    else
      match s.[i] with
      | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' -> 0
      | c when Char.code c >= 0x80 -> 0
      | _ -> 1
  in
  let rec word_end i = if i < n && sep_len i = 0 then word_end (i + 1) else i in
  (* after an article, a word with a capital is probably a name ("Le
     Moulin", "l'Eglise", "rue du Moulin"): its case is kept, its accents
     fixed ("Le Château") *)
  let capital w =
    let c = Utf8.sub w 0 1 in
    Utf8.uppercase c = c && word_key c <> c
  in
  let rec loop i after_article =
    if i < n then
      match sep_len i with
      | 0 ->
          let j = word_end i in
          let w = String.sub s i (j - i) in
          (if String.contains w '-' then Buffer.add_string b w
           else
             match
               List.assoc_opt (word_key w) (Lazy.force suburb_word_keys)
             with
             | Some right when after_article && capital w ->
                 Buffer.add_string b (Utf8.capitalize_fst right)
             | Some right -> Buffer.add_string b right
             | None -> Buffer.add_string b w);
          loop j (List.mem (word_key w) articles)
      | l ->
          Buffer.add_string b (String.sub s i l);
          (* an article and its word are separated by a space or an
             apostrophe only *)
          loop (i + l) (after_article && (l = 3 || s.[i] = ' ' || s.[i] = '\''))
  in
  loop 0 false;
  Buffer.contents b

(* [info], going into a suburb, with its words written as in
   [PlaceFixData.suburb_words] (rule 6), but for its terms that are the names
   of communes of France *)
let suburb_info ?communes info =
  let is_commune t =
    match communes with
    | Some r -> FrCommunes.find_communes r (String.trim t) <> []
    | None -> false
  in
  String.concat ","
    (List.map
       (fun t -> if is_commune t then t else fix_words t)
       (String.split_on_char ',' info))

let dept_suffix ?communes s =
  let s' = String.trim s in
  if s' = "" || s'.[0] <> '(' then None
  else
    match String.index_opt s' ')' with
    | None -> None
    | Some close -> (
        let info = String.trim (String.sub s' 1 (close - 1)) in
        if info = "" || has_delims info then None
        else
          match separator s' (close + 1) with
          | None -> None
          | Some k -> (
              let rest = String.sub s' k (String.length s' - k) in
              match split_terms (String.trim rest) with
              | None -> None
              | Some (terms, d) -> (
                  match departement d with
                  | None -> None
                  | Some d ->
                      (* a commune of that department is a term of the
                         place, not a suburb ("Le Bourg" is a commune of
                         the Lot, a hamlet elsewhere) *)
                      let commune = commune_in communes info d in
                      let r =
                        if commune then
                          Printf.sprintf "%s, %s (%s)" info
                            (String.concat ", " terms) d
                        else
                          Printf.sprintf "[%s] - %s (%s)"
                            (suburb_info ?communes info)
                            (String.concat ", " terms) d
                      in
                      if r = s then None else Some r)))

let is_higher t =
  List.mem (PlaceTerms.cluster_key t) (Lazy.force higher_keys)
  || departement t <> None

let dept_info_last ?communes s =
  let s' = String.trim s in
  if s' = "" || s'.[0] = '(' || s'.[0] = '[' then None
  else
    match split_info s' with
    | None -> None
    | Some (rest, info) -> (
        let info = String.trim info in
        if info = "" || has_delims info || is_higher info then None
        else
          match split_terms (String.trim rest) with
          | None -> None
          | Some (terms, d) -> (
              match departement d with
              | None -> None
              | Some d ->
                  let r =
                    Printf.sprintf "[%s] - %s (%s)"
                      (suburb_info ?communes info)
                      (String.concat ", " terms) d
                  in
                  if r = s then None else Some r))

(* "50", "05" or "2A"/"2B" (Corsica): the numbers of a department *)
let number_of t =
  let t = String.trim t in
  match String.uppercase_ascii t with
  | "2A" | "02A" -> Some 201
  | "2B" | "02B" -> Some 202
  | u ->
      if
        u <> ""
        && String.length u <= 3
        && String.for_all (fun c -> c >= '0' && c <= '9') u
      then
        let n = int_of_string u in
        if n >= 1 && n <= 95 then Some n else None
      else None

let names_of_number = D.names_of_number

(* a term of a place: a department number, a department name, both
   ("Manche 50", "50-Manche", "Manche - 50") or something else *)
type term = Num of int | Name of string | Both of int * string | Other

let strip_dash s =
  let s = String.trim s in
  let n = String.length s in
  if n > 0 && s.[n - 1] = '-' then String.trim (String.sub s 0 (n - 1))
  else if n > 0 && s.[0] = '-' then String.trim (String.sub s 1 (n - 1))
  else s

(* [t] cut at the first or the last space or dash, into a number and a
   department name in either order *)
let both_of t =
  let n = String.length t in
  let cuts =
    List.concat_map
      (fun c ->
        List.filter_map Fun.id [ String.index_opt t c; String.rindex_opt t c ])
      [ ' '; '-' ]
  in
  List.find_map
    (fun i ->
      let a = strip_dash (String.sub t 0 i)
      and b = strip_dash (String.sub t (i + 1) (n - i - 1)) in
      match ((number_of a, departement b), (number_of b, departement a)) with
      | (Some k, Some d), _ | _, (Some k, Some d) -> Some (Both (k, d))
      | _ -> None)
    cuts

let term_of t =
  let t = String.trim t in
  match (number_of t, departement t) with
  | Some n, _ -> Num n
  | None, Some d -> Name d
  | None, None -> Option.value ~default:Other (both_of t)

let consistent n d = List.mem d (names_of_number n)

let dept_number ~exists s =
  match suburb_and_terms (String.trim s) with
  | None -> None
  | Some (prefix, terms) -> (
      let changed r = if r = s then None else Some r in
      let with_dept city d =
        changed (Printf.sprintf "%s%s (%s)" prefix (String.concat ", " city) d)
      in
      (* "city, 50": the same city with its department, if it exists *)
      let existing city n =
        let c = String.concat ", " city in
        List.find_map
          (fun d ->
            List.find_opt exists
              [ Printf.sprintf "%s (%s)" c d; Printf.sprintf "%s, %s" c d ])
          (names_of_number n)
        |> Fun.flip Option.bind (fun f -> changed (prefix ^ f))
      in
      let last_term rev_city last =
        match term_of last with
        | Both (n, d) when consistent n d -> with_dept (List.rev rev_city) d
        | Num n -> existing (List.rev rev_city) n
        | Both _ | Name _ | Other -> None
      in
      match List.rev terms with
      | last :: prev :: (_ :: _ as rev_city) -> (
          (* both forms in two terms: "..., 50, Manche", "..., Manche (50)",
             "... (Manche), 50" *)
          match (term_of prev, term_of last) with
          | Num n, Name d | Name d, Num n ->
              if consistent n d then with_dept (List.rev rev_city) d else None
          | (Num _ | Name _ | Both _ | Other), _ ->
              last_term (prev :: rev_city) last)
      | [ last; prev ] -> last_term [ prev ] last
      | [ _ ] | [] -> None)

(* ---- addresses ---- *)

let road_keys = word_keys D.road_words
let church_keys = word_keys D.church_words

let terms_and_dept tail =
  match split_terms (unstutter (String.trim tail)) with
  | Some (terms, d) -> Option.map (fun d -> (terms, d)) (departement d)
  | None -> None

(* a street from one or two terms, written "12, rue X" when it has a
   number: "12 rue X", "12, rue X", "rue X 12", "rue X, 12", "rue X";
   or a church: "paroisse X" *)
let street_of_terms terms =
  let terms = List.map String.trim terms in
  if List.exists (fun t -> t = "" || has_delims t) terms then None
  else
    (* the word of the road and at least one word after it *)
    let road t = starts_with_word road_keys t && String.contains t ' ' in
    let with_nb nb street = Some (nb ^ ", " ^ street) in
    match terms with
    | [ a; b ] when number_only a && road b && trailing_number b = None ->
        with_nb a b
    | [ a; b ] when road a && number_only b && trailing_number a = None ->
        with_nb b a
    | [ t ] -> (
        match leading_number t with
        | Some (nb, rest) when road rest && trailing_number rest = None ->
            with_nb nb rest
        | Some _ | None ->
            if road t then
              match trailing_number t with
              | Some (street, nb) when road street -> with_nb nb street
              | Some _ -> None
              | None -> Some t
            else if starts_with_word church_keys t then Some t
            else None)
    | _ -> None

(* the terms before the first commune of the department go into the
   suburb with the address: "12 rue X, Quartier du Port, Granville, Manche"
   gives "[12, rue X, Quartier du Port] - Granville (Manche)" *)
let with_suburb ?communes s info tail =
  match terms_and_dept tail with
  | Some (terms, d) ->
      let rec split before terms =
        match terms with
        | t :: rest when not (commune_in communes t d) ->
            split (t :: before) rest
        | _ :: _ -> Some (List.rev before, terms)
        | [] -> None
      in
      let info, terms =
        match split [] terms with
        | Some ((_ :: _ as before), terms) ->
            (String.concat ", " (info :: before), terms)
        | Some ([], _) | None -> (info, terms)
      in
      let r =
        Printf.sprintf "[%s] - %s (%s)" info (String.concat ", " terms) d
      in
      if r = s then None else Some r
  | None -> None

(* the address as the first one or two terms, the place after it *)
let address_first ?communes s segs =
  List.find_map
    (fun k ->
      match take_drop k segs with
      | Some (street, (_ :: _ as tail)) ->
          Option.bind (street_of_terms street) (fun info ->
              with_suburb ?communes s info (String.concat "," tail))
      | Some (_, []) | None -> None)
    [ 2; 1 ]

let address_last ?communes s s' segs =
  let in_parens =
    match trailing_paren s' with
    | Some (before, inside) ->
        Option.bind
          (street_of_terms (String.split_on_char ',' inside))
          (fun info -> with_suburb ?communes s info before)
    | None -> None
  in
  match in_parens with
  | Some r -> Some r
  | None ->
      let rev = List.rev segs in
      List.find_map
        (fun k ->
          match take_drop k rev with
          | Some (street, (_ :: _ as head)) ->
              Option.bind
                (street_of_terms (List.rev street))
                (fun info ->
                  with_suburb ?communes s info
                    (String.concat "," (List.rev head)))
          | Some (_, []) | None -> None)
        [ 2; 1 ]

(* a street or a church, first or last *)
let street_address ?communes s =
  let s' = String.trim s in
  if s' = "" || s'.[0] = '[' || s'.[0] = '(' then None
  else
    let segs = String.split_on_char ',' s' in
    match address_first ?communes s segs with
    | Some r -> Some r
    | None -> address_last ?communes s s' segs

(* ---- Saint ---- *)

let english_keys = word_keys D.english
let french_part_keys = word_keys D.french_parts

(* the place is in an English-speaking country: one of its terms is one of
   them, and none is a French-speaking part *)
let is_english s =
  let terms =
    String.split_on_char ',' s
    |> List.concat_map (String.split_on_char '(')
    |> List.concat_map (String.split_on_char ')')
    |> List.map (fun t -> PlaceTerms.cluster_key (String.trim t))
  in
  let has keys = List.exists (fun t -> List.mem t (Lazy.force keys)) terms in
  has english_keys && not (has french_part_keys)

(* "St" and "Ste" as words followed by a space or a dash replaced by "Saint-"
   and "Sainte-", the case kept (ST: SAINT, st: saint); in an English-speaking
   country, only when followed by a dash *)
let expand_saint ~english s =
  let n = String.length s in
  let b = Buffer.create (n + 16) in
  let word_start i =
    i = 0
    ||
    match s.[i - 1] with
    | ' ' | '-' | ',' | '(' | '[' | '/' | '\'' -> true
    | _ -> false
  in
  let abbrev i =
    (* the abbreviation at [i] and its expansion *)
    List.find_opt
      (fun (a, _) ->
        let l = String.length a in
        i + l + 1 < n
        && String.sub s i l = a
        && (s.[i + l] = '-' || ((not english) && s.[i + l] = ' '))
        && s.[i + l + 1] <> ' '
        && s.[i + l + 1] <> '-')
      [
        ("Ste", "Sainte");
        ("STE", "SAINTE");
        ("ste", "sainte");
        ("St", "Saint");
        ("ST", "SAINT");
        ("st", "saint");
      ]
  in
  let rec loop i =
    if i < n then
      match if word_start i then abbrev i else None with
      | Some (a, full) ->
          (* "St Malo": "Saint-Malo", the dash of the right spelling *)
          Buffer.add_string b full;
          Buffer.add_char b '-';
          loop (i + String.length a + 1)
      | None ->
          Buffer.add_char b s.[i];
          loop (i + 1)
  in
  loop 0;
  Buffer.contents b

let saint s =
  let r = expand_saint ~english:(is_english s) s in
  if r = s then None else Some r

let words s =
  (* the suburb only: the bracketed part at the start *)
  if String.length s < 2 || s.[0] <> '[' then None
  else
    match String.index_opt s ']' with
    | None -> None
    | Some k ->
        let sub = String.sub s 1 (k - 1) in
        let fixed = fix_words sub in
        if fixed = sub then None
        else Some ("[" ^ fixed ^ String.sub s k (String.length s - k))

(* ---- communes ---- *)

let communes_file = Filename.(concat (concat "etc" "data") "communes-fr.tsv")

let load_communes () =
  match Mutil.search_asset_opt communes_file with
  | None -> None
  | Some f -> ( try Some (FrCommunes.load f) with Sys_error _ -> None)

(* a term that already tells the department, or more: a department by its
   name or its number, a region, France... (see {!is_higher}); the communes of
   [FrCommunes] are only used for the communes *)
let precise t =
  number_of t <> None
  || is_higher t
  || List.exists
       (fun d -> PlaceTerms.cluster_key d = PlaceTerms.cluster_key t)
       D.not_departments

(* the department of the commune [t] when there is only one *)
(* the spelling of the reference of the commune [t] of the department [d]
   ("Corny sur Moselle" is "Corny-sur-Moselle"), [t] itself when it is not
   one commune of [d] *)
let official r t d =
  let key = PlaceTerms.cluster_key d in
  match
    List.sort_uniq compare
      (List.filter_map
         (fun (c : FrCommunes.commune) ->
           if PlaceTerms.cluster_key c.dept = key then Some c.name else None)
         (FrCommunes.find_communes ~former:true r t))
  with
  | [ name ] -> name
  | _ -> t

(* the communes named [t], its accents included ("Berne" is not "Berné"),
   its case, dashes and spaces ignored ("Corny sur Moselle" is
   "Corny-sur-Moselle"): without department, an accent is no slip. A former
   commune is a town of its own (Paramé), but not a term to look for next to
   another town: "Paramé, Saint-Malo" is "[Paramé] - Saint-Malo" *)
let only_department r t =
  let key x = Name.abbrev (exact_key x) in
  let k = key t in
  match
    List.filter
      (fun (c : FrCommunes.commune) -> key c.name = k)
      (FrCommunes.find_communes ~former:true r t)
  with
  | [] -> None
  | c :: l ->
      if List.for_all (fun (c' : FrCommunes.commune) -> c'.dept = c.dept) l then
        Some c.dept
      else None

(* the department [d] says nothing more on [town]: "Paris (Paris)",
   "Paris 16e (Paris)" *)
let tells_dept town d =
  let town = PlaceTerms.cluster_key town and key = PlaceTerms.cluster_key d in
  town = key
  || List.mem d D.not_departments
     && String.starts_with ~prefix:(key ^ " ") town

(* Whatever precedes the first term that is a commune of France goes into the
   suburb, when that commune is not ambiguous:
   - with a department at the end, the first commune of that department:
     "Le Moulin, Hameau, Granville, Manche" gives
     "[Le Moulin, Hameau] - Granville (Manche)";
   - without department, a last term that is the name of communes of a single
     department, the terms before it being no commune of that department
     ("Le Bourg", a commune of the Lot, is a hamlet of Granville):
     "Le Moulin, Granville" gives "[Le Moulin] - Granville (Manche)".
   The terms put into the suburb tell no department nor anything above. *)
let before_commune r s =
  let s' = String.trim s in
  let suburb before =
    List.for_all (fun t -> t <> "" && not (precise t)) before
  in
  let result before rest d =
    let r =
      Printf.sprintf "[%s] - %s (%s)"
        (String.concat ", " before)
        (String.concat ", " rest) d
    in
    if r = s then None else Some r
  in
  if s' = "" || s'.[0] = '[' || s'.[0] = '(' then None
  else
    match terms_and_dept s' with
    | Some (terms, d) -> (
        let rec split before terms =
          match terms with
          | t :: rest when not (commune_in (Some r) t d) ->
              split (t :: before) rest
          | _ :: _ -> Some (List.rev before, terms)
          | [] -> None
        in
        match split [] terms with
        | Some ((_ :: _ as before), town :: rest) when suburb before ->
            result before (official r town d :: rest) d
        | Some _ | None -> None)
    | None -> (
        match split_terms s' with
        | Some (before, town) when suburb before && not (precise town) -> (
            match only_department r town with
            | Some d
              when (not (tells_dept town d))
                   && not
                        (List.exists (fun t -> commune_in (Some r) t d) before)
              ->
                result before [ official r town d ] d
            | Some _ | None -> None)
        | Some _ | None -> None)

(* rule 4: a street, a church, or whatever precedes the first commune *)
let address ?communes s =
  match street_address ?communes s with
  | Some r -> Some r
  | None -> Option.bind communes (fun r -> before_commune r s)

(* ---- the districts of Paris, Lyon and Marseille ---- *)

let numbers =
  [
    "i";
    "ii";
    "iii";
    "iv";
    "v";
    "vi";
    "vii";
    "viii";
    "ix";
    "x";
    "xi";
    "xii";
    "xiii";
    "xiv";
    "xv";
    "xvi";
    "xvii";
    "xviii";
    "xix";
    "xx";
  ]
  |> List.mapi (fun i roman ->
      [ (string_of_int (i + 1), i + 1); (roman, i + 1) ])
  |> List.concat

(* in this order: "xieme" is 11 *)
let endings = [ "e"; "er"; "eme"; "ieme" ]

(* 16 for "16", "16eme", "xvi" and "xvie" *)
let number_of_word w =
  let cut suffix =
    if String.ends_with ~suffix w then
      let len = String.length w - String.length suffix in
      List.assoc_opt (String.sub w 0 len) numbers
    else None
  in
  match List.assoc_opt w numbers with
  | Some n -> Some n
  | None -> List.find_map cut endings

(* 16 for the postcodes and the INSEE code of a district: 75016, 75116 *)
let number_of_code city w =
  let starts =
    match city with
    | "paris" -> [ "750"; "751" ]
    | "lyon" -> [ "6900"; "6938" ]
    | _ -> [ "130"; "132" ]
  in
  if
    String.length w = 5
    && List.exists (fun prefix -> String.starts_with ~prefix w) starts
  then
    Option.map
      (fun n -> if city = "lyon" then n mod 10 else n)
      (int_of_string_opt (String.sub w 3 2))
  else None

(* The district told by [s]: "Paris XVI", "16eme arr. de Paris", "Paris 75016".
   A number alone, which may be the one of a house or of a department, counts
   only after the city and in the same term ([apart]: the city and its district
   are two terms), but for the 13 of Marseille. *)
let district r ~apart s =
  let is_mark w =
    List.mem w endings || String.starts_with ~prefix:"arr" w || w = "ardt"
  in
  let marks, words =
    String.split_on_char ' ' (filter_key s)
    |> List.map (fun w -> String.concat "" (String.split_on_char '.' w))
    |> List.filter (fun w -> w <> "" && w <> "de")
    |> List.partition is_mark
  in
  let ordinal w =
    marks <> []
    || match w.[String.length w - 1] with '0' .. '9' -> false | _ -> true
  in
  let read ~after city w =
    match number_of_word w with
    | Some n
      when ordinal w || (after && (not apart) && (city, n) <> ("marseille", 13))
      ->
        Some (city, n)
    | Some _ -> None
    | None ->
        if apart then None
        else Option.map (fun n -> (city, n)) (number_of_code city w)
  in
  let is_city w = List.mem w [ "paris"; "lyon"; "marseille" ] in
  let told =
    match words with
    | [ city; w ] when is_city city -> read ~after:true city w
    | [ w; city ] when is_city city -> read ~after:false city w
    | _ -> None
  in
  Option.bind told (fun (city, n) ->
      let ending = if n = 1 then "er" else "e" in
      match
        FrCommunes.find_communes r (Printf.sprintf "%s %d%s" city n ending)
      with
      | [ c ] -> Some c
      | _ -> None)

(* [s] with its first district written as in [r], and what follows kept:
   "Paris (16eme), France" gives "Paris 16e, France" *)
let write_district r s =
  let len = String.length s in
  let rec term_end i =
    if i < len && not (String.contains ",()" s.[i]) then term_end (i + 1) else i
  in
  let told ~apart i j = district r ~apart (String.sub s i (j - i)) in
  let rec from i =
    if i >= len then None
    else
      let j = term_end i in
      match told ~apart:false i j with
      | Some c -> Some (i, c, j)
      | None when j >= len || s.[j] = ')' -> from (j + 1)
      | None -> (
          let k = term_end (j + 1) in
          match told ~apart:true i k with
          | Some c when s.[j] = '(' && k < len && s.[k] = ')' ->
              Some (i, c, k + 1)
          | Some c -> Some (i, c, k)
          | None -> from (j + 1))
  in
  if s = "" || s.[0] = '(' then None
  else
    Option.map
      (fun (i, (c : FrCommunes.commune), j) ->
        let before = String.trim (String.sub s 0 i) in
        let after = String.trim (String.sub s j (len - j)) in
        let sep =
          if before = "" || String.ends_with ~suffix:"(" before then "" else " "
        in
        let dept = "(" ^ c.dept ^ ")" in
        let after =
          if tells_dept c.name c.dept then if after = dept then "" else after
          else if after = "" then dept
          else after
        in
        let after =
          if String.starts_with ~prefix:"(" after then " " ^ after else after
        in
        before ^ sep ^ c.name ^ after)
      (from 0)

let town_dept r s =
  let s' = String.trim s in
  if s' = "" || s'.[0] = '(' then None
  else
    let sub, rest = Place.split_suburb s' in
    let prefix = if sub = "" then "" else "[" ^ sub ^ "] - " in
    let rest = String.trim rest in
    (* "head (town)" or "head, town" or "town" *)
    let head, town, in_parens =
      match trailing_paren rest with
      | Some (before, inside) -> (String.trim before, String.trim inside, true)
      | None -> (
          match last_comma rest with
          | Some (before, after) ->
              (String.trim before, String.trim after, false)
          | None -> ("", rest, false))
    in
    let head_terms =
      if head = "" then []
      else List.map String.trim (String.split_on_char ',' head)
    in
    if
      town = "" || has_delims town || has_delims head
      || (in_parens && head = "")
      || List.exists (fun t -> t = "" || precise t) head_terms
      || precise town
    then None
    else
      match only_department r town with
      | None -> None
      | Some d when tells_dept town d -> None
      | Some d ->
          (* the town spelled as in the reference *)
          let town' = official r town d in
          let r =
            if in_parens then Printf.sprintf "%s%s, %s (%s)" prefix head town' d
            else if town' = town then Printf.sprintf "%s%s (%s)" prefix rest d
            else if head = "" then Printf.sprintf "%s%s (%s)" prefix town' d
            else Printf.sprintf "%s%s, %s (%s)" prefix head town' d
          in
          if r = s then None else Some r

let commune_dept r s =
  let sub, rest = Place.split_suburb (String.trim s) in
  let rest = String.trim rest in
  match write_district r rest with
  | Some town when town <> rest ->
      Some (if sub = "" then town else "[" ^ sub ^ "] - " ^ town)
  | Some _ | None -> town_dept r s

(* ---- foreign countries ---- *)

let foreign_keys = word_keys D.foreign_countries

let ends_abroad s =
  List.mem (PlaceTerms.cluster_key (last_term s)) (Lazy.force foreign_keys)

(* the helpers of the filters, used by the pages *)
let filter_key = filter_key
let same_name = same_name
let within = within
let has_word = has_word
let town_of = town_of

(* ---- one term edited ---- *)

type term_edit = { text : string; by : string }

let term_edit text ~by =
  if String.trim text = "" then None else Some { text; by }

(* a letter of a word at [i] (and just before [j]), an apostrophe or a dash
   being no letter *)
let letter_at s i =
  i >= 0 && i < String.length s && word_byte s.[i] && punct_at s i = 0

let letter_before s j = j > 0 && word_byte s.[j - 1] && punct_before s j = 0

(* the spans [(pos, len)] of the occurrences of the text in [s], byte for
   byte, not overlapping; a text starting (ending) with a letter does not
   start (end) inside a word *)
(* the length of the text of [s] at [i] that is [t] but for the case of its
   letters (accents included: "é" is "É", not "e") *)
(* the start of the character after the one at [i] *)
let next_char s i =
  let n = String.length s in
  let rec skip j =
    if j < n && Char.code s.[j] land 0xC0 = 0x80 then skip (j + 1) else j
  in
  skip (i + 1)

let match_at s i t =
  let n = String.length s and m = String.length t in
  let rec go i k =
    if k >= m then Some i
    else if i >= n then None
    else
      let j = next_char s i and l = next_char t k in
      let a = String.sub s i (j - i) and b = String.sub t k (l - k) in
      if
        a = b
        || String.length a = 1
           && String.length b = 1
           && Char.lowercase_ascii a.[0] = Char.lowercase_ascii b.[0]
        || (String.length a > 1 && Utf8.uppercase a = Utf8.uppercase b)
      then go j l
      else None
  in
  go i 0

let term_spans e s =
  let t = e.text in
  let n = String.length s and m = String.length t in
  let check_start = letter_at t 0 and check_end = letter_before t m in
  let rec from i acc =
    if i >= n then List.rev acc
    else
      match match_at s i t with
      | Some j
        when ((not check_start) || not (letter_before s i))
             && ((not check_end) || not (letter_at s j)) ->
          from j ((i, j - i) :: acc)
      | Some _ | None -> from (next_char s i) acc
  in
  if m = 0 then [] else from 0 []

let edit_term e s =
  match term_spans e s with
  | [] -> None
  | spans ->
      let b = Buffer.create (String.length s + 16) in
      let last =
        List.fold_left
          (fun k (pos, len) ->
            Buffer.add_string b (String.sub s k (pos - k));
            Buffer.add_string b e.by;
            pos + len)
          0 spans
      in
      Buffer.add_string b (String.sub s last (String.length s - last));
      let r = spacing (Buffer.contents b) in
      if r = s then None else Some r

let rewrite_rule ~exists ?communes ?term rule s =
  match rule with
  | Dept_suffix -> dept_suffix ?communes s
  | Dept_info_last -> dept_info_last ?communes s
  | Dept_number -> dept_number ~exists s
  | Address -> address ?communes s
  | Saint -> saint s
  | Words -> words s
  | Commune -> Option.bind communes (fun r -> commune_dept r s)
  | Term -> Option.bind term (fun e -> edit_term e s)

let rewrite ?(exists = fun _ -> false) ?communes ?term rule s =
  (* the spaces of every correction made regular *)
  Option.bind
    (Option.map spacing (rewrite_rule ~exists ?communes ?term rule s))
    (fun r -> if r = s then None else Some r)

let plan ?only ?communes ?term base rule =
  let communes =
    match (communes, rule) with
    | Some r, _ -> Some r
    | None, (Commune | Dept_suffix | Dept_info_last | Address) ->
        load_communes ()
    | None, (Dept_number | Saint | Words | Term) -> None
  in
  let places = List.map fst (PlaceTerms.place_uses base) in
  (* a string is a place of the base: used by an event *)
  let exists =
    let h = Hashtbl.create (List.length places) in
    List.iter (fun i -> Hashtbl.replace h i ()) places;
    fun str ->
      match Driver.find_string base str with
      | Some i -> Hashtbl.mem h i
      | None -> false
  in
  (match only with
    | None -> places
    | Some l ->
        (* the ids posted are kept only if they are places *)
        let h = Hashtbl.create (List.length l) in
        List.iter (fun i -> Hashtbl.replace h i ()) l;
        List.filter (Hashtbl.mem h) places)
  |> List.filter_map (fun istr ->
      let old_s = Driver.sou base istr in
      (* a term is edited wherever the wizard asks, abroad too *)
      if rule <> Term && ends_abroad old_s then None
      else
        match rewrite ~exists ?communes ?term rule old_s with
        | None -> None
        | Some new_s ->
            let new_s = Mutil.normalize_utf_8 new_s in
            if new_s = old_s then None
            else
              Some
                {
                  PlaceRename.istr;
                  old_s;
                  new_s;
                  depths = [];
                  kind = PlaceRename.New_place;
                })
  |> PlaceRename.classify base
