(* Copyright (c) 1998-2007 INRIA *)

open Config
open Util
module Sosa = Geneweb_sosa
module Driver = Geneweb_db.Driver
module Gutil = Geneweb_db.Gutil
module Iper = Driver.Iper
module Server = Geneweb_http.Server
module Connection = Geneweb_http.Connection

let src = Logs.Src.create ~doc:"SearchName" "SRCH"

module Log = (val Logs.src_log src : Logs.LOG)

(* ========================================================================= *)
(* Section 1: Types and Data Structures                                     *)
(* ========================================================================= *)

type opts = {
  order : bool;
  exact1 : bool;
  incl_aliases : bool;
  absolute : bool;
}

type search_results = {
  exact : Driver.Iper.t list;
  partial : Driver.Iper.t list;
  spouse : Driver.Iper.t list;
  titled : Driver.Iper.t list;
}

let no_results = { exact = []; partial = []; spouse = []; titled = [] }

type search_case =
  | NoInput
  | PersonName of string
  | SurnameOnly of string
  | FirstNameOnly of string
  | FirstNameSurname of string * string
  | ParsedName of {
      first_name : string option;
      surname : string option;
      oc : string option;
      original : string;
      format :
        [ `Space
        | `Slash
        | `SlashOc
        | `Dot
        | `SlashSurname
        | `SlashFirstName
        | `DotOc
        | `SurnameGuess ];
          (* `SurnameGuess: a single word, or a pn starting with a particle,
             searched as a surname first (see parse_person_name). *)
    }
  | InvalidFormat of string

type name_components = {
  first_name : string option;
  surname : string option;
  oc : string option;
  person_name : string option;
  case : search_case;
}

type search_method =
  | Sosa
  | Key
  | Surname
  | FullName
  | ApproxKey
  | TitlePlace
  | PartialKey

type firstname_section = {
  persons : Driver.Iper.t list;
  variants : Mutil.StrSet.t;
}

type firstname_results = {
  direct : firstname_section;
  aliases : firstname_section;
  included : firstname_section;
  phonetic : firstname_section;
  permuted : firstname_section;
}

type normalized_string = {
  original : string;
  lower : string;
  normalized : string;
  words : string list option;
}

(* ========================================================================= *)
(* Section 2: Low-level Utilities                                           *)
(* ========================================================================= *)

let fn_sn fn sn = fn ^ " " ^ sn

let normalize_for_phonetic s =
  let buf = Buffer.create (String.length s) in
  String.iter (function ' ' | '-' -> () | c -> Buffer.add_char buf c) s;
  Buffer.contents buf

let normalize_query q =
  let q_normalized = Mutil.tr '-' ' ' q in
  let lower = Name.lower q in
  let normalized = normalize_for_phonetic lower in
  { original = q; lower; normalized; words = Some (cut_words q_normalized) }

let normalize_name n =
  let lower = Name.lower n in
  let normalized = normalize_for_phonetic lower in
  { original = n; lower; normalized; words = None }

let find_apostrophe_opt s =
  let rec aux i =
    if i >= String.length s then None
    else
      match s.[i] with
      | '\'' -> Some (i, 1)
      | '\xE2'
        when i + 2 < String.length s && s.[i + 1] = '\x80' && s.[i + 2] = '\x99'
        ->
          Some (i, 3)
      | '\xCA'
        when i + 1 < String.length s
             && (s.[i + 1] = '\xBC' || s.[i + 1] = '\xBB') ->
          Some (i, 2)
      | _ -> aux (i + 1)
  in
  aux 0

(* norm_apo must be applied BEFORE Name.lower because Name.lower
   transliterates UTF-8 sequences and may destroy the byte patterns
   that norm_apo matches (e.g. \xE2\x80\x99 curly apostrophe). *)
let norm_apo s =
  let buf = Buffer.create (String.length s) in
  let i = ref 0 in
  while !i < String.length s do
    (match s.[!i] with
    | '\'' -> Buffer.add_char buf '\''
    | '\xE2'
      when !i + 2 < String.length s
           && s.[!i + 1] = '\x80'
           && s.[!i + 2] = '\x99' ->
        Buffer.add_char buf '\'';
        i := !i + 2
    | '\xCA' when !i + 1 < String.length s && s.[!i + 1] = '\xBC' ->
        Buffer.add_char buf '\'';
        i := !i + 1
    | '\xCA' when !i + 1 < String.length s && s.[!i + 1] = '\xBB' ->
        Buffer.add_char buf '\'';
        i := !i + 1
    | c -> Buffer.add_char buf c);
    i := !i + 1
  done;
  Buffer.contents buf

let generate_apostrophe_variants s =
  (* Include a plain space as a variant so that e.g. "o brien" (stored
     without apostrophe) is found when the query is "o'brien", and
     conversely "o'brien" is found when querying "o brien".
     The space variant is only generated when the apostrophe (or space)
     follows a single-character prefix — the typical French/Irish elision
     pattern (o', d', l', j', …). *)
  let apostrophes = [ "'"; " "; "\xE2\x80\x99"; "\xCA\xBC"; "\xCA\xBB" ] in
  let apostrophes_no_space = [ "'"; "\xE2\x80\x99"; "\xCA\xBC"; "\xCA\xBB" ] in
  match find_apostrophe_opt s with
  | None -> (
      (* Query has no apostrophe. If it has a space at position 1
         (single-char prefix, e.g. "o brien"), generate apostrophe variants
         in place of that space. Otherwise leave as-is. *)
      match String.index_opt s ' ' with
      | Some pos when pos = 1 ->
          let prefix = String.sub s 0 pos in
          let suffix = String.sub s (pos + 1) (String.length s - pos - 1) in
          List.map (fun apo -> prefix ^ apo ^ suffix) apostrophes
          |> List.sort_uniq String.compare
      | _ -> [ s ])
  | Some (pos, len) ->
      (* Query has an apostrophe. Generate all apostrophe variants, and also
         a space variant if the apostrophe follows a single-char prefix. *)
      let variants = if pos = 1 then apostrophes else apostrophes_no_space in
      List.map
        (fun apo ->
          String.sub s 0 pos ^ apo
          ^ String.sub s (pos + len) (String.length s - pos - len))
        variants
      |> List.sort_uniq String.compare

let split_normalize case s =
  let s = Name.abbrev s in
  let s = if case then s else Name.lower s in
  cut_words s

let persons_to_ipers = List.map Driver.get_iper

let list_take n l =
  let rec aux acc n = function
    | [] -> List.rev acc
    | _ when n <= 0 -> List.rev acc
    | x :: xs -> aux (x :: acc) (n - 1) xs
  in
  aux [] n l

(* [sub] is a prefix of [l] (word lists). *)
let rec list_is_prefix sub l =
  match (sub, l) with
  | [], _ -> true
  | _, [] -> false
  | x :: sub', y :: l' -> x = y && list_is_prefix sub' l'

(* [sub] occurs as a contiguous sequence in [l]. *)
let rec list_occurs sub l =
  list_is_prefix sub l
  || match l with [] -> false | _ :: l' -> list_occurs sub l'

let list_drop n l =
  let rec aux n = function
    | xs when n <= 0 -> xs
    | [] -> []
    | _ :: xs -> aux (n - 1) xs
  in
  aux n l

(* String cache scoped to a single search request to avoid cross-base
   pollution when gwd serves multiple bases.  The cache is created at the
   top of [search] and threaded explicitly through the call chain; there is
   no global mutable state. *)
module StringCache = struct
  let create () : (Driver.istr, string) Hashtbl.t = Hashtbl.create 2000

  let get_cached cache base istr =
    match Hashtbl.find_opt cache istr with
    | Some s -> s
    | None ->
        let s = Driver.sou base istr in
        Hashtbl.add cache istr s;
        s
end

(* ========================================================================= *)
(* Section 3: Core Search Functions                                         *)
(* ========================================================================= *)

let generate_permutations query =
  let normalized = Mutil.tr '-' ' ' query in
  let words =
    List.filter (fun w -> w <> "") (String.split_on_char ' ' normalized)
  in
  let join = String.concat " " in
  match words with
  | [ w1; w2 ] -> [ join [ w2; w1 ] ]
  | [ w1; w2; w3 ] ->
      [
        join [ w1; w3; w2 ];
        join [ w2; w3; w1 ];
        join [ w2; w1; w3 ];
        join [ w3; w1; w2 ];
        join [ w3; w2; w1 ];
      ]
  | [ w1; w2; w3; w4 ] ->
      [
        join [ w1; w2; w4; w3 ];
        join [ w1; w3; w2; w4 ];
        join [ w1; w3; w4; w2 ];
        join [ w1; w4; w2; w3 ];
        join [ w1; w4; w3; w2 ];
        join [ w2; w1; w3; w4 ];
        join [ w2; w1; w4; w3 ];
        join [ w2; w3; w1; w4 ];
        join [ w2; w3; w4; w1 ];
        join [ w2; w4; w1; w3 ];
        join [ w2; w4; w3; w1 ];
        join [ w3; w1; w2; w4 ];
        join [ w3; w1; w4; w2 ];
        join [ w3; w2; w1; w4 ];
        join [ w3; w2; w4; w1 ];
        join [ w3; w4; w1; w2 ];
        join [ w3; w4; w2; w1 ];
        join [ w4; w1; w2; w3 ];
        join [ w4; w1; w3; w2 ];
        join [ w4; w2; w1; w3 ];
        join [ w4; w2; w3; w1 ];
        join [ w4; w3; w1; w2 ];
        join [ w4; w3; w2; w1 ];
      ]
  | _ -> []

(* Single point of truth for "[k] matches one of [p]'s misc names".
   Both sides go through norm_apo + Name.strip_lower: person_misc_names
   returns mixed-case strings, so the upstream comparison with Name.strip
   alone silently failed on capitalised names.  Used both by ApproxKey
   (via select_approx_key) and by the type-C perfect-match fallback. *)
let person_is_misc_name conf base p k =
  let k = Name.strip_lower (norm_apo k) in
  List.exists
    (fun n -> Name.strip_lower (norm_apo n) = k)
    (Driver.person_misc_names base p (nobtit conf base))

let person_is_approx_key base p k =
  let norm s = Name.strip_lower (norm_apo s) in
  let k = norm k in
  let fn = norm (Driver.p_first_name base p) in
  let sn = norm (Driver.p_surname base p) in
  k = fn ^ sn && fn <> "" && sn <> ""

let select_approx_key alias_cache conf base pl k =
  List.fold_right
    (fun p pl ->
      let iper = Driver.get_iper p in
      if person_is_approx_key base p k then (
        Some.AliasCache.add_direct alias_cache iper;
        p :: pl)
      else
        (* Same normalisation as person_is_misc_name: norm_apo first. *)
        let k_stripped = Name.strip_lower (norm_apo k) in
        let aliases = Driver.get_aliases p in
        let matched_alias =
          List.find_opt
            (fun alias_istr ->
              let alias_str = Driver.sou base alias_istr in
              Name.strip_lower (norm_apo alias_str) = k_stripped)
            aliases
        in
        match matched_alias with
        | Some alias_istr ->
            let alias_str = Driver.sou base alias_istr in
            Some.AliasCache.add_alias alias_cache iper alias_str;
            p :: pl
        | None ->
            if person_is_misc_name conf base p k then (
              Some.AliasCache.add_direct alias_cache iper;
              p :: pl)
            else pl)
    pl []

(* Equality of names for the search by title place: particles are dropped
   ([Name.abbrev]), as in the key of the names index, since the place of a
   title is entered with or without its particle ("seigneur" + "de Vezins",
   "seigneur de" + "Vezins"). *)
let norm_title_name s = Name.strip (Name.abbrev (Name.lower (norm_apo s)))

(* The names "first name + place of a title" of [p] accepted by [same] (see
   [Futil.gen_person_misc_names], which indexes these names): the titles of
   [p] himself, else those of his father, with the father. *)
let match_title_place conf base same p =
  let sou = Driver.sou base in
  let first_names =
    sou (Driver.get_first_name p)
    :: List.map sou (Driver.get_first_names_aliases p)
  in
  let matches first_names (t : _ Def.gen_title) =
    let place = sou t.t_place in
    place <> "" && List.exists (fun fn -> same (fn_sn fn place)) first_names
  in
  let own =
    List.filter
      (fun (t : _ Def.gen_title) ->
        let name =
          match t.t_name with
          | Tname n -> sou n
          | Tmain | Tnone -> sou (Driver.get_public_name p)
        in
        matches (if name = "" then first_names else name :: first_names) t)
      (nobtit conf base p)
  in
  let father =
    match (own, Driver.get_parents p) with
    | _ :: _, _ | [], None -> None
    | [], Some ifam -> (
        let father =
          Driver.poi base (Driver.get_father (Driver.foi base ifam))
        in
        match List.filter (matches first_names) (nobtit conf base father) with
        | [] -> None
        | tl -> Some (father, tl))
  in
  (own, father)

let title_place_found (own, father) = own <> [] || father <> None

let is_title_place_name conf base query p =
  let q = norm_title_name query in
  title_place_found
    (match_title_place conf base (fun n -> norm_title_name n = q) p)

(* The titles that made [p] found, shown next to his name: his own, else his
   father's ("father: seigneur de Vezins"), when their owner may be shown and
   the surname of [p] does not already end with their place. *)
let title_place_mention conf base (own, father) p =
  let sn = norm_title_name (Driver.sou base (Driver.get_surname p)) in
  let new_place (t : _ Def.gen_title) =
    let pl = norm_title_name (Driver.sou base t.t_place) in
    sn <> pl && not (String.ends_with ~suffix:(" " ^ pl) sn)
  in
  let own = List.filter new_place own in
  let father =
    Option.bind father (fun (f, tl) ->
        match List.filter new_place tl with [] -> None | tl -> Some (f, tl))
  in
  let text tl =
    String.concat ", "
      (List.map
         (fun (t : _ Def.gen_title) ->
           let ident = Driver.sou base t.t_ident in
           let place = Driver.sou base t.t_place in
           if ident = "" then place else ident ^ " " ^ place)
         tl)
  in
  match (own, father) with
  | _ :: _, _ when authorized_age conf base p -> Some (text own)
  | [], Some (f, tl) when authorized_age conf base f ->
      Some (transl_nth conf "father/mother" 0 ^ transl conf ":" ^ " " ^ text tl)
  | _ -> None

(* Persons named by their first name and an estate: "jehan de vezins" finds
   Jehan Davy, lord of Vezins, and Jehan, son of a lord of Vezins.  The names
   index is phonetic; as GeneWeb 6 did, the approximate matches are kept as
   results only when there is no better one, else they are other
   possibilities. *)
let search_by_title_place conf base query =
  let persons =
    generate_apostrophe_variants query
    |> List.concat_map (Gutil.person_not_a_key_find_all base)
    |> List.sort_uniq compare
    |> List.filter_map (Util.pget_opt conf base)
    |> List.filter (Util.visible_in_search conf base)
  in
  let crushed = Name.crush_lower query in
  let approx =
    List.filter
      (fun p ->
        title_place_found
          (match_title_place conf base
             (fun n -> Name.crush_lower n = crushed)
             p))
      persons
  in
  match List.partition (is_title_place_name conf base query) approx with
  | [], approx -> { no_results with titled = persons_to_ipers approx }
  | strict, approx ->
      {
        no_results with
        titled = persons_to_ipers strict;
        partial = persons_to_ipers approx;
      }

let search_by_sosa conf base an =
  let sosa_ref = Util.find_sosa_ref conf base in
  let sosa_nb = try Some (Sosa.of_string an) with _ -> None in
  match (sosa_ref, sosa_nb) with
  | None, _ | _, None -> None
  | Some p, Some n when n <> Sosa.zero -> (
      match
        Util.branch_of_sosa conf base n (pget conf base @@ Driver.get_iper p)
      with
      | Some (p :: _) -> Some p
      | _ -> None)
  | _ -> None

(* Search by partial key: split on first space to get fn and sn, try all
   apostrophe variants of sn. *)
let search_by_name conf base n =
  (* norm_apo before Name.lower: see the comment on norm_apo. *)
  let n1 = Name.abbrev (Name.lower (norm_apo n)) in
  match String.index_opt n1 ' ' with
  | None -> []
  | Some i ->
      let fn = String.sub n1 0 i in
      let fn_variants = generate_apostrophe_variants fn in
      let sn_raw = String.sub n1 (i + 1) (String.length n1 - i - 1) in
      let sn_variants = generate_apostrophe_variants sn_raw in
      List.concat_map
        (fun sn ->
          let p_of_sn_l, _ =
            Some.persons_of_fsname conf base Driver.base_strings_of_surname
              (Driver.spi_find (Driver.persons_of_surname base))
              Driver.get_surname sn
          in
          List.fold_left
            (fun pl (_, _, ipl) ->
              List.fold_left
                (fun pl ip ->
                  match Util.pget_opt conf base ip with
                  | None -> pl
                  | Some p ->
                      let fn1_l =
                        split_normalize false
                          (Driver.sou base (Driver.get_first_name p))
                      in
                      let fn2_l =
                        split_normalize false
                          (Driver.sou base (Driver.get_public_name p))
                      in
                      if
                        List.exists
                          (fun fnv -> List.mem fnv fn1_l || List.mem fnv fn2_l)
                          fn_variants
                      then p :: pl
                      else pl)
                pl ipl)
            [] p_of_sn_l)
        sn_variants
      |> List.sort_uniq (fun a b ->
          compare (Driver.get_iper a) (Driver.get_iper b))

let search_key_aux aux conf base an =
  let variants_an = generate_apostrophe_variants an in
  let result =
    List.fold_left
      (fun acc1 an ->
        let found = Gutil.person_not_a_key_find_all base an in
        let an, found =
          if found = [] then
            match Util.name_with_roman_number an with
            | Some an1 ->
                let found = Gutil.person_ht_find_all base an1 in
                if found = [] then (an, []) else (an1, found)
            | None -> (an, found)
          else (an, found)
        in
        let found =
          Mutil.filter_map (fun i -> Util.pget_opt conf base i) found
        in
        let found = aux conf base found an in
        List.rev_append found acc1)
      [] variants_an
  in
  Gutil.sort_uniq_person_list base result

let search_by_key conf base an =
  match Gutil.person_of_string_key base an with
  | None -> None
  | Some ip -> Util.pget_opt conf base ip

let search_key_opt conf base query =
  match search_by_key conf base query with
  | None -> []
  | Some p -> [ Driver.get_iper p ]

let search_sosa_opt conf base query =
  match search_by_sosa conf base query with
  | None -> []
  | Some p -> [ Driver.get_iper p ]

(* Whether the normalized query word [q] starts the name word [n]. *)
let starts_word n q = String.starts_with ~prefix:q.normalized n.normalized

(* [qlist] is the pre-normalized query — List.map normalize_query
   (cut_words fn) — hoisted out of the per-candidate loops: this function
   is called up to four times per person in the hot FullName path. *)
let match_fn_lists qlist fn1_l opts =
  let nlist = List.map normalize_name fn1_l in
  let passes_basic_test =
    if opts.exact1 then
      let qsorted =
        List.sort compare (List.map (fun q -> q.normalized) qlist)
      in
      let nsorted =
        List.sort compare (List.map (fun n -> n.normalized) nlist)
      in
      qsorted = nsorted
    else
      (* A query word must start a word of the first name: "ann" finds
         Anne and Annette, "anne" finds Marie Anne, Anne-Françoise, but no
         longer Jeanne or Johannes. *)
      List.for_all (fun q -> List.exists (fun n -> starts_word n q) nlist) qlist
  in
  let passes_order_test =
    if opts.order then
      if opts.exact1 then
        let rec in_order qs ns =
          match qs with
          | [] -> true
          | q :: qs' ->
              let rec advance rest =
                match rest with
                | [] -> false
                | n :: ns' ->
                    if n.normalized = q.normalized then in_order qs' ns'
                    else advance ns'
              in
              advance ns
        in
        in_order qlist nlist
      else
        let rec in_order qs ns =
          match qs with
          | [] -> true
          | q :: qs' ->
              let rec find_next rest =
                match rest with
                | [] -> false
                | n :: ns' ->
                    if starts_word n q then in_order qs' ns' else find_next ns'
              in
              find_next ns
        in
        in_order qlist nlist
    else true
  in
  passes_basic_test && passes_order_test

(* Filter a person list by first name using StringCache for fast istr lookup.
   The [cache] argument is a per-request Hashtbl created at the top of
   [search] and threaded down to avoid any global mutable state.
   Batching removed: all processing is in-memory so batching only added
   complexity without benefit. *)
let search_for_multiple_fn cache conf base fn pl opts =
  Log.debug (fun k ->
      k "      search_for_multiple_fn fn=%S order=%b exact1=%b" fn opts.order
        opts.exact1);
  let qlist = List.map normalize_query (cut_words fn) in
  let result =
    List.fold_left
      (fun acc p ->
        if not (Util.visible_in_search conf base p) then acc
        else
          let fn1 =
            StringCache.get_cached cache base (Driver.get_first_name p)
          in
          let fn1_l = split_normalize false fn1 in
          let fn2 =
            StringCache.get_cached cache base (Driver.get_public_name p)
          in
          let fn2_l = split_normalize false fn2 in
          if match_fn_lists qlist fn1_l opts || match_fn_lists qlist fn2_l opts
          then p :: acc
          else acc)
      [] pl
  in
  Log.debug (fun k ->
      k "      search_for_multiple_fn -> %d" (List.length result));
  result

let iper_set_of_lists lists =
  List.fold_left
    (List.fold_left (fun s p -> Iper.Set.add (Driver.get_iper p) s))
    Iper.Set.empty lists

(* Partition a person list into (exact, partial) in a single pass:
   exact   = persons matching with opts.exact1 = true
   partial = persons matching with opts.exact1 = false (which includes
             everything in exact, by construction of match_fn_lists).
   Equivalent in result to two consecutive search_for_multiple_fn calls
   (one with exact1=true, one with exact1=false) but traverses pl once
   and looks up StringCache once per person. *)
let partition_for_multiple_fn cache conf base fn pl opts =
  let qlist = List.map normalize_query (cut_words fn) in
  let opts_partial = { opts with exact1 = false } in
  let exact, partial =
    List.fold_left
      (fun (ex, pa) p ->
        if not (Util.visible_in_search conf base p) then (ex, pa)
        else
          let fn1 =
            StringCache.get_cached cache base (Driver.get_first_name p)
          in
          let fn1_l = split_normalize false fn1 in
          let fn2 =
            StringCache.get_cached cache base (Driver.get_public_name p)
          in
          let fn2_l = split_normalize false fn2 in
          let m_partial =
            match_fn_lists qlist fn1_l opts_partial
            || match_fn_lists qlist fn2_l opts_partial
          in
          if not m_partial then (ex, pa)
          else
            let m_exact =
              opts.exact1
              && (match_fn_lists qlist fn1_l opts
                 || match_fn_lists qlist fn2_l opts)
            in
            if m_exact then (p :: ex, pa) else (ex, p :: pa))
      ([], []) pl
  in
  Log.debug (fun k ->
      k "        partition_for_multiple_fn: %d exact, %d partial"
        (List.length exact) (List.length partial));
  (exact, partial)

(* Iterate partition_for_multiple_fn over a list of fn variants,
   union the results, dedupe by iper, and restore the
   exact ⊂ partial invariant across variants: an iper that
   passes exact1=true for any one fn variant is classified as
   exact globally, even if it would only pass exact1=false for
   another variant. *)
let partition_for_multiple_fn_variants cache conf base variants_fn pl opts =
  let exact, partial =
    List.fold_left
      (fun (ex_acc, pa_acc) fn_v ->
        let ex, pa = partition_for_multiple_fn cache conf base fn_v pl opts in
        (List.rev_append ex ex_acc, List.rev_append pa pa_acc))
      ([], []) variants_fn
  in
  let cmp a b = compare (Driver.get_iper a) (Driver.get_iper b) in
  let exact = List.sort_uniq cmp exact in
  let exact_ipers = iper_set_of_lists [ exact ] in
  let partial =
    List.sort_uniq cmp partial
    |> List.filter (fun p -> not (Iper.Set.mem (Driver.get_iper p) exact_ipers))
  in
  (exact, partial)

(* Exact, whole-word and phonetic surname candidates, reading each surname
   index bucket once.  Used by the FullName and Surname methods.

   Previously search_exact (once per apostrophe variant), search_phonetic
   and a whole-word search (search_word_in_surname, now removed) each read
   the bucket and loaded the persons
   of the strings they kept, so persons carrying the exact surname were
   loaded several times.  Here the index strings are classified first and
   the persons of each kept string are fetched once.

   An index bucket is keyed on the crush code of the name.  Apostrophe
   variants do not always share it (Name.lower keeps the transliterated
   curly apostrophe but turns ' into a space), so one bucket is read per
   distinct crush code among the variants -- usually just one.

   Classification of an index string (same tests as before):
   - exact: Name.lower of its nominative form equals that of a variant;
   - word: the variant occurs as a contiguous sequence of its words
     (compound surnames: "vivier" -> "de Lagoutte du Vivier",
     "de belloy" -> "de Belloy de Saint-Lienard");
   - phonetic: its crush code, or the one of a piece or a component, is
     the query's.
   Visibility filters are unchanged: exact and word candidates exclude
   restricted persons (as persons_of_fsname did through pget); phonetic
   candidates exclude persons with an empty name and hidden persons.

   Behaviour change: the whole-word search went through persons_of_fsname,
   which keeps only the exact strings as soon as one exists, so "vivier"
   did not find "de Lagoutte du Vivier" when some plain "Vivier" existed.
   Classifying the strings directly removes that restriction. *)
let rec search_surname_candidates conf base variants =
  (* [variants]: the apostrophe variants of the queried surname (non-empty). *)
  let variant_lowers =
    List.sort_uniq String.compare (List.map Name.lower variants)
  in
  let q_crushed = Name.crush_lower (List.hd variants) in
  (* Equality of the crush codes of the query and of the surname, one of its
     pieces or one of its components (particles left out).  Formerly the
     code of a long query was only required to be contained in the code of
     the surname: "flichy" ("flc") matched "de La Roche Foulques"
     ("lrcflc"), "Emptoz Falcoz" or "de Félice-Grin".  The components,
     indexed by gwc, find a compound surname by one of its parts. *)
  let particles = Driver.base_particles base in
  let sounds_like str =
    Name.crush_lower str = q_crushed
    || List.exists
         (fun c -> Name.crush_lower c = q_crushed)
         (Mutil.surnames_pieces str @ Mutil.surname_components particles str)
  in
  (* One representative variant per distinct crush code, i.e. per bucket. *)
  (* Word lists of the variants, for the whole-word test: the variant must
     occur as a contiguous word sequence ([list_occurs]).  A one-word
     variant reduces to plain membership.  Previously each word of the
     index string was compared with the whole variant, so a multi-word
     variant ("de belloy") never matched a longer compound surname. *)
  let variant_words =
    List.filter_map
      (fun v -> match cut_words v with [] -> None | ws -> Some ws)
      variant_lowers
  in
  let reps =
    List.fold_left
      (fun acc v ->
        let c = Name.crush_lower v in
        if List.mem_assoc c acc then acc else (c, v) :: acc)
      [] variants
  in
  let seen = Hashtbl.create 64 in
  let istrl =
    List.concat_map
      (fun (_, v) ->
        try Driver.base_strings_of_surname base v with Not_found -> [])
      reps
    |> List.filter (fun istr ->
        if Hashtbl.mem seen istr then false
        else (
          Hashtbl.add seen istr ();
          true))
  in
  let spi = Driver.spi_find (Driver.persons_of_surname base) in
  let exact = ref Iper.Set.empty in
  let word = ref Iper.Set.empty in
  let phon = ref Iper.Set.empty in
  let n_kept = ref 0 and n_persons = ref 0 in
  List.iter
    (fun istr ->
      let str = Driver.sou base istr in
      let nom_lower = Name.lower (Mutil.nominative str) in
      let is_exact = List.mem nom_lower variant_lowers in
      let is_word =
        let toks = cut_words nom_lower in
        List.exists (fun vw -> list_occurs vw toks) variant_words
      in
      let is_phon = sounds_like str in
      if is_exact || is_word || is_phon then (
        incr n_kept;
        let iperl = spi istr in
        n_persons := !n_persons + List.length iperl;
        List.iter
          (fun ip ->
            (* One visibility test for the three groups (previously exact
               and word only checked is_restricted, phonetic only empty and
               hidden names). *)
            if Util.visible_in_search_ip conf base ip then (
              if is_exact then exact := Iper.Set.add ip !exact;
              if is_word then word := Iper.Set.add ip !word;
              if is_phon then phon := Iper.Set.add ip !phon))
          iperl))
    istrl;
  Log.debug (fun k ->
      k
        "      surname candidates %S (crush %S, %d bucket(s)): %d index \
         strings, %d kept, %d persons -> %d exact, %d word, %d phonetic"
        (List.hd variants) q_crushed (List.length reps) (List.length istrl)
        !n_kept !n_persons (Iper.Set.cardinal !exact) (Iper.Set.cardinal !word)
        (Iper.Set.cardinal !phon));
  (Iper.Set.elements !exact, Iper.Set.elements !phon, Iper.Set.elements !word)

(* Persons whose name (surname or first name, depending on [base_strings]
   and [spi_find]) sounds like [query].
   The crush test only depends on the name string, so it is applied to the
   index strings BEFORE their persons are loaded.  An index bucket also
   holds strings that do not sound like the query (hash collisions,
   compound names indexed by one of their pieces); previously all their
   persons were read with [Driver.poi] and discarded afterwards.  The
   result is unchanged, since [spi_find istr] returns exactly the persons
   whose name is [istr].
   Short crush codes (<=2 chars) require exact equality, to avoid e.g. "Le"
   or "lea" (-> "l") matching every name containing an "l" phoneme; longer
   codes are specific enough for substring containment. *)
and search_phonetic_generic ?(by_word = false) conf base query base_strings
    spi_find =
  let query_crushed = Name.crush_lower query in
  let test c =
    if String.length query_crushed <= 2 then c = query_crushed
    else Mutil.contains c query_crushed
  in
  (* [by_word]: also accept an index string one of whose words sounds like
     [query].  Needed when [query] is one word of a multi-word query: the
     index files "Jean-Pierre" under "jean" and "pierre" as well as
     under the whole name, but the whole-name code "jnpr" never equals
     the short code "jn", so the string was found and then discarded. *)
  let sounds_like s =
    test (Name.crush_lower s)
    || by_word
       && List.exists
            (fun w -> test (Name.crush_lower w))
            (cut_words (Name.lower s))
  in
  try
    let istrl = base_strings base query in
    let kept_istrl =
      List.filter (fun istr -> sounds_like (Driver.sou base istr)) istrl
    in
    let ddr_iperl = ref Iper.Set.empty in
    let n_raw = ref 0 and n_rejected = ref 0 in
    List.iter
      (fun istr ->
        let iperl = spi_find istr in
        n_raw := !n_raw + List.length iperl;
        List.iter
          (fun ip ->
            if not (Iper.Set.mem ip !ddr_iperl) then
              if Util.visible_in_search_ip conf base ip then
                ddr_iperl := Iper.Set.add ip !ddr_iperl
              else incr n_rejected)
          iperl)
      kept_istrl;
    Log.debug (fun k ->
        k
          "      phonetic %S (crush %S): %d index strings, %d sound alike \
           [%s], %d persons, %d not visible -> %d kept"
          query query_crushed (List.length istrl) (List.length kept_istrl)
          (String.concat "; " (List.map (Driver.sou base) kept_istrl))
          !n_raw !n_rejected
          (Iper.Set.cardinal !ddr_iperl));
    Iper.Set.elements !ddr_iperl
  with Not_found ->
    Log.debug (fun k -> k "      phonetic %S: Not_found" query);
    []

and search_firstname_phonetic ?by_word conf base query =
  search_phonetic_generic ?by_word conf base query
    Driver.base_strings_of_first_name
    (Driver.spi_find (Driver.persons_of_first_name base))

let deduplicate_collect ipers f =
  let seen = Hashtbl.create 1000 in
  let result = ref [] in
  List.iter
    (fun ip ->
      if not (Hashtbl.mem seen ip) then (
        Hashtbl.add seen ip ();
        match f ip with Some x -> result := x :: !result | None -> ()))
    ipers;
  List.rev !result

let deduplicate_partition ipers classify =
  let seen = Hashtbl.create 1000 in
  let matched = ref [] in
  let unmatched = ref [] in
  List.iter
    (fun ip ->
      if not (Hashtbl.mem seen ip) then (
        Hashtbl.add seen ip ();
        if classify ip then matched := ip :: !matched
        else unmatched := ip :: !unmatched))
    ipers;
  (List.rev !matched, List.rev !unmatched)

(* Search first name direct index, trying all apostrophe variants of the
   query so that e.g. "O'Brien" finds "O'Brien" regardless of apostrophe
   encoding. *)
let search_firstname_direct conf base query =
  let all_ipers =
    if query = "" then []
    else
      let crushed = Name.crush_lower query in
      let variants = generate_apostrophe_variants query in
      List.concat_map
        (fun variant ->
          try
            let istrl =
              List.filter
                (fun istr ->
                  Mutil.contains
                    (Name.crush_lower (Driver.sou base istr))
                    crushed)
                (Driver.base_strings_of_first_name base variant)
            in
            let spi_find =
              Driver.spi_find (Driver.persons_of_first_name base)
            in
            List.concat_map spi_find istrl
          with Not_found -> [])
        variants
  in
  deduplicate_collect all_ipers (fun ip ->
      if Util.visible_in_search_ip conf base ip then Some ip else None)

(* Search first-name aliases, trying all apostrophe variants of both the
   query and the stored alias strings. *)
let search_firstname_aliases conf base query =
  let query_variants = generate_apostrophe_variants query in
  let query_lower_variants = List.map Name.lower query_variants in
  let all_misc_matches =
    List.concat_map
      (fun variant -> Gutil.person_not_a_key_find_all base variant)
      query_variants
    |> List.sort_uniq compare
  in
  List.fold_left
    (fun acc ip ->
      let p = Driver.poi base ip in
      if not (Util.visible_in_search conf base p) then acc
      else
        let aliases = Driver.get_first_names_aliases p in
        match
          List.find_opt
            (fun alias_istr ->
              let alias_str = Name.lower (Driver.sou base alias_istr) in
              List.mem alias_str query_lower_variants)
            aliases
        with
        | Some alias_istr ->
            let alias_str = Driver.sou base alias_istr in
            (ip, alias_str) :: acc
        | None -> acc)
    [] all_misc_matches

let search_firstname_phonetic_split alias_cache conf base query =
  let query_lower = Name.lower query in
  let query_norm = normalize_for_phonetic query_lower in
  let query_words = cut_words query_lower in
  let nb_words = List.length query_words in
  let phonetic_iperl =
    if nb_words <= 1 then search_firstname_phonetic conf base query_lower
    else
      let word_results =
        List.map
          (fun w -> (w, search_firstname_phonetic ~by_word:true conf base w))
          query_words
      in
      let all_candidates = List.flatten (List.map snd word_results) in
      (* Every query word must sound like one of the words of the first
         name (crush equality for codes <= 2 chars, containment otherwise).
         A literal substring test here would drop exactly the spelling
         variants the phonetic lookup was meant to find ("jan pier" ->
         "Jean-Pierre"). *)
      let word_codes =
        List.map (fun (w, _) -> Name.crush_lower w) word_results
        |> List.filter (fun c -> c <> "")
      in
      let sounds_like c fc =
        if String.length c <= 2 then fc = c else Mutil.contains fc c
      in
      deduplicate_collect all_candidates (fun ip ->
          let p = Driver.poi base ip in
          let fn = Driver.sou base (Driver.get_first_name p) in
          let fn_codes =
            List.map Name.crush_lower (cut_words (Name.lower fn))
          in
          let matches_all_words =
            List.for_all
              (fun c -> List.exists (sounds_like c) fn_codes)
              word_codes
          in
          if matches_all_words then Some ip else None)
  in
  let firstname_variants = ref Mutil.StrSet.empty in
  let classify ip =
    Some.AliasCache.add_direct alias_cache ip;
    let p = Driver.poi base ip in
    let fn = Driver.sou base (Driver.get_first_name p) in
    let fn_norm = normalize_for_phonetic (Name.lower fn) in
    let is_match = Mutil.contains fn_norm query_norm in
    if is_match then (
      if fn <> "" then
        firstname_variants := Mutil.StrSet.add fn !firstname_variants;
      true)
    else false
  in
  let exact, partial = deduplicate_partition phonetic_iperl classify in
  (exact, partial, !firstname_variants)

let search_with_ngrams_complement conf base _query query_words =
  let nb_words = List.length query_words in
  if nb_words = 0 || nb_words = 1 || nb_words > 4 then []
  else
    (* search_phonetic_generic crushes the query itself (and catches
       Not_found): pass the raw n-gram, not a pre-crushed code. *)
    search_firstname_phonetic conf base (String.concat "" query_words)

(* Phonetic ngrams complement: searches the first-name index using
   crush(concat(query_words)) as a single-token n-gram, then keeps only
   results whose normalized crushed first name contains the query's
   normalized crush.  Caller is responsible for any alias handling — this
   function does not invoke search_firstname_aliases. *)
let search_firstname_phonetic_ngrams alias_cache conf base query =
  let query_lower = Name.lower query in
  let query_norm = normalize_for_phonetic query_lower in
  let query_norm_crushed = Name.crush query_norm in
  let query_words = cut_words query_lower in
  let phonetic_iper =
    search_with_ngrams_complement conf base query query_words
  in
  let phonetic_results =
    deduplicate_collect phonetic_iper (fun ip ->
        let p = Driver.poi base ip in
        let fn = Driver.sou base (Driver.get_first_name p) in
        let fn_lower = Name.lower fn in
        let fn_norm = normalize_for_phonetic fn_lower in
        let fn_norm_crushed = Name.crush fn_norm in
        if Mutil.contains fn_norm_crushed query_norm_crushed then (
          Some.AliasCache.add_direct alias_cache ip;
          Some ip)
        else None)
  in
  Log.debug (fun k ->
      k "  Phonetic ngrams: %d candidates -> %d after dedup"
        (List.length phonetic_iper)
        (List.length phonetic_results));
  phonetic_results

(* Search first names with full apostrophe-variant support.
   Renamed from search_firstname_with_cache: no caching was ever performed
   here, so the old name was misleading. *)
let search_firstname alias_cache conf base query opts =
  if opts.absolute then
    let istrl =
      try Driver.base_strings_of_first_name base query with Not_found -> []
    in
    let exact_ips =
      List.fold_left
        (fun acc istr ->
          let str = Driver.sou base istr in
          if str = query then
            List.rev_append
              (Driver.spi_find (Driver.persons_of_first_name base) istr)
              acc
          else acc)
        [] istrl
      |> List.filter (Util.visible_in_search_ip conf base)
    in
    {
      direct = { persons = exact_ips; variants = Mutil.StrSet.empty };
      aliases = { persons = []; variants = Mutil.StrSet.empty };
      permuted = { persons = []; variants = Mutil.StrSet.empty };
      included = { persons = []; variants = Mutil.StrSet.empty };
      phonetic = { persons = []; variants = Mutil.StrSet.empty };
    }
  else
    let nq = normalize_query query in
    let nb_words = match nq.words with Some w -> List.length w | None -> 0 in
    Log.debug (fun k ->
        k "    search_firstname query=%S aliases=%b order=%b exact1=%b" query
          opts.incl_aliases opts.order opts.exact1);
    let query_variants = generate_apostrophe_variants query in
    let query_lower_variants = List.map Name.lower query_variants in
    let istrl =
      List.concat_map
        (fun variant ->
          try Driver.base_strings_of_first_name base variant
          with Not_found -> [])
        query_variants
      |> List.sort_uniq compare
    in
    let exact_istrl, other_istrl =
      List.partition
        (fun istr ->
          let str = Name.lower (Driver.sou base istr) in
          List.mem str query_lower_variants)
        istrl
    in
    (* Persons read from the index are filtered here: the first-name
       display (display_firstname_results) does not go through
       handle_search_results and its p_auth_sp filter. *)
    let exact_ips =
      List.concat_map
        (fun istr -> Driver.spi_find (Driver.persons_of_first_name base) istr)
        exact_istrl
      |> List.filter (Util.visible_in_search_ip conf base)
    in
    List.iter (fun ip -> Some.AliasCache.add_direct alias_cache ip) exact_ips;
    let other_ips =
      if opts.exact1 then []
      else
        List.concat_map
          (fun istr -> Driver.spi_find (Driver.persons_of_first_name base) istr)
          other_istrl
        |> List.filter (Util.visible_in_search_ip conf base)
    in
    List.iter (fun ip -> Some.AliasCache.add_direct alias_cache ip) other_ips;
    let normalize_person ip =
      let p = Driver.poi base ip in
      let fn = Driver.sou base (Driver.get_first_name p) in
      (normalize_name fn, ip)
    in
    let direct_exact =
      List.map
        (fun ip ->
          ( normalize_name
              (Driver.sou base (Driver.get_first_name (Driver.poi base ip))),
            ip ))
        exact_ips
    in
    let direct_included = List.map normalize_person other_ips in
    let exact_variants =
      List.fold_left
        (fun acc (n, _) ->
          if n.original <> "" then Mutil.StrSet.add n.original acc else acc)
        Mutil.StrSet.empty direct_exact
    in
    let alias_results, alias_variants =
      if opts.incl_aliases then (
        let aliases = search_firstname_aliases conf base query in
        List.iter
          (fun (ip, alias) -> Some.AliasCache.add_alias alias_cache ip alias)
          aliases;
        let norm_alias =
          List.map (fun (ip, _) -> normalize_person ip) aliases
        in
        ( List.map snd norm_alias,
          List.fold_left
            (fun acc (n, _) ->
              if n.original <> "" then Mutil.StrSet.add n.original acc else acc)
            Mutil.StrSet.empty norm_alias ))
      else ([], Mutil.StrSet.empty)
    in
    (* Permutations for order-insensitive first-name search, up to 4 words. *)
    let permuted_persons, permuted_variants =
      if opts.order && nb_words > 1 && nb_words < 5 then (
        let perms = generate_permutations query in
        let seen_perm = Hashtbl.create 100 in
        List.iter
          (fun ip -> Hashtbl.add seen_perm ip ())
          (List.map snd direct_exact);
        List.iter (fun ip -> Hashtbl.add seen_perm ip ()) alias_results;
        List.fold_left
          (fun (acc_persons, acc_vars) perm_query ->
            let perm_query_norm =
              normalize_for_phonetic (Name.lower perm_query)
            in
            let perm_query_crushed = Name.crush_lower perm_query in
            let perm_direct = search_firstname_direct conf base perm_query in
            List.iter
              (fun ip -> Some.AliasCache.add_direct alias_cache ip)
              perm_direct;
            let perm_alias =
              if opts.incl_aliases then
                search_firstname_aliases conf base perm_query
              else []
            in
            List.iter
              (fun (ip, alias) ->
                Some.AliasCache.add_alias alias_cache ip alias)
              perm_alias;
            let perm_all = perm_direct @ List.map fst perm_alias in
            let filtered_perm =
              List.filter
                (fun ip ->
                  if Hashtbl.mem seen_perm ip then false
                  else
                    let p = Driver.poi base ip in
                    let fn = Driver.sou base (Driver.get_first_name p) in
                    let fn_norm = normalize_for_phonetic (Name.lower fn) in
                    let fn_crushed = Name.crush_lower fn in
                    let matches =
                      Mutil.contains fn_crushed perm_query_crushed
                      && Mutil.contains fn_norm perm_query_norm
                    in
                    if matches then Hashtbl.add seen_perm ip ();
                    matches)
                perm_all
            in
            let perm_vars =
              List.fold_left
                (fun acc ip ->
                  let n, _ = normalize_person ip in
                  if n.original <> "" then Mutil.StrSet.add n.original acc
                  else acc)
                acc_vars filtered_perm
            in
            (List.rev_append filtered_perm acc_persons, perm_vars))
          ([], Mutil.StrSet.empty) perms
        |> fun (ps, vars) -> (List.rev ps, vars))
      else ([], Mutil.StrSet.empty)
    in
    let included_iper, included_variants, phonetic_iper, phonetic_variants =
      if not opts.exact1 then (
        let query_crushed = Name.crush_lower nq.lower in
        let direct_included_results = List.map snd direct_included in
        let phonetic_ngrams =
          if opts.incl_aliases then
            search_firstname_phonetic_ngrams alias_cache conf base query
          else []
        in
        let exact_phonetic, partial_phonetic, _ =
          search_firstname_phonetic_split alias_cache conf base query
        in
        let all_phonetic = phonetic_ngrams @ exact_phonetic in
        let contains_query = ref [] in
        let other_phonetic = ref [] in
        let seen = Hashtbl.create 1000 in
        List.iter (fun ip -> Hashtbl.add seen ip ()) (List.map snd direct_exact);
        List.iter (fun ip -> Hashtbl.add seen ip ()) alias_results;
        List.iter (fun ip -> Hashtbl.add seen ip ()) permuted_persons;
        let process_list lst f =
          List.iter
            (fun ip ->
              if not (Hashtbl.mem seen ip) then (
                Hashtbl.add seen ip ();
                f ip))
            lst
        in
        (* When the phonetic crush code is very short (<=2 chars), substring
           containment is too broad: "lea"->"l" would match "Louis"->"ls",
           "Jean Louis"->"jnl", etc.  Require exact crush equality instead. *)
        let phonetic_matches fn_crushed =
          if String.length query_crushed <= 2 then fn_crushed = query_crushed
          else Mutil.contains fn_crushed query_crushed
        in
        process_list direct_included_results (fun ip ->
            let n, _ = normalize_person ip in
            if Mutil.contains n.lower nq.lower then
              contains_query := ip :: !contains_query
            else
              let fn_crushed = Name.crush_lower n.lower in
              if phonetic_matches fn_crushed then
                other_phonetic := ip :: !other_phonetic);
        process_list all_phonetic (fun ip ->
            let n, _ = normalize_person ip in
            if Mutil.contains n.lower nq.lower then
              contains_query := ip :: !contains_query
            else
              let fn_crushed = Name.crush_lower n.lower in
              if phonetic_matches fn_crushed then
                other_phonetic := ip :: !other_phonetic);
        process_list partial_phonetic (fun ip ->
            let n, _ = normalize_person ip in
            let fn_crushed = Name.crush_lower n.lower in
            if phonetic_matches fn_crushed then
              other_phonetic := ip :: !other_phonetic);
        let included_iper = List.rev !contains_query in
        let included_variants =
          List.fold_left
            (fun acc ip ->
              let n, _ = normalize_person ip in
              if n.original <> "" then Mutil.StrSet.add n.original acc else acc)
            Mutil.StrSet.empty included_iper
        in
        let phonetic_iper = List.rev !other_phonetic in
        let phonetic_variants =
          List.fold_left
            (fun acc ip ->
              let n, _ = normalize_person ip in
              if n.original <> "" then Mutil.StrSet.add n.original acc else acc)
            Mutil.StrSet.empty phonetic_iper
        in
        (included_iper, included_variants, phonetic_iper, phonetic_variants))
      else ([], Mutil.StrSet.empty, [], Mutil.StrSet.empty)
    in
    Log.debug (fun k ->
        k
          "    -> %d results (%d exact, %d alias, %d permuted, %d included, %d \
           phonetic)"
          (List.length direct_exact + List.length alias_results
          + List.length permuted_persons
          + List.length included_iper + List.length phonetic_iper)
          (List.length direct_exact)
          (List.length alias_results)
          (List.length permuted_persons)
          (List.length included_iper)
          (List.length phonetic_iper));
    {
      direct =
        { persons = List.map snd direct_exact; variants = exact_variants };
      aliases = { persons = alias_results; variants = alias_variants };
      permuted = { persons = permuted_persons; variants = permuted_variants };
      included = { persons = included_iper; variants = included_variants };
      phonetic = { persons = phonetic_iper; variants = phonetic_variants };
    }

let group_by_surname base ipers =
  let groups = Hashtbl.create 10 in
  List.iter
    (fun ip ->
      let p = Driver.poi base ip in
      let sn = Driver.sou base (Driver.get_surname p) in
      let current = try Hashtbl.find groups sn with Not_found -> [] in
      Hashtbl.replace groups sn (p :: current))
    ipers;
  Hashtbl.fold (fun sn persons acc -> (sn, List.rev persons) :: acc) groups []

(* [any_order] (p_order=on): the words of the first name may come in any
   order ("pierre jean" also finds Jean-Pierre).  Default: the query order
   is kept ("pierre jean" finds Pierre Jean and Pierre-Jean only), as in
   the first-name search. *)
let search_fullname ?(any_order = false) cache conf base variants_fn variants_sn
    =
  let variants_sn = List.sort_uniq compare variants_sn in
  let variants_fn =
    List.map (String.map (fun c -> if c = '-' then ' ' else c)) variants_fn
    |> List.sort_uniq compare
  in
  Log.debug (fun k -> k "    fn variants: %s" (String.concat ", " variants_fn));
  Log.debug (fun k -> k "    sn variants: %s" (String.concat ", " variants_sn));
  (* Gather surname-matching persons via search_surname (exact then phonetic
     fallback) instead of AdvSearchOk with exact_surname=on.  This allows
     phonetic matching when the query spelling differs from the stored
     surname (e.g. "dapzol" finds "Dazpol").

     Note: AdvSearchOk.advanced_search reads many keys from conf.env (place,
     dates, occupation, sex, etc.) — search_surname only consumes the query
     string.  This is the correct behaviour for the m=S route, which is the
     simple search dispatcher; the advanced-search filters belong to m=AS_OK
     which routes to AdvSearchOk.print directly and never reaches this code
     path.  If the simple-search URL ever needs to honour additional filters
     in the future, the right fix is to wrap search_surname results in a
     post-filter rather than reintroducing AdvSearchOk here. *)
  (* Surname candidates, gathered in two groups:
     - [sn_exact_iper]: exact surname (apostrophe variants) plus compound
       surnames containing [sn] as a whole word ("vivier" ->
       "de Lagoutte du Vivier");
     - [sn_phon_iper]: phonetic (crush) matches.
     The phonetic group is ALWAYS collected, not only when the exact group
     is empty: otherwise a single "Lhermite" in the base hides every
     "Lhermitte" from a query "thierry lhermite", even though both crush to
     the same code.  Phonetic-only candidates are demoted to the partial
     pile below whenever exact-surname candidates exist. *)
  (* All apostrophe variants are handled in one call, which reads each
     index bucket once (see [search_surname_candidates]). *)
  let sn_exact_iper, sn_phon_iper =
    let exact_b, phon_b, word_b =
      search_surname_candidates conf base variants_sn
    in
    (List.rev_append exact_b word_b, phon_b)
  in
  let sn_exact_set =
    List.fold_left (fun s ip -> Iper.Set.add ip s) Iper.Set.empty sn_exact_iper
  in
  let all_iper =
    List.sort_uniq compare (List.rev_append sn_exact_iper sn_phon_iper)
  in
  Log.debug (fun k ->
      k "    search_surname (×%d variants): %d unique iper"
        (List.length variants_sn) (List.length all_iper));
  let persons =
    List.filter_map (fun ip -> Util.pget_opt conf base ip) all_iper
  in
  match persons with
  | [] -> no_results
  | pl ->
      (* opts.order = true means "query words in the same order" in
         match_fn_lists. *)
      let opts =
        {
          order = not any_order;
          exact1 = true;
          incl_aliases = false;
          absolute = false;
        }
      in
      let opts_partial = { opts with exact1 = false } in
      let exact, partial =
        partition_for_multiple_fn_variants cache conf base variants_fn pl opts
      in
      (* The exact/partial split above is based on the first name only.
         When some candidates carry the exact surname, those found only
         phonetically on the surname must not compete with them in the
         exact pile (they would e.g. defeat the single-result redirect or
         be picked as a perfect match): move them to partial.  When no
         exact surname exists at all, keep the former behaviour and leave
         phonetic candidates where the first-name test put them. *)
      let exact, partial =
        if Iper.Set.is_empty sn_exact_set then (exact, partial)
        else
          let ex, demoted =
            List.partition
              (fun p -> Iper.Set.mem (Driver.get_iper p) sn_exact_set)
              exact
          in
          (ex, List.rev_append demoted partial)
      in
      (* No ordering here: dispatch_search_methods sorts every pile by iper
         (sort_uniq) and Some.specify orders the display (birth date, or
         first-name relevance for the spouse list).  A relevance sort done
         at this point was discarded. *)
      let fn_lower = Name.lower (norm_apo (List.hd variants_fn)) in
      (* Phonetic crush fallback for fn: catches typos / double-letter
         differences like "fereol" vs "Ferreol" where substring matching
         fails but Name.crush_lower matches. Only applied to persons not
         already captured by the exact or partial passes above. *)
      let partial =
        let fn_crushed_variants =
          List.map Name.crush_lower variants_fn
          |> List.filter (fun s -> s <> "")
          |> List.sort_uniq String.compare
        in
        if fn_crushed_variants = [] then partial
        else
          let already = iper_set_of_lists [ exact; partial ] in
          let phonetic_extra =
            List.filter
              (fun p ->
                let ip = Driver.get_iper p in
                if
                  Iper.Set.mem ip already
                  || not (Util.visible_in_search conf base p)
                then false
                else
                  let fn1 =
                    StringCache.get_cached cache base (Driver.get_first_name p)
                  in
                  let fn1_crushed = Name.crush_lower fn1 in
                  List.exists
                    (fun q_crush ->
                      if String.length q_crush <= 2 then fn1_crushed = q_crush
                      else Mutil.contains fn1_crushed q_crush)
                    fn_crushed_variants)
              pl
          in
          List.rev_append phonetic_extra partial
      in
      (* Reuse all_iper (already gathered above) for the spouse search to
         avoid redundant search_surname calls and duplicate results. *)
      (* Always run, whatever public_name_as_fn says: that setting is about
         displaying public names, not about which persons a search finds. *)
      (* Spouses, with the set of those reached through an exact-surname
         candidate (exact or word group, see search_surname_candidates)
         rather than only through a phonetic one. *)
      let spouses, spouse_of_exact =
        List.fold_left
          (fun (acc, ex) ip ->
            let p = Driver.poi base ip in
            let via_exact = Iper.Set.mem ip sn_exact_set in
            Array.fold_left
              (fun (acc, ex) ifam ->
                let f = Driver.foi base ifam in
                let spouse_ip =
                  if ip = Driver.get_father f then Driver.get_mother f
                  else Driver.get_father f
                in
                ( Driver.poi base spouse_ip :: acc,
                  if via_exact then Iper.Set.add spouse_ip ex else ex ))
              (acc, ex) (Driver.get_family p))
          ([], Iper.Set.empty) all_iper
      in
      let spouse =
        let spouse_substr =
          List.fold_left
            (fun acc fn_v ->
              List.rev_append
                (search_for_multiple_fn cache conf base fn_v spouses
                   opts_partial)
                acc)
            [] variants_fn
          |> List.sort_uniq (fun a b ->
              compare (Driver.get_iper a) (Driver.get_iper b))
        in
        (* Same phonetic crush fallback as for direct persons: catches
           first-name near-misses like "margerite" vs "Marguerite". *)
        let fn_crushed = Name.crush_lower fn_lower in
        let spouse_all =
          if fn_crushed = "" then spouse_substr
          else
            let already = iper_set_of_lists [ exact; partial; spouse_substr ] in
            let phonetic_extra =
              List.filter
                (fun p ->
                  let ip = Driver.get_iper p in
                  if
                    Iper.Set.mem ip already
                    || not (Util.visible_in_search conf base p)
                  then false
                  else
                    let fn1 =
                      StringCache.get_cached cache base
                        (Driver.get_first_name p)
                    in
                    let fn1_crushed = Name.crush_lower fn1 in
                    if String.length fn_crushed <= 2 then
                      fn1_crushed = fn_crushed
                    else Mutil.contains fn1_crushed fn_crushed)
                spouses
            in
            spouse_substr @ phonetic_extra
        in
        spouse_all
      in
      (* When some candidates carry the exact surname, a person reached only
         as the spouse of a phonetic-only candidate is left out: neither
         this person nor the spouse bears the queried surname, and these
         persons filled the other possibilities ("anne flichy" listed every
         Anne married to a Floch, a Falk or a Fulach).  Formerly they were
         moved to the partial pile.  A person married to both kinds stays
         in the spouse pile. *)
      let spouse =
        if Iper.Set.is_empty sn_exact_set then spouse
        else
          List.filter
            (fun p -> Iper.Set.mem (Driver.get_iper p) spouse_of_exact)
            spouse
      in
      {
        exact = persons_to_ipers exact;
        partial = persons_to_ipers partial;
        spouse = persons_to_ipers spouse;
        titled = [];
      }

(* Partial key search.  Both result paths now go through search_for_multiple_fn
   to verify the first name actually matches, avoiding false positives from
   the former shortcut branches that returned results without checking fn. *)
let search_partial_key cache conf base query =
  let pl = search_by_name conf base query in
  let n1 = Name.abbrev (Name.lower (norm_apo query)) in
  let fn, sn =
    match String.index_opt n1 ' ' with
    | Some i ->
        (String.sub n1 0 i, String.sub n1 (i + 1) (String.length n1 - i - 1))
    | _ -> ("", n1)
  in
  let sn_variants = List.map Name.lower (generate_apostrophe_variants sn) in
  let strict_sn p =
    let stored = Name.lower (Driver.sou base (Driver.get_surname p)) in
    List.mem stored sn_variants
  in
  let pl_filtered = List.filter strict_sn pl in
  Log.debug (fun k ->
      k "    search_by_name: %d candidates -> %d after strict-sn filter"
        (List.length pl) (List.length pl_filtered));
  let persons =
    if pl_filtered <> [] then pl_filtered
    else
      (* conf.env holds the values URL-encoded: encode [sn] (a raw string
         marked as encoded was mis-decoded when it contained '+' or '%').
         Only the surname is passed: the rest of the m=S request (pn, p,
         n, t, p_exact...) must not be read as advanced-search filters. *)
      let conf_sn = { conf with env = [ ("surname", Mutil.encode sn) ] } in
      let persons, _ = AdvSearchOk.advanced_search conf_sn base max_int in
      List.filter strict_sn persons
  in
  if persons = [] then no_results
  else
    let opts =
      { order = false; exact1 = true; incl_aliases = false; absolute = false }
    in
    let variants_fn = generate_apostrophe_variants fn in
    let exact, partial =
      partition_for_multiple_fn_variants cache conf base variants_fn persons
        opts
    in
    {
      exact = persons_to_ipers exact;
      partial = persons_to_ipers partial;
      spouse = [];
      titled = [];
    }

(* ========================================================================= *)
(* Section 4: Name Parsing and Component Extraction                         *)
(* ========================================================================= *)

let make_parsed_component ?first_name ?surname ?oc original format =
  let fn_opt = if first_name = Some "" then None else first_name in
  let sn_opt = if surname = Some "" then None else surname in
  {
    first_name = fn_opt;
    surname = sn_opt;
    oc;
    person_name = None;
    case =
      ParsedName { first_name = fn_opt; surname = sn_opt; oc; original; format };
  }

(* Note: the scan starts at word 1.  A query that *begins* with a particle
   ("de gaulle") never reaches this function: parse_person_name takes it
   as a surname (`SurnameGuess). *)
let insert_slash_before_particle base pn =
  let re = Driver.base_particles base in
  let words = String.split_on_char ' ' pn in
  let n = List.length words in
  if n < 2 then pn
  else
    let rec aux i =
      if i >= n then pn
      else
        let suffix = String.concat " " (list_drop i words) in
        let variants = generate_apostrophe_variants suffix in
        let has_particle =
          List.exists (fun v -> Mutil.get_particle re v <> "") variants
        in
        if has_particle then
          let fn_part = String.concat " " (list_take i words) in
          fn_part ^ "/" ^ suffix
        else aux (i + 1)
    in
    aux 1

(* "fn/sn", "/sn", "fn/", and "fn/sn/oc": a second slash introduces the
   occurrence number, like the dot of the key form "fn.oc sn".  The part
   after it must be digits (or empty, "fn/sn/" = "fn/sn"); otherwise the
   second slash is left in the surname, as before.  The occurrence is only
   meaningful with both a first name and a surname (key search and oc
   filter); with "/sn/oc" or "fn//oc" it is dropped. *)
let parse_slash_separated original_pn pn slash_pos =
  let fn_part = String.sub pn 0 slash_pos |> String.trim in
  let rest = String.sub pn (slash_pos + 1) (String.length pn - slash_pos - 1) in
  let is_digits s =
    s <> "" && String.for_all (fun c -> c >= '0' && c <= '9') s
  in
  let sn_part, oc =
    match String.rindex_opt rest '/' with
    | Some j ->
        let sn = String.sub rest 0 j |> String.trim in
        let oc =
          String.sub rest (j + 1) (String.length rest - j - 1) |> String.trim
        in
        if oc = "" then (sn, None)
        else if is_digits oc then (sn, Some oc)
        else (String.trim rest, None)
    | None -> (String.trim rest, None)
  in
  match (fn_part, sn_part, oc) with
  | "", sn, _ -> make_parsed_component ~surname:sn original_pn `SlashSurname
  | fn, "", _ ->
      make_parsed_component ~first_name:fn original_pn `SlashFirstName
  | fn, sn, Some oc ->
      make_parsed_component ~first_name:fn ~surname:sn ~oc original_pn `SlashOc
  | fn, sn, None ->
      make_parsed_component ~first_name:fn ~surname:sn original_pn `Slash

let parse_dot_separated original_pn pn dot_pos =
  (* Trimmed like the parts of the slash form: "jean .2 dupont". *)
  let fn_part = String.sub pn 0 dot_pos |> String.trim in
  let rest = String.sub pn (dot_pos + 1) (String.length pn - dot_pos - 1) in
  match String.index_opt rest ' ' with
  | Some space_pos ->
      let oc = String.sub rest 0 space_pos in
      let sn_part =
        String.sub rest (space_pos + 1) (String.length rest - space_pos - 1)
        |> String.trim
      in
      make_parsed_component ~first_name:fn_part ~surname:sn_part ~oc original_pn
        `DotOc
  | None ->
      (* Unreachable: parse_person_name only classifies the dot as an oc
         marker when a space follows the digit run.  Kept as a defensive
         fallback. *)
      make_parsed_component ~first_name:fn_part ~surname:rest original_pn `Dot

(* A pn is searched as a surname first ([`SurnameGuess]) when it is a single
   word, or when it starts with a particle ("de gaulle", "van eyck"). *)
let starts_with_particle base pn =
  let re = Driver.base_particles base in
  String.contains pn ' '
  && List.exists
       (fun v -> Mutil.get_particle re v <> "")
       (generate_apostrophe_variants pn)

let pn_is_surname_guess base pn =
  (not (String.contains pn '/'))
  && (not (String.contains pn '.'))
  && ((not (String.contains pn ' ')) || starts_with_particle base pn)

(* The pn that searches [sn] as a surname: [sn] itself when parse_person_name
   takes it as a surname anyway (single word, leading particle), otherwise
   "/sn" (e.g. "crassous de medeuil", which would be split before "de"). *)
let surname_as_pn base sn = if pn_is_surname_guess base sn then sn else "/" ^ sn

let parse_person_name base pn =
  let is_digit c = c >= '0' && c <= '9' in
  let original_pn = pn in
  (* The dot is an oc marker only for the full key form "fn.<digits> sn":
     a non-empty run of digits followed by a space and a surname.  Anything
     else ("jean.dupont", "pierre.1", "pierre.1x dupont") treats the dot as
     literal text, so a malformed oc can neither produce a garbage Key query
     nor be silently dropped by the downstream oc filter. *)
  let dot_pos =
    match String.index pn '.' with
    | j ->
        let len = String.length pn in
        let k = ref (j + 1) in
        while !k < len && is_digit pn.[!k] do
          incr k
        done;
        if !k > j + 1 && !k + 1 < len && pn.[!k] = ' ' then Some j else None
    | exception Not_found -> None
  in
  let slash_pos = String.index_opt pn '/' in
  let is_number =
    pn <> ""
    &&
      try
        String.iter (fun c -> if not (is_digit c) then raise Exit) pn;
        true
      with Exit -> false
  in
  match (dot_pos, slash_pos) with
  | None, None when is_number ->
      (* A number stays a PersonName: it may be a Sosa number. *)
      {
        first_name = None;
        surname = None;
        oc = None;
        person_name = Some pn;
        case = PersonName pn;
      }
  | None, None when starts_with_particle base pn || not (String.contains pn ' ')
    ->
      (* A single word, or a pn starting with a particle ("de gaulle",
         "van eyck"), is taken as a surname: it gets the surname display
         (branches, or choice between surnames).  If no surname matches,
         [print] falls back to the full search of the whole pn. *)
      make_parsed_component ~surname:pn original_pn `SurnameGuess
  | _ -> (
      let pn =
        match (dot_pos, slash_pos) with
        | None, None -> insert_slash_before_particle base pn
        | _ -> pn
      in
      let slash_pos = String.index_opt pn '/' in
      let space_pos = String.index_opt pn ' ' in
      match (slash_pos, dot_pos, space_pos) with
      | None, None, None ->
          {
            first_name = None;
            surname = None;
            oc = None;
            person_name = Some pn;
            case = PersonName pn;
          }
      | None, None, Some k ->
          let fn = String.sub pn 0 k in
          let sn =
            String.sub pn (k + 1) (String.length pn - k - 1) |> String.trim
          in
          {
            first_name = Some fn;
            surname = Some sn;
            oc = None;
            person_name = None;
            case =
              ParsedName
                {
                  first_name = Some fn;
                  surname = Some sn;
                  oc = None;
                  original = original_pn;
                  format = `Space;
                };
          }
      | Some i, None, _ -> parse_slash_separated original_pn pn i
      | None, Some j, _ -> parse_dot_separated original_pn pn j
      | _ ->
          {
            first_name = None;
            surname = None;
            oc = None;
            person_name = Some pn;
            case = InvalidFormat pn;
          })

let extract_name_components conf base =
  (* Trim before testing for emptiness, so that a whitespace-only field
     counts as absent (previously "  " became Some ""). *)
  let get_param key =
    match Option.map String.trim (p_getenv conf.env key) with
    | Some "" | None -> None
    | s -> s
  in
  let fn = get_param "p" in
  let sn = get_param "n" in
  let pn = get_param "pn" in
  match (fn, sn, pn) with
  | None, None, None ->
      {
        first_name = None;
        surname = None;
        oc = None;
        person_name = None;
        case = NoInput;
      }
  (* pn takes precedence over p and n, and is always parsed (dot key,
     slash, particle, first space), whether or not p/n are also present:
     otherwise the same pn would lose the full-name method and the
     perfect-match tests just because the form also sent a p or n field. *)
  | _, _, Some pn -> parse_person_name base pn
  | None, Some sn, None ->
      {
        first_name = None;
        surname = Some sn;
        oc = None;
        person_name = None;
        case = SurnameOnly sn;
      }
  | Some fn, None, None ->
      {
        first_name = Some fn;
        surname = None;
        oc = None;
        person_name = None;
        case = FirstNameOnly fn;
      }
  | Some fn, Some sn, None ->
      {
        first_name = Some fn;
        surname = Some sn;
        oc = None;
        person_name = None;
        case = FirstNameSurname (fn, sn);
      }

(* ========================================================================= *)
(* Section 5: Search Orchestration                                          *)
(* ========================================================================= *)

(* Priority order when an iper appears in multiple result piles:
   exact > spouse > titled > partial.

   Exact wins for direct query matches.  Spouse wins over partial because
   a person found as a spouse-by-surname match (via FullName) carries the
   information "this person is here because of their spouse", which is
   the right context to display them in.  If [remove_duplicates] kept
   them in partial instead, they would lose that context — appearing in
   the main list as if matched directly. *)
let remove_duplicates (results : search_results) =
  (* spouse takes priority over partial: a person found as a spouse match
     (via FullName) and also as a partial match (via ApproxKey/PartialKey)
     must appear in the "with spouse name" section, not the main list.
     Strategy: mark spouse ipers first, then filter them out of partial. *)
  let seen_exact = Hashtbl.create (List.length results.exact) in
  List.iter (fun ip -> Hashtbl.add seen_exact ip ()) results.exact;
  let spouse_filtered =
    List.filter (fun ip -> not (Hashtbl.mem seen_exact ip)) results.spouse
  in
  let seen_exact_spouse = Hashtbl.copy seen_exact in
  List.iter (fun ip -> Hashtbl.replace seen_exact_spouse ip ()) spouse_filtered;
  let seen = seen_exact_spouse in
  let titled_filtered =
    List.filter (fun ip -> not (Hashtbl.mem seen ip)) results.titled
  in
  List.iter (fun ip -> Hashtbl.replace seen ip ()) titled_filtered;
  let partial_filtered =
    List.filter (fun ip -> not (Hashtbl.mem seen ip)) results.partial
  in
  {
    exact = results.exact;
    partial = partial_filtered;
    spouse = spouse_filtered;
    titled = titled_filtered;
  }

let execute_search_method cache alias_cache conf base components query method_
    fn_options =
  match method_ with
  | Sosa ->
      let results = search_sosa_opt conf base query in
      Log.debug (fun k -> k "  Method Sosa: %d results" (List.length results));
      { no_results with exact = results }
  | Key ->
      (* Rebuild the full key: person_of_string_key resolves "fn.oc sn"
         in O(log n); without the oc it would resolve to occ 0 and the
         result would then be discarded by the downstream oc filter. *)
      let key_query =
        match components with
        | { first_name = Some fn; surname = Some sn; oc = Some oc; _ }
          when oc <> "" ->
            fn ^ "." ^ oc ^ " " ^ sn
        | _ -> query
      in
      let results =
        generate_apostrophe_variants key_query
        |> List.concat_map (fun v -> search_key_opt conf base v)
        |> List.sort_uniq compare
      in
      Log.debug (fun k -> k "  Method Key: %d results" (List.length results));
      { no_results with exact = results }
  | Surname ->
      (* exact: the surname itself; partial: the other possible surnames
         (phonetic variants, compound surnames containing the word).  The
         display shows the partial ones only when no exact surname exists,
         or with other_names=on (see handle_search_results). *)
      let exact, phon, word =
        search_surname_candidates conf base (generate_apostrophe_variants query)
      in
      let exact_set =
        List.fold_left (fun s ip -> Iper.Set.add ip s) Iper.Set.empty exact
      in
      let partial =
        List.sort_uniq compare (List.rev_append phon word)
        |> List.filter (fun ip -> not (Iper.Set.mem ip exact_set))
      in
      Log.debug (fun k ->
          k "  Method Surname: %d exact, %d other possibilities"
            (List.length exact) (List.length partial));
      { no_results with exact; partial }
  | FullName ->
      let fn = Option.value components.first_name ~default:"" in
      let sn = Option.value components.surname ~default:query in
      if fn = "" then (
        Log.debug (fun k -> k "  Method FullName: skipped (empty fn)");
        no_results)
      else
        (* A name typed with spaces only is split at the first space (see
           parse_person_name), which is a guess: "pierre jean vivier" gives
           fn = "pierre", sn = "jean vivier".  With all_splits=on and 3 or
           4 words, every split is tried and the results are merged, so
           that fn = "pierre jean", sn = "vivier" is searched too.  Opt-in:
           each extra split costs one full-name search; "pierre jean/vivier"
           gives the right split directly. *)
        let all_splits = p_getenv conf.env "all_splits" = Some "on" in
        let splits =
          match components.case with
          | ParsedName { format = `Space; original; _ } when all_splits ->
              let words = cut_words (String.trim original) in
              let n = List.length words in
              if n >= 3 && n <= 4 then
                List.init (n - 1) (fun k ->
                    let rec split i acc = function
                      | w :: rest when i > 0 -> split (i - 1) (w :: acc) rest
                      | rest -> (List.rev acc, rest)
                    in
                    let f, s = split (k + 1) [] words in
                    (String.concat " " f, String.concat " " s))
              else [ (fn, sn) ]
          | _ -> [ (fn, sn) ]
        in
        let run (fn, sn) =
          let variants_sn = generate_apostrophe_variants sn in
          let variants_fn = generate_apostrophe_variants fn in
          Log.debug (fun k ->
              k "  Method FullName fn=%S sn=%S any_order=%b" fn sn
                fn_options.order);
          search_fullname ~any_order:fn_options.order cache conf base
            variants_fn variants_sn
        in
        let results =
          List.fold_left
            (fun acc r ->
              {
                exact = acc.exact @ r.exact;
                partial = acc.partial @ r.partial;
                spouse = acc.spouse @ r.spouse;
                titled = [];
              })
            no_results (List.map run splits)
        in
        Log.debug (fun k ->
            k "    -> %d exact, %d partial, %d spouse"
              (List.length results.exact)
              (List.length results.partial)
              (List.length results.spouse));
        results
  | ApproxKey ->
      let persons =
        search_key_aux (select_approx_key alias_cache) conf base query
      in
      (* exact: the person's own fn+sn, or one of their aliases, equals the
         key; partial: matched only through misc names (titles, married
         names...).  Previously the split relied on the alias cache alone,
         so an exact own-name match (recorded with add_direct) landed in
         partial while an alias match landed in exact. *)
      let q_variants = List.map norm_apo (generate_apostrophe_variants query) in
      let exact_matches, partial_matches =
        List.partition
          (fun p ->
            let iper = Driver.get_iper p in
            Option.is_some (Some.AliasCache.get_alias alias_cache iper)
            || List.exists (person_is_approx_key base p) q_variants)
          persons
      in
      let exact_ipers = List.map Driver.get_iper exact_matches in
      let partial_ipers = List.map Driver.get_iper partial_matches in
      Log.debug (fun k ->
          k "  Method ApproxKey: %d exact, %d partial" (List.length exact_ipers)
            (List.length partial_ipers));
      { no_results with exact = exact_ipers; partial = partial_ipers }
  | TitlePlace ->
      let results = search_by_title_place conf base query in
      Log.debug (fun k ->
          k "  Method TitlePlace: %d titled, %d partial"
            (List.length results.titled)
            (List.length results.partial));
      results
  | PartialKey ->
      let results = search_partial_key cache conf base query in
      Log.debug (fun k ->
          k "  Method PartialKey: %d+%d+%d results"
            (List.length results.exact)
            (List.length results.partial)
            (List.length results.spouse));
      results

let dispatch_search_methods cache alias_cache conf base components query
    search_order fn_options =
  let combined_results =
    List.fold_left
      (fun acc method_ ->
        let (results : search_results) =
          execute_search_method cache alias_cache conf base components query
            method_ fn_options
        in
        ({
           exact = List.rev_append acc.exact results.exact;
           partial = List.rev_append acc.partial results.partial;
           spouse = List.rev_append acc.spouse results.spouse;
           titled = List.rev_append acc.titled results.titled;
         }
          : search_results))
      no_results search_order
  in
  let combined_count =
    ( List.length combined_results.exact,
      List.length combined_results.partial,
      List.length combined_results.spouse )
  in
  let results =
    {
      exact = List.sort_uniq compare combined_results.exact;
      partial = List.sort_uniq compare combined_results.partial;
      spouse = List.sort_uniq compare combined_results.spouse;
      titled = List.sort_uniq compare combined_results.titled;
    }
  in
  let final = remove_duplicates results in
  Log.debug (fun k ->
      let ce, cp, cs = combined_count in
      k "Combined: %d+%d+%d -> deduped %d+%d+%d" ce cp cs
        (List.length final.exact)
        (List.length final.partial)
        (List.length final.spouse));
  final

(* ========================================================================= *)
(* Section 6: Result Handling and Display                                   *)
(* ========================================================================= *)

(* Persons whose public name, or one of whose aliases, equals [query]
   (case, accents and apostrophes ignored).  Looked up in the misc-names
   index, which holds public names and aliases. *)
let persons_known_as conf base query =
  let q = Name.lower (norm_apo query) in
  let norm istr = Name.lower (norm_apo (Driver.sou base istr)) in
  Gutil.person_not_a_key_find_all base query
  |> List.filter (fun ip ->
      let p = Driver.poi base ip in
      (norm (Driver.get_public_name p) = q
      || List.exists (fun a -> norm a = q) (Driver.get_aliases p))
      && Util.visible_in_search conf base p)
  |> List.sort_uniq compare

let rec handle_search_results alias_cache conn conf base query fn_options
    components specify results =
  (* Pass the queried first name to [specify] for the spouse ranking.
     Without it, specify re-parses pn up to the first space, which is
     wrong for "fn/sn", "fn.oc sn" and multi-word first names. *)
  let specify conf =
    let add key = function
      | Some v when v <> "" -> fun env -> (key, Mutil.encode v) :: env
      | _ -> Fun.id
    in
    let env =
      conf.env
      |> add "search_sn" components.surname
      |> add "search_fn" components.first_name
    in
    specify { conf with env }
  in
  let redirect_to_person ?(extra = "") ip =
    record_visited conf ip;
    let p = Driver.poi base ip in
    Connection.http_redirect_temporarily conn
      ((Adef.(Util.commd conf ^^^ Util.acces conf base p) :> string) ^ extra)
  in
  (* other_names=on: the user asks for every candidate, so no redirect to a
     single person (single exact result or perfect match) is made as long
     as there is more than one candidate. *)
  let show_all = p_getenv conf.env "other_names" = Some "on" in
  let { exact; partial; spouse; titled } = results in
  (* Pre-compute the oc filter once rather than re-deriving it per list. *)
  let oc_filter =
    match components.oc with
    | None | Some "" -> None
    | Some oc -> int_of_string_opt oc
  in
  let filter_by_oc_and_auth ipers =
    List.filter
      (fun ip ->
        let p = Driver.poi base ip in
        GWPARAM.p_auth_sp conf base p
        && match oc_filter with None -> true | Some n -> Driver.get_occ p = n)
      ipers
  in
  let exact = filter_by_oc_and_auth exact in
  let partial = filter_by_oc_and_auth partial in
  let spouse = filter_by_oc_and_auth spouse in
  let titled = filter_by_oc_and_auth titled in
  (* Match quality of a candidate against a first name + surname query,
     used to decide whether a direct redirect may hide other candidates:
       6  public name or an alias equal to the whole query  (type P):
          the king Philippe, public name "Philippe le Bel", is a better
          match for "philippe le bel" than a Philippe Le Bel
       5  first name exact and own surname exact            (type A)
       4  first name exact and a spouse's surname exact     (type B)
       3  first name exact and own surname beginning with the queried
          surname, as whole words, possibly after a particle (type E):
          "franck de belloy" -> Franck de Belloy de Saint-Lienard,
          "franck belloy" -> the same
       2  first name exact and a spouse's surname beginning with the
          queried surname, as for type E (type F): "yolande de belloy"
          -> Yolande Halliez, wife of Franck de Belloy de Saint-Lienard
       1  first name exact, surname only partially matching
          (word inside a compound surname, phonetic variant...)
       0  neither first name nor public name exact
     A redirect to [target] is refused when another candidate, in any pile,
     has a quality at least equal to [target]'s (and at least 1).
     So "annie vivier" goes to Annie Crassous de Medeuil, wife of Alain
     Vivier (4), even though Annie de Lagoutte du Vivier (1, compound
     surname, "vivier" not at its beginning) is in the exact pile; with
     two candidates of quality 4 the list is shown.  "franck de belloy"
     goes to Franck de Belloy de Saint-Lienard (3) when no Franck de
     Belloy (5) exists, while a Franck Debelloy (1, phonetic) does not
     block the redirect; "yolande de belloy" goes to his wife Yolande
     Halliez (2) in the same way.  Only applies when the query has a first name and a
     surname. *)
  (* First-name equality for the redirect decisions below.  With
     p_order=on the words may come in any order, as in the search itself:
     "pierre jean" then equals "Jean-Pierre" ([Name.lower] already turns
     the hyphen into a space). *)
  let same_fn a b =
    a = b
    || fn_options.order
       && List.sort compare (cut_words a) = List.sort compare (cut_words b)
  in
  let query_names =
    match components.case with
    | ParsedName { first_name = Some fn; surname = Some sn; _ }
    | FirstNameSurname (fn, sn) ->
        Some (Name.lower (norm_apo fn), Name.lower (norm_apo sn))
    | _ -> None
  in
  let norm istr = Name.lower (norm_apo (Driver.sou base istr)) in
  (* Type P: the person is publicly known under exactly the queried name.
     Cheap checks only (no person_misc_names): this runs over every
     candidate while looking for a rival. *)
  let known_as_query p =
    match query_names with
    | None -> false
    | Some (qfn, qsn) ->
        let whole_query = qfn ^ " " ^ qsn in
        norm (Driver.get_public_name p) = whole_query
        || List.exists (fun a -> norm a = whole_query) (Driver.get_aliases p)
  in
  (* Type E: the person's own surname begins with the queried surname, as
     whole words, either as stored or after its leading particle, and is
     longer than it (equality is type A).  [norm_apo] and [Name.lower] on
     both sides, so "Saint-Lienard" and "saint lienard" tokenise alike;
     the particle is detected on the stored spelling, before lowering. *)
  let particles = Driver.base_particles base in
  let sn_starts_with_query p =
    match query_names with
    | None -> false
    | Some (_, qsn) -> (
        match cut_words qsn with
        | [] -> false
        | q ->
            let raw = norm_apo (Driver.sou base (Driver.get_surname p)) in
            let words = cut_words (Name.lower raw) in
            (List.length words > List.length q && list_is_prefix q words)
            ||
            let part = Mutil.get_particle particles raw in
            let lp = String.length part in
            lp > 0
            && lp < String.length raw
            && list_is_prefix q
                 (cut_words
                    (Name.lower (String.sub raw lp (String.length raw - lp)))))
  in
  (* The spouses of [p], one per family. *)
  let spouses_of p =
    let ip = Driver.get_iper p in
    Array.to_list (Driver.get_family p)
    |> List.map (fun ifam ->
        let f = Driver.foi base ifam in
        Driver.poi base
          (if ip = Driver.get_father f then Driver.get_mother f
           else Driver.get_father f))
  in
  (* Type F: one of [p]'s spouses has a surname of type E. *)
  let spouse_sn_starts_with_query p =
    List.exists sn_starts_with_query (spouses_of p)
  in
  let quality ip =
    match query_names with
    | None -> 0
    | Some (qfn, qsn) ->
        let p = Driver.poi base ip in
        if known_as_query p then 6
        else if
          not
            (same_fn (norm (Driver.get_first_name p)) qfn
            || same_fn (norm (Driver.get_public_name p)) qfn)
        then 0
        else if norm (Driver.get_surname p) = qsn then 5
        else if
          Array.exists
            (fun ifam ->
              let f = Driver.foi base ifam in
              let sp =
                if ip = Driver.get_father f then Driver.get_mother f
                else Driver.get_father f
              in
              norm (Driver.get_surname (Driver.poi base sp)) = qsn)
            (Driver.get_family p)
        then 4
        else if sn_starts_with_query p then 3
        else if spouse_sn_starts_with_query p then 2
        else 1
  in
  let redirect_ok target =
    match query_names with
    | None -> true
    | Some _ ->
        let q = max 1 (quality target) in
        let rival =
          List.find_opt
            (fun ip -> ip <> target && quality ip >= q)
            (exact @ partial @ spouse @ titled)
        in
        (match rival with
        | Some _ ->
            Log.debug (fun k ->
                k "  redirect suppressed: rival candidate of quality >= %d" q)
        | None -> ());
        rival = None
  in
  (* When a redirect to one person leaves other candidates aside, the
     person page is told so: "&other_names=on&pn=<query>" is appended to its
     URL, so that the person page notifies a link repeating the search with
     other_names=on (Some.other_names_notif), which lists everybody.
     [pn] is the original pn, or "fn/sn" for separate p and n fields (the
     slash keeps the same first name / surname split). *)
  let n_candidates =
    List.length exact + List.length partial + List.length spouse
    + List.length titled
  in
  let repeat_pn =
    match components.case with
    | SurnameOnly sn | ParsedName { first_name = None; surname = Some sn; _ } ->
        Some (surname_as_pn base sn)
    | ParsedName { original; _ } -> Some original
    | PersonName pn -> Some pn
    | FirstNameSurname (fn, sn) -> Some (fn ^ "/" ^ sn)
    | _ -> None
  in
  let redirect_to_candidate ip =
    match repeat_pn with
    | Some pn when n_candidates > 1 ->
        redirect_to_person
          ~extra:("&other_names=on&pn=" ^ (Mutil.encode pn :> string))
          ip
    | _ -> redirect_to_person ip
  in
  match (exact, titled, partial, spouse) with
  | [], [], [], [] -> SrcfileDisplay.print_welcome conf base
  | [ single_person ], [], [], [] | [], [ single_person ], [], [] ->
      redirect_to_person single_person
  | [ single_person ], _, _, _ when (not show_all) && redirect_ok single_person
    ->
      redirect_to_candidate single_person
  | _multiple_persons -> (
      let exact_persons = List.map (Driver.poi base) exact in
      let partial_persons = List.map (Driver.poi base) partial in
      let spouse_persons = List.map (Driver.poi base) spouse in
      let titled_persons = List.map (Driver.poi base) titled in
      let specify conf =
        let q = norm_title_name query and c = Name.crush_lower query in
        let same n = norm_title_name n = q || Name.crush_lower n = c in
        specify conf base alias_cache query exact_persons partial_persons
          spouse_persons titled_persons (fun p ->
            title_place_mention conf base (match_title_place conf base same p) p)
      in
      let all_ipers = exact @ partial @ spouse in
      match components.case with
      | SurnameOnly sn | ParsedName { first_name = None; surname = Some sn; _ }
        ->
          (* An exact surname exists: display it alone (branches, or choice
             between its spellings).  If other possible surnames exist, a
             notification links to m=S&pn=<surname>&other_names=on, which
             lists them all (Some.other_names_notif).  A surname that pn
             would not parse as a surname alone keeps a leading "/" (see
             surname_as_pn). *)
          let others_hidden =
            (not show_all) && exact <> [] && (partial <> [] || spouse <> [])
          in
          if others_hidden then
            let conf = Some.other_names_notif conf (surname_as_pn base sn) in
            display_surname_results conf base alias_cache query sn exact
          else display_surname_results conf base alias_cache query sn all_ipers
      | ParsedName { first_name = Some qfn; surname = Some qsn; _ }
      | FirstNameSurname (qfn, qsn)
        when not show_all -> (
          (* Separate p= and n= fields get the same perfect-match tests as a
             pn= parsed into first name + surname: [query] is [fn_sn fn sn]
             in both cases. *)
          (* "Perfect match" redirect: go directly to a person if there is
             exactly one candidate that satisfies either:
               type A — fn and sn both match the query exactly, or
               type B — fn matches and a spouse's sn matches exactly.
             If zero or more than one perfect match exists, fall through to
             specify so the user can choose.
             Normalise apostrophes to plain ' before comparing, so that
             "d'Oiron" and "d’Oiron" (curly apostrophe) both match. *)
          let normalize s = Name.lower (norm_apo s) in
          let qfn_l = normalize qfn in
          let qsn_l = normalize qsn in
          let fn_exact p =
            same_fn
              (normalize (Driver.sou base (Driver.get_first_name p)))
              qfn_l
          in
          let sn_exact p =
            normalize (Driver.sou base (Driver.get_surname p)) = qsn_l
          in
          let spouse_sn_exact p =
            (* True if p has at least one spouse whose surname matches qsn. *)
            Array.exists
              (fun ifam ->
                let f = Driver.foi base ifam in
                let ip = Driver.get_iper p in
                let spouse_ip =
                  if ip = Driver.get_father f then Driver.get_mother f
                  else Driver.get_father f
                in
                let sp = Driver.poi base spouse_ip in
                normalize (Driver.sou base (Driver.get_surname sp)) = qsn_l)
              (Driver.get_family p)
          in
          (* Type-A perfect match: person's own fn and sn both match exactly. *)
          let perfect_a =
            List.filter
              (fun p -> fn_exact p && sn_exact p)
              (exact_persons @ partial_persons)
          in
          (* Type-B perfect match: fn matches and a spouse's sn matches exactly.
             Exclude persons already in type-A to avoid counting someone twice
             when their own sn = qsn AND they also have a spouse with sn = qsn. *)
          let perfect_a_ipers = iper_set_of_lists [ perfect_a ] in
          let perfect_b =
            List.filter
              (fun p ->
                (not (Iper.Set.mem (Driver.get_iper p) perfect_a_ipers))
                && fn_exact p && spouse_sn_exact p)
              spouse_persons
          in
          (* Type P (public name or alias equal to the whole query) takes
             precedence over A, and A over B: each is only considered when
             the previous one found nobody (consistent with [quality]).
             Deduplicate by iper in case the same person appears in both
             exact_persons and partial_persons (partition_for_multiple_fn
             should prevent this, but guard defensively). *)
          let perfect =
            List.sort_uniq
              (fun a b -> compare (Driver.get_iper a) (Driver.get_iper b))
              (let perfect_p =
                 List.filter known_as_query
                   (exact_persons @ partial_persons @ spouse_persons)
               in
               if perfect_p <> [] then perfect_p
               else if perfect_a <> [] then perfect_a
               else perfect_b)
          in

          (* Boundary-independent key match: the fn/sn split guessed by the
             parser can land in the wrong place for compound surnames with an
             internal particle (e.g. "annie crassous de medeuil" is parsed as
             fn="annie crassous" / sn="de medeuil", but the person is
             fn="Annie" / sn="Crassous de Médeuil").  When no type-A/B perfect
             match was found, fall back to comparing the person's own fn+sn
             (spaces stripped) against the whole query via person_is_approx_key.
             Unlike the Type-C misc-name test below, this does NOT match on
             married names, so it distinguishes "Annie Crassous de Médeuil"
             (born) from "Annie Cleveland" (married into the family). *)
          let perfect =
            match perfect with
            | [] ->
                List.sort_uniq
                  (fun a b -> compare (Driver.get_iper a) (Driver.get_iper b))
                  (List.filter
                     (fun p -> person_is_approx_key base p query)
                     (exact_persons @ partial_persons @ spouse_persons))
            | l -> l
          in

          (* Type-C fallback: no A/B perfect match; accept a person whose
             misc names (aliases, names with titles, ...) match the query.
             Uses person_is_misc_name so the normalisation is shared with
             ApproxKey.  Only the singleton case triggers a redirect, so
             stop scanning as soon as a second distinct match is found;
             this bounds the person_misc_names cost on large result sets.
             The three input lists have disjoint ipers (remove_duplicates),
             and their order is irrelevant here — only the count matters. *)
          let perfect =
            match perfect with
            | [] ->
                let candidates =
                  List.rev_append titled_persons
                    (List.rev_append exact_persons
                       (List.rev_append partial_persons spouse_persons))
                in
                let rec first_two acc = function
                  | [] -> acc
                  | p :: rest ->
                      if
                        person_is_misc_name conf base p query
                        || is_title_place_name conf base query p
                      then
                        match acc with
                        | [] -> first_two [ p ] rest
                        | [ q ] when Driver.get_iper q <> Driver.get_iper p ->
                            [ q; p ]
                        | _ -> first_two acc rest
                      else first_two acc rest
                in
                first_two [] candidates
            | l -> l
          in

          (* Type-D fallback: first name exact and surname phonetically
             equal (crush equality, not containment).  Covers a query whose
             surname spelling differs from the stored one while other
             persons carry the queried spelling: "thierry lhermite" finds
             "Thierry Lhermitte" (demoted to partial by search_fullname
             because some "Lhermite" exist) and should still redirect when
             he is the only such candidate.  Tried last, after the exact
             A/B/key/misc-name tests. *)
          let perfect =
            match perfect with
            | [] ->
                let qsn_c = Name.crush_lower qsn in
                if qsn_c = "" then []
                else
                  List.sort_uniq
                    (fun a b -> compare (Driver.get_iper a) (Driver.get_iper b))
                    (List.filter
                       (fun p ->
                         fn_exact p
                         && Name.crush_lower
                              (Driver.sou base (Driver.get_surname p))
                            = qsn_c)
                       (exact_persons @ partial_persons))
            | l -> l
          in

          (* Type-E fallback: first name exact and own surname beginning
             with the queried surname (see [sn_starts_with_query]):
             "franck de belloy" opens Franck de Belloy de Saint-Lienard
             when he is the only such candidate.  The redirect carries
             other_names=on, so the person page links to the full list. *)
          let perfect =
            match perfect with
            | [] ->
                List.sort_uniq
                  (fun a b -> compare (Driver.get_iper a) (Driver.get_iper b))
                  (List.filter
                     (fun p -> fn_exact p && sn_starts_with_query p)
                     (exact_persons @ partial_persons))
            | l -> l
          in

          (* Type-F fallback: the same for a spouse's surname, as type B
             is to type A: "yolande de belloy" opens Yolande Halliez, wife
             of Franck de Belloy de Saint-Lienard, when she is the only
             such candidate. *)
          let perfect =
            match perfect with
            | [] ->
                List.sort_uniq
                  (fun a b -> compare (Driver.get_iper a) (Driver.get_iper b))
                  (List.filter
                     (fun p -> fn_exact p && spouse_sn_starts_with_query p)
                     (spouse_persons @ exact_persons @ partial_persons))
            | l -> l
          in

          match perfect with
          | [ single ] when redirect_ok (Driver.get_iper single) ->
              redirect_to_candidate (Driver.get_iper single)
          | _ -> specify conf)
      | _ -> specify conf)

and display_firstname_results conf base alias_cache query fn_options results =
  let include_aliases = fn_options.incl_aliases in
  let is_partial = not fn_options.exact1 in
  let make_section ipers =
    if ipers = [] then [] else [ ("", List.map (Driver.poi base) ipers) ]
  in
  let sections_exact = make_section results.direct.persons in
  let sections_aliases =
    if include_aliases then make_section results.aliases.persons else []
  in
  let sections_included = make_section results.included.persons in
  let sections_partial = make_section results.phonetic.persons in
  let sections_permuted = make_section results.permuted.persons in
  let sections_groups =
    [
      (0, sections_exact, false, results.direct.variants);
      (1, sections_aliases, false, results.aliases.variants);
      (4, sections_permuted, false, results.permuted.variants);
      (2, sections_included, false, results.included.variants);
      (3, sections_partial, true, results.phonetic.variants);
    ]
    |> List.filter (fun (i, secs, _, _) ->
        match i with
        | 0 -> secs <> []
        | 1 -> include_aliases
        | 4 -> secs <> []
        | 2 | 3 -> is_partial && secs <> []
        | _ -> false)
  in
  Some.first_name_print_list_multi conf base alias_cache query sections_groups

and display_surname_results conf base alias_cache _query surname all_ipers =
  let surname_groups = group_by_surname base all_ipers in
  match surname_groups with
  | [ (single_surname, _) ] ->
      Some.search_surname_print conf base alias_cache Some.surname_not_found
        single_surname
  | multiple_surnames -> (
      match p_getenv conf.env "m" with
      | Some "SN" ->
          Some.print_surname_details conf base alias_cache surname
            multiple_surnames
      | _ ->
          Some.print_several_possible_surnames surname conf base alias_cache
            ([], multiple_surnames))

(* Top-level search entry point.  Fresh StringCache and Some.AliasCache
   instances are created here and threaded through the call chain so each
   request starts with a clean cache scoped to the current base, with no
   global mutable state.  All search methods handle apostrophe variants
   internally (search_by_key included); no per-variant iteration is needed
   at this level. *)
let search ?fallback conn conf base components query search_order fn_options
    specify =
  let cache = StringCache.create () in
  let alias_cache = Some.AliasCache.create () in
  Log.debug (fun k ->
      k " Search query=%s,first_name=%a, surname=%a, oc=%a" query
        Fmt.(option ~none:(any "<none>") string)
        components.first_name
        Fmt.(option ~none:(any "<none>") string)
        components.surname
        Fmt.(option ~none:(any "<none>") string)
        components.oc);
  let results =
    dispatch_search_methods cache alias_cache conf base components query
      search_order fn_options
  in
  match fallback with
  | Some fallback when results = no_results -> fallback ()
  | _ ->
      handle_search_results alias_cache conn conf base query fn_options
        components specify results

(* ========================================================================= *)
(* Section 7: Main Entry Point                                              *)
(* ========================================================================= *)

module Debug = struct
  let case_str case =
    match case with
    | FirstNameSurname _ -> "FirstNameSurname"
    | PersonName _ -> "PersonName"
    | FirstNameOnly _ -> "FirstNameOnly"
    | SurnameOnly _ -> "SurnameOnly"
    | ParsedName _ -> "ParsedName"
    | NoInput -> "NoInput"
    | InvalidFormat _ -> "InvalidFormat"
end

let print conn conf base specify =
  let components = extract_name_components conf base in
  let fn_options =
    {
      order = p_getenv conf.env "p_order" = Some "on";
      exact1 = p_getenv conf.env "p_exact" <> Some "off";
      incl_aliases = p_getenv conf.env "fna" <> None;
      absolute = p_getenv conf.env "t" = Some "A";
    }
  in
  Log.debug (fun k ->
      k " Search case=%s,first_name=%a, surname=%a, oc=%a"
        (Debug.case_str components.case)
        Fmt.(option ~none:(any "<none>") string)
        components.first_name
        Fmt.(option ~none:(any "<none>") string)
        components.surname
        Fmt.(option ~none:(any "<none>") string)
        components.oc);
  let full_order =
    [ Sosa; Key; FullName; ApproxKey; TitlePlace; PartialKey; Surname ]
  in
  let full_search = search in
  let search query order =
    full_search conn conf base components query order fn_options specify
  in
  match components.case with
  | FirstNameOnly fn ->
      let alias_cache = Some.AliasCache.create () in
      let results = search_firstname alias_cache conf base fn fn_options in
      display_firstname_results conf base alias_cache fn fn_options results
  | SurnameOnly sn -> search sn [ Surname ]
  | ParsedName { first_name = Some fn; surname = None; _ } when fn <> "" ->
      (* Route like FirstNameOnly: first-name queries never go through
         [search] / handle_search_results, which have no first-name
         method. *)
      let alias_cache = Some.AliasCache.create () in
      let results = search_firstname alias_cache conf base fn fn_options in
      display_firstname_results conf base alias_cache fn fn_options results
  | ParsedName
      {
        first_name = None;
        surname = Some sn;
        format = `SurnameGuess;
        original;
        _;
      }
    when sn <> "" -> (
      (* Single word, or pn starting with a particle: surname search first;
         if no surname matches, the whole pn is searched with every method,
         as a PersonName (misc names, public names, keys...). *)
      let person_components =
        {
          first_name = None;
          surname = None;
          oc = None;
          person_name = Some original;
          case = PersonName original;
        }
      in
      match persons_known_as conf base original with
      | [] ->
          let fallback () =
            full_search conn conf base person_components original full_order
              fn_options specify
          in
          full_search ~fallback conn conf base components sn [ Surname ]
            fn_options specify
      | public ->
          (* A public name (or alias) equal to the query takes precedence
             over the surname: "charlemagne" opens the emperor even if
             people named Charlemagne exist.  These people become the
             other possibilities (other_names=on on the redirect; listed
             with other_names=on, or when several persons match). *)
          let cache = StringCache.create () in
          let alias_cache = Some.AliasCache.create () in
          let r =
            dispatch_search_methods cache alias_cache conf base components sn
              [ Surname ] fn_options
          in
          let public_set =
            List.fold_left (fun s ip -> Iper.Set.add ip s) Iper.Set.empty public
          in
          let others =
            List.sort_uniq compare (List.rev_append r.exact r.partial)
            |> List.filter (fun ip -> not (Iper.Set.mem ip public_set))
          in
          handle_search_results alias_cache conn conf base original fn_options
            person_components specify
            { no_results with exact = public; partial = others })
  | ParsedName { first_name = None; surname = Some sn; _ } when sn <> "" ->
      search sn [ Surname ]
  | ParsedName { first_name = Some fn; surname = Some sn; _ } ->
      search (fn_sn fn sn) full_order
  | FirstNameSurname (fn, sn) -> search (fn_sn fn sn) full_order
  | PersonName pn -> search pn full_order
  | _ -> SrcfileDisplay.print_welcome conf base
