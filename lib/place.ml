(* Copyright (c) 1998-2007 INRIA *)

open Config
open Util

let src = Logs.Src.create ~doc:"Place" "PLAC"

module Log = (val Logs.src_log src : Logs.LOG)
module Driver = Geneweb_db.Driver
module Gutil = Geneweb_db.Gutil

(* max number of persons for which a m=RLM graph will be computed *)
let max_rlm_nbr_default = 80

let suburb_aux sub nosub s =
  match Geneweb_db.Dict.suburb s with
  | Some (i, j) -> sub s (String.length s) i j
  | None -> nosub s

(** [split_suburb "[foo-bar] - boobar (baz)"] is ["foo-bar", "boobar (baz)")] *)
let split_suburb =
  suburb_aux
    (fun s len i j -> (String.sub s 1 (i - 1), String.sub s j (len - j)))
    (fun s -> ("", s))

(** [only_suburb "[foo-bar] - boobar (baz)"] is ["foo-bar"]
    [only_suburb "boobar (baz)"] is [""] *)
let only_suburb =
  suburb_aux (fun s _len i _j -> String.sub s 1 (i - 1)) (fun _ -> "")

(** [without_suburb "[foo-bar] - boobar (baz)"] is ["boobar (baz)"]
    [without_suburb "boobar (baz)"] is ["boobar (baz)"] *)
let without_suburb = Geneweb_db.Dict.without_suburb

let of_input ~suburb place =
  let place = String.trim place and suburb = String.trim suburb in
  let compose sub main =
    let sub = String.trim (Name.strip_c (Name.strip_c sub '[') ']') in
    let main = String.trim main in
    if sub = "" then main
    else if main = "" then sub
    else Printf.sprintf "[%s] - %s" sub main
  in
  match Geneweb_db.Dict.suburb place with
  | Some _ when suburb = "" -> place
  | Some _ -> compose suburb (without_suburb place)
  | None -> (
      match String.index_opt place '|' with
      | Some i ->
          compose
            (if suburb = "" then String.sub place 0 i else suburb)
            (String.sub place (i + 1) (String.length place - i - 1))
      | None -> compose suburb place)

let normalize =
  suburb_aux
    (fun s len i j ->
      let b = Bytes.create (len - j + i + 1) in
      Bytes.blit_string s 1 b 0 (i - 1);
      Bytes.unsafe_set b (i - 1) ',';
      Bytes.unsafe_set b i ' ';
      Bytes.blit_string s j b (i + 1) (len - j);
      Bytes.unsafe_to_string b)
    (fun s -> s)

let compare_places s1 s2 =
  let ss1, s1 = split_suburb s1 in
  let ss2, s2 = split_suburb s2 in
  match
    Mutil.list_compare Gutil.alphabetic_order
      (String.split_on_char ',' s1)
      (String.split_on_char ',' s2)
  with
  | 0 -> Gutil.alphabetic_order ss1 ss2
  | x -> x

(* the links to m=L carry one person per parameter: beyond, the URL is too
   long for browsers and servers *)
let max_rlm_nbr_max = 100
let bound n = max 1 (min max_rlm_nbr_max n)
let get_int v = Option.bind v int_of_string_opt

let max_rlm_nbr_of_base conf =
  bound
    (Option.value ~default:max_rlm_nbr_default
       (get_int (List.assoc_opt "max_rlm_nbr" conf.base_env)))

(* [rlm], the short name m=PLACES gives it, or [max_rlm_nbr] *)
let max_rlm_nbr conf =
  match get_int (p_getenv conf.env "rlm") with
  | Some n -> bound n
  | None -> (
      match get_int (p_getenv conf.env "max_rlm_nbr") with
      | Some n -> bound n
      | None -> max_rlm_nbr_of_base conf)

(* [String.length s > 0] is always true because we already tested [is_empty_string].
   If it is not true, then the base should be cleaned. *)
let fold_place_long inverted s =
  match String.length s with
  | 0 ->
      Log.warn (fun k -> k "Zero length string in fold_place_long!");
      ([], "")
  | _ ->
      let sub = only_suburb s in
      let s = without_suburb s in
      let len = String.length s in
      (* Trimm spaces after ',' and build reverse String.split_on_char ',' *)
      let rec loop iend list i ibeg =
        if i = iend then
          if i > ibeg then String.sub s ibeg (i - ibeg) :: list else list
        else
          let list, ibeg =
            match String.unsafe_get s i with
            | ',' ->
                let list =
                  if i > ibeg then String.sub s ibeg (i - ibeg) :: list
                  else list
                in
                (list, i + 1)
            | ' ' when i = ibeg -> (list, i + 1)
            | _ -> (list, ibeg)
          in
          loop iend list (i + 1) ibeg
      in
      let list =
        if String.unsafe_get s (len - 1) = ')' then
          match String.rindex_opt s '(' with
          | Some i when i < len - 2 ->
              let j =
                let rec loop i =
                  if i >= 0 && String.unsafe_get s i = ' ' then loop (i - 1)
                  else i + 1
                in
                loop (i - 1)
              in
              String.sub s (i + 1) (len - i - 2) :: loop j [] 0 0
          | _ -> loop len [] 0 0
        else loop len [] 0 0
      in
      ((if inverted then List.rev list else list), sub)

type component = { text : string; pos : int; len : int; suburb : bool }

(* Same parse as [fold_place_long], but every component keeps its byte span in
   the raw string, so a later rewrite can replace exactly that span and leave
   separators, parentheses and the suburb syntax untouched. The result is
   root-first (like [fst (fold_place_long inverted s)]), with the suburb, if
   any, appended last as the finest level. *)
let components inverted s =
  let slen = String.length s in
  if slen = 0 then []
  else
    let sub, start =
      suburb_aux
        (fun _s _len i j ->
          ( Some
              {
                text = String.sub s 1 (i - 1);
                pos = 1;
                len = i - 1;
                suburb = true;
              },
            j ))
        (fun _ -> (None, 0))
        s
    in
    let mk b e =
      { text = String.sub s b (e - b); pos = b; len = e - b; suburb = false }
    in
    (* mirror of the comma loop in [fold_place_long], on s.[start..iend) *)
    let comma_split iend =
      let rec loop list i ibeg =
        if i = iend then if i > ibeg then mk ibeg i :: list else list
        else
          match String.unsafe_get s i with
          | ',' ->
              let list = if i > ibeg then mk ibeg i :: list else list in
              loop list (i + 1) (i + 1)
          | ' ' when i = ibeg -> loop list (i + 1) (i + 1)
          | _ -> loop list (i + 1) ibeg
      in
      loop [] start start
    in
    let list =
      if start < slen && String.unsafe_get s (slen - 1) = ')' then
        match String.rindex_from_opt s (slen - 1) '(' with
        | Some i when i >= start && i < slen - 2 ->
            let j =
              let rec loop i =
                if i >= start && String.unsafe_get s i = ' ' then loop (i - 1)
                else i + 1
              in
              loop (i - 1)
            in
            mk (i + 1) (slen - 1) :: comma_split j
        | _ -> comma_split slen
      else comma_split slen
    in
    let list = if inverted then List.rev list else list in
    match sub with Some c -> list @ [ c ] | None -> list

let places_to_string inverse pl =
  (* TODO reverse ??*)
  let pl = if inverse then List.rev pl else pl in
  let rec loop acc first = function
    | p :: l -> loop (p ^ (if first then "" else ", ") ^ acc) false l
    | [] -> acc
  in
  loop "" true pl

let split_terms s =
  List.filter_map
    (fun t ->
      let t = String.trim t in
      if t = "" then None else Some t)
    (String.split_on_char ',' s)

(* the order of the keys of the book of places: from the last term, or as
   written when the places are recorded country first *)
let terms inverted s =
  if inverted then split_terms (Geneweb_db.Dict.without_suburb s)
  else Geneweb_db.Dict.last_terms s

let normalize_place inverted s =
  String.concat ", " (List.rev (terms inverted s))

let places_inverted conf =
  List.assoc_opt "places_inverted" conf.base_env = Some "yes"

let apostrophes = Str.regexp "\xE2\x80\x99\\|\xE2\x80\x98\\|\xCA\xBC"
let search_key s = Name.lower (Str.global_replace apostrophes "'" s)

(* The parts of a query [ini] (split on commas, or "aaaa (bbbb)") and the
   test of a part against a term, honouring [word] and [start]. *)
let query conf ini =
  let word = p_getenv conf.env "word" = Some "on" in
  let start = p_getenv conf.env "start" = Some "on" in
  let inil = String.split_on_char ',' ini in
  let inil =
    if List.length inil = 1 then
      match String.index_opt ini '(' with
      | Some index when index > 0 ->
          [
            String.sub ini 0 (index - 1);
            String.sub ini index (String.length ini - index);
          ]
      | Some _index -> [ ini ]
      | None -> [ ini ]
    else inil
  in
  let matches p ini =
    let ini = search_key (String.trim ini) in
    if word then search_key p = ini
    else if start then String.starts_with ~prefix:ini (search_key p)
    else Mutil.contains (search_key p) ini
  in
  (inil, matches)

let find_in conf x ini =
  let inil, matches = query conf ini in
  List.for_all (fun ini -> List.exists (fun p -> matches p ini) x) inil

let match_depth conf x ini =
  let inil, matches = query conf ini in
  List.fold_left
    (fun (i, d) p -> (i + 1, if List.exists (matches p) inil then i + 1 else d))
    (0, 0) x
  |> snd
