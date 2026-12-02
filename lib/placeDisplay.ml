(* Copyright (c) 1998-2007 INRIA *)

(* m=PLACES: the places by levels (country, then region, then town...), read
   from the index of the book of places. A level is the list of the terms
   above it, country first, given by [lv]; its places are an interval of the
   section [Place_last], whose keys put the terms in that order. The numbers
   are the mentions of the index (persons and families using a place),
   counted without reading anyone. The page is built by places.js from the
   JSON of json=list (the rows of a level, the places found, the places of
   the detailed display) and json=sn (the surnames of the places shown). *)

open Config
open Util
module Driver = Geneweb_db.Driver
module Dict = Geneweb_db.Dict
module Gutil = Geneweb_db.Gutil
module Divisions = Geneweb_geo.FrenchDivisions

type 'a env = Vother of 'a

let get_vother = function Vother x -> Some x
let set_vother x = Vother x
let page_size_key = "places_page_size"

(* beyond, a level has no link to the list of its persons (m=L) *)
let max_list = 2000

(* a base recording its places country first is read in the alphabetic
   order of the book *)
let section conf =
  if Place.places_inverted conf then Dict.Place else Dict.Place_last

let split_terms = Place.split_terms
let terms conf = Place.terms (Place.places_inverted conf)
let level_key lv = String.concat Dict.last_terms_sep lv

(* [lv]: the level shown, its terms country first *)
let level conf =
  match p_getenv conf.env "lv" with Some s -> split_terms s | None -> []

let opt_names = [ "f_sort"; "up"; "a_sort"; "word"; "start" ]

(* [rlm] in the links when it is not the default *)
let rlm_param conf =
  let n = Place.max_rlm_nbr conf in
  if n = Place.max_rlm_nbr_of_base conf then "" else "&rlm=" ^ string_of_int n

(* the options kept by the links of the page *)
let get_opt conf =
  String.concat ""
    (List.map
       (fun s ->
         if p_getenv conf.env s = Some "on" then "&" ^ s ^ "=on" else "")
       opt_names)
  ^ rlm_param conf

(* the places of a level: those under it, and those it names exactly. A
   place recorded country first is keyed as written, spaces after its commas
   or not: its entries are those of the first term, kept by their terms. *)
let entries conf base lv =
  let d = section conf in
  match lv with
  | [] -> (Driver.dict_entries_count base d "", [])
  | first :: _ when Place.places_inverted conf ->
      let n = List.length lv in
      let under, exact =
        List.partition
          (fun (_, tl) -> List.length tl > n)
          (List.filter_map
             (fun (istr, c) ->
               let tl = terms conf (Driver.sou base istr) in
               if List.filteri (fun i _ -> i < n) tl = lv then
                 Some ((istr, c), tl)
               else None)
             (Driver.dict_entries_count base d first))
      in
      (List.map fst under, List.map fst exact)
  | _ ->
      let k = level_key lv in
      ( Driver.dict_entries_count base d (k ^ Dict.last_terms_sep),
        Driver.dict_entries_count base d (k ^ "\000") )

let sum l = List.fold_left (fun n (_, c) -> n + c) 0 l
let label lv = String.concat ", " (List.rev lv)
let enc s = (Mutil.encode s :> string)
let esc s = (Util.escape_html s :> string)

(* the places designated by a link: the whole level, or with [lx=on] the
   level alone, without its suburbs, or with [sb] one of its suburbs *)
let designated conf base under exact =
  let suburb sb =
    List.filter
      (fun (istr, _) -> Place.only_suburb (Driver.sou base istr) = sb)
      exact
  in
  match p_getenv conf.env "sb" with
  | Some sb when sb <> "" -> suburb sb
  | Some _ | None ->
      if p_getenv conf.env "lx" = Some "on" then suburb ""
      else List.rev_append (List.rev exact) under

(* the rows of a list of places: [row terms] is the level of a place, or
   [None] to leave it out; each row with its mentions, its places, and
   whether some of them are under it *)
let rows conf base row l =
  let h = Hashtbl.create 256 in
  List.iter
    (fun (istr, n) ->
      let s = Driver.sou base istr in
      let tl = terms conf s in
      match row tl with
      | Some r ->
          (* under it: deeper places, or its suburbs *)
          let sub =
            List.length tl > List.length r || Place.only_suburb s <> ""
          in
          let n', l', sub' =
            Option.value ~default:(0, [], false) (Hashtbl.find_opt h r)
          in
          Hashtbl.replace h r (n + n', istr :: l', sub || sub')
      | None -> ())
    l;
  Hashtbl.fold (fun r (n, l, sub) acc -> (r, n, l, sub) :: acc) h []

let rec compare_terms l1 l2 =
  match (l1, l2) with
  | [], [] -> 0
  | [], _ -> -1
  | _, [] -> 1
  | t1 :: l1, t2 :: l2 ->
      let c = Gutil.alphabetic_order t1 t2 in
      if c <> 0 then c else compare_terms l1 l2

(* the sort asked: by frequency (upwards with [up]), else alphabetic,
   reversed with [a_sort] *)
let sort_of conf =
  let on n = p_getenv conf.env n = Some "on" in
  (on "f_sort", on "up", on "a_sort")

let no_sort = (false, false, false)

let sort_rows (f_sort, up, a_sort) rows =
  List.sort
    (fun (r1, n1, _, _) (r2, n2, _, _) ->
      if f_sort then
        let c = if up then compare n1 n2 else compare n2 n1 in
        if c <> 0 then c else compare_terms r1 r2
      else if a_sort then compare_terms r2 r1
      else compare_terms r1 r2)
    rows

(* the places of a level in the order of the book, by frequency or reversed *)
let sort_places (f_sort, up, a_sort) l =
  if f_sort then
    List.stable_sort
      (fun (_, n1) (_, n2) -> if up then compare n1 n2 else compare n2 n1)
      l
  else if a_sort then List.rev l
  else l

(* the surnames of the persons using some places, those the user may see,
   each with its persons *)
let surnames conf base istrs =
  let seen = Hashtbl.create 64 in
  let h = Hashtbl.create 64 in
  let add ip =
    if not (Hashtbl.mem seen ip) then (
      Hashtbl.replace seen ip ();
      let p = pget conf base ip in
      if authorized_age conf base p && not (is_hidden p) then
        let sn = Driver.sou base (Driver.get_surname p) in
        Hashtbl.replace h sn
          (ip :: Option.value ~default:[] (Hashtbl.find_opt h sn)))
  in
  List.iter
    (fun istr ->
      let ipers, ifams = Driver.dict_records base Dict.Place istr in
      List.iter add ipers;
      List.iter
        (fun ifam ->
          let f = Driver.foi base ifam in
          add (Driver.get_father f);
          add (Driver.get_mother f))
        ifams)
    istrs;
  List.sort
    (fun (s1, _) (s2, _) -> Gutil.alphabetic_order s1 s2)
    (Hashtbl.fold (fun sn ipl acc -> (sn, List.rev ipl) :: acc) h [])

(* the persons of a level are read for at most [max_list] mentions, and
   [page_budget] on a page *)
let page_budget = 10_000

(* the relationship graph of the persons of some places (m=RLM), as at the
   end of their list m=L: each person with the events at these places, N B M
   D S; between 2 and max_rlm_nbr persons, else "" *)
let rlm_query conf base istrs ipl =
  let n = List.length ipl in
  if n < 2 || n >= Place.max_rlm_nbr conf then ""
  else
    let set = Hashtbl.create 16 in
    List.iter (fun istr -> Hashtbl.replace set istr ()) istrs;
    let at istr = Hashtbl.mem set istr in
    let tag ip =
      let p = Driver.poi base ip in
      let married =
        Array.exists
          (fun ifam -> at (Driver.get_marriage_place (Driver.foi base ifam)))
          (Driver.get_family p)
      in
      String.concat ""
        [
          (if at (Driver.get_birth_place p) then "N" else "");
          (if at (Driver.get_baptism_place p) then "B" else "");
          (if married then "M" else "");
          (if at (Driver.get_death_place p) then "D" else "");
          (if at (Driver.get_burial_place p) then "S" else "");
        ]
    in
    let b = Buffer.create 256 in
    List.iteri
      (fun i ip ->
        Printf.bprintf b "&i%d=%s&t%d=%s" (i + 1) (Driver.Iper.to_string ip)
          (i + 1) (tag ip))
      ipl;
    "m=RLM" ^ Buffer.contents b

(* m=L for a level: its persons, or [None] beyond [max_list] mentions. With
   [lx=on], only the places named exactly by the level. The events chosen
   (bi, ba, de, bu, ma) keep the persons whose event is at one of these
   places; none chosen, every person and family using them. *)
let level_persons conf base =
  let lv = level conf in
  let under, exact = entries conf base lv in
  let places = designated conf base under exact in
  if lv = [] || sum places > max_list then None
  else
    let set = Hashtbl.create 64 in
    List.iter (fun (istr, _) -> Hashtbl.replace set istr ()) places;
    let at istr = Hashtbl.mem set istr in
    let on n = p_getenv conf.env n = Some "on" in
    let bi, ba, de, bu, ma = (on "bi", on "ba", on "de", on "bu", on "ma") in
    let any = bi || ba || de || bu || ma in
    (* [snf]: the persons of one surname, from the list of the surnames *)
    let surname = p_getenv conf.env "snf" in
    let seen = Hashtbl.create 64 in
    let acc = ref [] in
    let add ip =
      if not (Hashtbl.mem seen ip) then (
        Hashtbl.replace seen ip ();
        let p = pget conf base ip in
        match surname with
        | Some sn when Driver.sou base (Driver.get_surname p) <> sn -> ()
        | Some _ | None -> acc := p :: !acc)
    in
    List.iter
      (fun (istr, _) ->
        let ipers, ifams = Driver.dict_records base Dict.Place istr in
        List.iter
          (fun ip ->
            if not any then add ip
            else
              let p = Driver.poi base ip in
              if
                (bi && at (Driver.get_birth_place p))
                || (ba && at (Driver.get_baptism_place p))
                || (de && at (Driver.get_death_place p))
                || (bu && at (Driver.get_burial_place p))
              then add ip)
          ipers;
        List.iter
          (fun ifam ->
            let f = Driver.foi base ifam in
            if (not any) || (ma && at (Driver.get_marriage_place f)) then (
              add (Driver.get_father f);
              add (Driver.get_mother f)))
          ifams)
      places;
    Some (label lv, List.rev !acc)

(* the places under a level, by their next term *)
let children conf base lv under =
  let depth = List.length lv in
  rows conf base
    (fun tl ->
      if List.length tl > depth then
        Some (List.filteri (fun i _ -> i <= depth) tl)
      else None)
    under

(* the places found by a search [k], each down to the term found *)
let found conf base k under =
  rows conf base
    (fun tl ->
      if Place.find_in conf tl k then
        Some
          (List.filteri (fun i _ -> i < max 1 (Place.match_depth conf tl k)) tl)
      else None)
    under

let search conf =
  match p_getenv conf.env "k" with
  | Some k when String.trim k <> "" -> Some k
  | Some _ | None -> None

(* beyond, a list is sent sorted, a page at a time *)
let list_max = 10_000

let print_json conf json =
  Output.header conf "Content-type: application/json; charset=UTF-8";
  Output.header conf "Connection: close";
  Output.print_sstring conf (Yojson.Safe.to_string json)

let istr_json istr = `Intlit (Driver.Istr.to_string istr)
let strings_json l = `List (List.map (fun s -> `String s) l)

(* the places of some mentions, when their persons may be read *)
let ids_json n istrs =
  if n > page_budget then `Null else `List (List.map istr_json istrs)

let row_json (r, n, istrs, sub) =
  `List [ strings_json r; `Int n; `Bool sub; ids_json n istrs ]

(* the places named exactly by a level: itself, then its suburbs; each with
   its mentions, its places, and its place when it has one spelling *)
let exact_json base exact =
  let h = Hashtbl.create 8 in
  List.iter
    (fun (istr, n) ->
      let sb = Place.only_suburb (Driver.sou base istr) in
      let n', l = Option.value ~default:(0, []) (Hashtbl.find_opt h sb) in
      Hashtbl.replace h sb (n + n', istr :: l))
    exact;
  `List
    (List.map
       (fun (sb, (n, istrs)) ->
         `List
           [
             `String sb;
             `Int n;
             ids_json n istrs;
             (match istrs with
             | [ istr ] ->
                 `List [ istr_json istr; `String (Driver.sou base istr) ]
             | _ -> `Null);
           ])
       (List.sort
          (fun (s1, _) (s2, _) ->
            match (s1, s2) with
            | "", _ -> -1
            | _, "" -> 1
            | _ -> Gutil.alphabetic_order s1 s2)
          (Hashtbl.fold (fun sb v acc -> (sb, v) :: acc) h [])))

(* m=PLACES&json=list: the mentions of [lv] and its places, its exact places,
   and as [items] its rows, the places found by [k], or with [display=long]
   its places; whole and in their default order up to [list_max], else the
   page asked, sorted *)
let print_list_json conf base =
  let lv = level conf in
  let under, exact = entries conf base lv in
  let all = List.rev_append (List.rev exact) under in
  let total = sum all in
  let page sort to_json l =
    let n = List.length l in
    let full = n <= list_max in
    let l = sort (if full then no_sort else sort_of conf) l in
    let from, l =
      if full then (1, l)
      else
        let ((from, _) as s) =
          ListBar.slice ~gwf_key:page_size_key ~offer_all:conf.wizard conf n
        in
        (from, ListBar.take s l)
    in
    [
      ("total", `Int n);
      ("from", `Int from);
      ("full", `Bool full);
      ("items", `List (List.map to_json l));
    ]
  in
  let place_json (istr, n) =
    let s = Driver.sou base istr in
    `List [ `String s; `Int n; strings_json (terms conf s); istr_json istr ]
  in
  let items =
    match search conf with
    | Some k -> page sort_rows row_json (found conf base k under)
    | None when p_getenv conf.env "display" = Some "long" ->
        page sort_places place_json all
    | None -> page sort_rows row_json (children conf base lv under)
  in
  print_json conf
    (`Assoc
       (("n", `Int total)
       :: ("i", ids_json total (List.map fst all))
       :: ("x", exact_json base exact)
       :: items))

(* m=PLACES&json=sn, [g]: groups of places, separated by semicolons, their
   numbers by commas. For each, the surnames of their persons, each with its
   persons and the access to its person when it has one; with [r=on], the
   relationship graph of their persons *)
let print_sn_json conf base =
  let nb = Driver.nb_of_strings base in
  let istr s =
    match int_of_string_opt s with
    | Some i when i >= 0 && i < nb -> Some (Driver.Istr.of_string s)
    | Some _ | None -> None
  in
  let graph = p_getenv conf.env "r" = Some "on" in
  let access = function
    | [ ip ] -> `String (Util.acces conf base (pget conf base ip) :> string)
    | _ -> `Null
  in
  let group g =
    let istrs = List.filter_map istr (String.split_on_char ',' g) in
    let sns = surnames conf base istrs in
    `Assoc
      [
        ( "s",
          `List
            (List.map
               (fun (sn, ipl) ->
                 `List
                   [
                     `String sn;
                     `List
                       (List.map
                          (fun ip -> `Intlit (Driver.Iper.to_string ip))
                          ipl);
                     access ipl;
                   ])
               sns) );
        ( "r",
          `String
            (if graph then rlm_query conf base istrs (List.concat_map snd sns)
             else "") );
      ]
  in
  print_json conf
    (`List
       (List.map group
          (String.split_on_char ';'
             (Option.value ~default:"" (p_getenv conf.env "g")))))

(* the settings and the words of the list, for places.js *)
let places_conf conf base =
  let t key s = (key, `String (Utf8.capitalize_fst s)) in
  let book =
    Printf.sprintf
      (ftransl conf "book of %s")
      (transl_nth conf "place/places" 1)
  in
  Yojson.Safe.to_string
    (`Assoc
       [
         ("prefix", `String (commd conf :> string));
         ("index", `Bool (Driver.dict_has base (section conf)));
         ("wizard", `Bool conf.wizard);
         ("inverted", `Bool (Place.places_inverted conf));
         ( "ind",
           `Bool
             (List.assoc_opt "place_surname_link_to_ind" conf.base_env
             = Some "yes") );
         ("max_list", `Int max_list);
         ("budget", `Int page_budget);
         ("rlm", `Int (Place.max_rlm_nbr_of_base conf));
         ("rlm_max", `Int Place.max_rlm_nbr_max);
         ("size", `Int (ListBar.default_page_size ~gwf_key:page_size_key conf));
         ("sizes", `List (List.map (fun n -> `Int n) ListBar.page_sizes));
         ( "t",
           `Assoc
             [
               t "mentions" (transl conf "mentions title");
               t "surnames" (transl_nth conf "surname/surnames" 1);
               t "persons" (transl_nth conf "person/persons" 1);
               t "rlm" (transl conf "multi relations graph");
               t "more" (transl conf "show more");
               t "book" (book ^ transl conf ":");
               t "places" (transl_nth conf "place/places" 1);
               t "rows" (transl conf "rows per page");
               t "all" (transl conf "all");
               t "previous" (transl conf "previous");
               t "next" (transl conf "next");
             ] );
       ])
  |> Str.split_delim (Str.regexp_string "</")
  |> String.concat "<\\/"

let division_period conf (p : Divisions.period) =
  match (p.since, p.until) with
  | Some s, Some u when s = u -> string_of_int s
  | Some s, Some u -> Printf.sprintf "%d–%d" s u
  | Some s, None -> Printf.sprintf (ftransl conf "places: since %d") s
  | None, Some u -> Printf.sprintf (ftransl conf "places: until %d") u
  | None, None -> ""

let division_years conf (nm : Divisions.name) =
  match
    List.filter (( <> ) "") (List.map (division_period conf) nm.periods)
  with
  | [] -> ""
  | l ->
      Printf.sprintf {|<small class="text-body-secondary">(%s)</small>|}
        (String.concat ", " l)

let division_href conf (nm : Divisions.name) =
  Printf.sprintf "%sm=PLACES%s&k=%s"
    (commd conf :> string)
    (get_opt conf) (enc nm.name)

let division_current k (nm : Divisions.name) =
  if k = Some nm.name then {| class="fw-bold" aria-current="true"|} else ""

let division_name conf k (nm : Divisions.name) =
  let years = division_years conf nm in
  Printf.sprintf {|<a href="%s"%s>%s</a>%s|} (division_href conf nm)
    (division_current k nm) (esc nm.name)
    (if years = "" then "" else " " ^ years)

let division_summary k (nm : Divisions.name) =
  Printf.sprintf {|<span%s>%s</span>|}
    (if k = Some nm.name then {| class="fw-bold"|} else "")
    (esc nm.name)

let division_search conf (nm : Divisions.name) =
  let title =
    esc
      (Utf8.capitalize_fst (transl_nth conf "search/case sensitive" 0)
      ^ " " ^ nm.name)
  in
  Printf.sprintf
    {|<span class="ps-geo-meta">%s<a href="%s" class="ps-geo-search" title="%s" aria-label="%s"><i class="fa fa-magnifying-glass fa-sm" aria-hidden="true"></i></a></span>|}
    (division_years conf nm) (division_href conf nm) title title

let rec division_has k (e : Divisions.entity) =
  List.exists (fun (nm : Divisions.name) -> nm.name = k) e.names
  || List.exists (division_has k) e.children

let division_opened k l =
  match k with Some k -> List.exists (division_has k) l | None -> false

let division_details buf ~opened summary search f =
  Printf.bprintf buf
    {|<details%s><summary>%s</summary>%s<ul class="ps-geo-list">|}
    (if opened then " open" else "")
    summary search;
  f ();
  Buffer.add_string buf "</ul></details>"

let rec print_division conf k buf (e : Divisions.entity) =
  match (e.children, e.names) with
  | [], names ->
      Printf.bprintf buf
        {|<li class="ps-geo-dep"><span class="ps-geo-code">%s</span><span>%s</span></li>|}
        (Option.value ~default:"" e.code)
        (String.concat "<br>" (List.map (division_name conf k) names))
  | l, nm :: former ->
      Buffer.add_string buf "<li>";
      division_details buf ~opened:(division_opened k [ e ])
        (division_summary k nm) (division_search conf nm) (fun () ->
          List.iter
            (fun nm ->
              Printf.bprintf buf "<li>%s</li>" (division_name conf k nm))
            former;
          List.iter (print_division conf k buf) l);
      Buffer.add_string buf "</li>\n"
  | _, [] -> ()

let french_divisions conf =
  let k = p_getenv conf.env "k" in
  let buf = Buffer.create 65536 in
  let heading key l =
    Buffer.add_string buf "<li>";
    division_details buf ~opened:(division_opened k l)
      (esc (Utf8.capitalize_fst (transl conf key)))
      ""
      (fun () -> List.iter (print_division conf k buf) l);
    Buffer.add_string buf "</li>\n"
  in
  let france = Divisions.france in
  Printf.bprintf buf {|<nav class="ps-geo" aria-label="%s">|}
    (esc (Utf8.capitalize_fst (transl conf "places: regions and departments")));
  (match france.names with
  | nm :: _ ->
      division_details buf ~opened:true (division_summary k nm)
        (division_search conf nm) (fun () ->
          List.iter (print_division conf k buf) france.children;
          heading "places: overseas" Divisions.overseas;
          heading "places: outside the borders" Divisions.abroad)
  | [] -> ());
  Buffer.add_string buf "</nav>\n";
  Buffer.contents buf

let print_all_places_surnames conf base =
  match p_getenv conf.env "json" with
  | Some "list" -> print_list_json conf base
  | Some "sn" -> print_sn_json conf base
  | Some _ | None ->
      let title _ =
        Output.print_sstring conf
          (Utf8.capitalize_fst (transl conf "places: persons and surnames"))
      in
      Hutil.header conf title;
      let ifun =
        Templ.
          {
            eval_var =
              (fun _ _ _ -> function
                | [ "french_divisions" ] -> VVstring (french_divisions conf)
                | [ "lv_tail" ] ->
                    VVstring
                      (if p_getenv conf.env "lv" = Some "" then "&lv=" else "")
                | [ "places_conf" ] -> VVstring (places_conf conf base)
                | _ -> raise Not_found);
            eval_transl = (fun _ -> Templ.eval_transl conf);
            eval_predefined_apply = (fun _ -> raise Not_found);
            get_vother;
            set_vother;
            print_foreach = (fun _ -> raise Not_found);
          }
      in
      Templ.output conf ifun Templ.Env.empty
        (Driver.empty_person base Driver.Iper.dummy)
        "places";
      let asked = search conf <> None || p_getenv conf.env "lv" <> None in
      if asked && conf.wizard && not (Driver.dict_has base (section conf)) then
        Output.printf conf
          "<div class=\"alert alert-warning py-2 mt-2\">%s %s</div>\n"
          (Utf8.capitalize_fst (transl conf "places: no index"))
          (Printf.sprintf
             (ftransl conf "places: no index, reindex %s")
             ("<kbd>gwc -reindex " ^ esc conf.bname ^ "</kbd>"));
      Output.print_sstring conf "<div class=\"clearfix\"></div>\n";
      Hutil.trailer conf
