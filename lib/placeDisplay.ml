(* Copyright (c) 1998-2007 INRIA *)

(* m=PLACES: the places by levels (country, then region, then town...), read
   from the index of the book of places. A level is the list of the terms
   above it, country first, given by [lv]; its places are an interval of the
   section [Place_last], whose keys put the terms in that order. The numbers
   are the mentions of the index (persons and families using a place),
   counted without reading anyone; the persons are read only for the
   surnames of the detailed display, for the places of its page. *)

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

(* the parameters of a link designating a level, alone, or a suburb *)
let designation ?(exact = false) ?suburb lv =
  "&lv="
  ^ enc (level_key lv)
  ^
  match suburb with
  | Some sb -> "&sb=" ^ enc sb
  | None -> if exact then "&lx=on" else ""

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

let sort_rows conf rows =
  let f_sort = p_getenv conf.env "f_sort" = Some "on" in
  let up = p_getenv conf.env "up" = Some "on" in
  let a_sort = p_getenv conf.env "a_sort" = Some "on" in
  List.sort
    (fun (r1, n1, _, _) (r2, n2, _, _) ->
      if f_sort then
        let c = if up then compare n1 n2 else compare n2 n1 in
        if c <> 0 then c else compare_terms r1 r2
      else if a_sort then compare_terms r2 r1
      else compare_terms r1 r2)
    rows

let level_url conf lv =
  Printf.sprintf "%sm=PLACES%s%s"
    (commd conf :> string)
    (get_opt conf)
    ("&lv=" ^ enc (level_key lv))

let link_icon href title icon =
  Printf.sprintf
    "<a href=\"%s\" class=\"ps-act ms-1\" title=\"%s\" aria-label=\"%s\"><i \
     class=\"fa %s fa-sm\" aria-hidden=\"true\"></i></a>"
    href title title icon

(* for wizards, the book of places at the entries of a level *)
let book_link conf lv =
  if (not conf.wizard) || lv = [] then ""
  else
    let book =
      Printf.sprintf
        (ftransl conf "book of %s")
        (transl_nth conf "place/places" 1)
    in
    link_icon
      (Printf.sprintf "%sm=MOD_DATA&data=place%s&s=%s"
         (commd conf :> string)
         (if Place.places_inverted conf then "" else "&o=r")
         (enc (level_key lv)))
      (esc (Utf8.capitalize_fst book ^ transl conf ":" ^ " “" ^ label lv ^ "”"))
      "fa-wand-magic-sparkles"

(* for wizards, the entry of a suburb in the book of places, when it has one
   spelling; else the entries of its level *)
let suburb_book_link conf base lv istrs =
  match istrs with
  | [ istr ] when conf.wizard ->
      let s = Driver.sou base istr in
      link_icon
        (Printf.sprintf "%sm=MOD_DATA&data=place&key=%s&s=%s"
           (commd conf :> string)
           (Driver.Istr.to_string istr)
           (enc s))
        (esc
           (Utf8.capitalize_fst
              (Printf.sprintf
                 (ftransl conf "book of %s")
                 (transl_nth conf "place/places" 1))
           ^ transl conf ":" ^ " “" ^ s ^ "”"))
        "fa-wand-magic-sparkles"
  | _ -> book_link conf lv

let print_mentions conf n =
  Output.printf conf
    "<span class=\"text-body-secondary ms-1\" title=\"%s\">(%d)</span>"
    (esc (Utf8.capitalize_fst (transl conf "mentions title")))
    n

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

(* the link to a list of persons; to the page of the person when it has one *)
let persons_href conf base list = function
  | [ ip ] ->
      (commd conf :> string)
      ^ (Util.acces conf base (pget conf base ip) :> string)
  | _ -> list

(* the relationship graph of the persons of some places (m=RLM), as at the
   end of their list m=L: each person with the events at these places, N B M
   D S; between 2 and max_rlm_nbr persons *)
let rlm_link conf base istrs ipl =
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
    link_icon
      ((commd conf :> string) ^ "m=RLM" ^ Buffer.contents b)
      (esc (Utf8.capitalize_fst (transl conf "multi relations graph")))
      "fa-bezier-curve"

(* "(surnames / persons)" of a level, read when its mentions fit in the
   budget: the surnames lead to their list, the persons to m=L; else its
   mentions, from the index. Returns the link to the graph of its persons,
   when they are read *)
let print_counts conf base ~budget ?exact ?suburb lv n istrs =
  if lv <> [] && n <= max_list && n <= !budget then (
    budget := !budget - n;
    let sns = surnames conf base istrs in
    let np = List.fold_left (fun np (_, l) -> np + List.length l) 0 sns in
    let lv_url = designation ?exact ?suburb lv in
    let ipl = List.concat_map snd sns in
    Output.printf conf
      "<span class=\"text-body-secondary ms-1\">(<a class=\"ps-sn-toggle\" \
       aria-expanded=\"false\" href=\"%sm=PLACES%s%s&snl=on\" \
       title=\"%s\">%d</a>/<a href=\"%s\" title=\"%s\">%d</a>)</span>"
      (commd conf :> string)
      (get_opt conf) lv_url
      (esc (Utf8.capitalize_fst (transl_nth conf "surname/surnames" 1)))
      (List.length sns)
      (persons_href conf base
         ((commd conf :> string) ^ "m=L&data=place" ^ lv_url)
         ipl)
      (esc (Utf8.capitalize_fst (transl_nth conf "person/persons" 1)))
      np;
    rlm_link conf base istrs ipl)
  else (
    print_mentions conf n;
    "")

(* a row: a place with places under it unfolds them in place (JS), its
   arrow enters its level; [text]: the whole place in a search, its last
   term in a level *)
let print_row conf base ~budget ?(text = label) (lv, n, istrs, sub) =
  Output.print_sstring conf "<li>";
  if sub then
    Output.printf conf
      "<a class=\"ps-toggle\" href=\"%s\" aria-expanded=\"false\"><i \
       class=\"fa fa-caret-right fa-fw\" aria-hidden=\"true\"></i>%s</a>"
      (level_url conf lv)
      (esc (text lv))
  else Output.printf conf "<span class=\"ps-leaf\">%s</span>" (esc (text lv));
  let rlm = print_counts conf base ~budget lv n istrs in
  if sub then
    Output.print_sstring conf
      (link_icon (level_url conf lv)
         (esc (Utf8.capitalize_fst (transl conf "show more")))
         "fa-magnifying-glass");
  Output.print_sstring conf (book_link conf lv);
  Output.print_sstring conf rlm;
  Output.print_sstring conf "</li>\n"

(* the levels above [lv], each a link, and [lv] *)
let print_breadcrumb conf base ~budget lv total istrs =
  if lv <> [] then (
    Output.print_sstring conf
      "<nav aria-label=\"breadcrumb\"><ol class=\"breadcrumb mb-2\">";
    let crumb href text =
      Output.printf conf
        "<li class=\"breadcrumb-item\"><a href=\"%s\">%s</a></li>" href text
    in
    crumb (level_url conf [])
      (esc (Utf8.capitalize_fst (transl_nth conf "place/places" 1)));
    let rec loop above = function
      | [] -> ()
      | [ t ] ->
          Output.printf conf
            "<li class=\"breadcrumb-item active\" aria-current=\"page\">%s"
            (esc t);
          let rlm = print_counts conf base ~budget lv total istrs in
          Output.print_sstring conf (book_link conf lv);
          Output.print_sstring conf rlm;
          Output.print_sstring conf "</li>"
      | t :: l ->
          let above = t :: above in
          crumb (level_url conf (List.rev above)) (esc t);
          loop above l
    in
    loop [] lv;
    Output.print_sstring conf "</ol></nav>\n")

(* a surname and the list of its persons at the place *)
let print_surname conf base place (sn, ipl) =
  let n = List.length ipl in
  let href =
    match ipl with
    | [ ip ]
      when List.assoc_opt "place_surname_link_to_ind" conf.base_env = Some "yes"
      ->
        (Util.commd conf :> string)
        ^ (Util.acces conf base (pget conf base ip) :> string)
    | _ -> Printf.sprintf "%sm=N&v=%s" (commd conf :> string) (enc sn)
  in
  Output.printf conf "<a href=\"%s\">%s</a>&nbsp;(" href (esc sn);
  if n = 1 then
    Output.printf conf "<a href=\"%s\">1</a>)" (persons_href conf base "" ipl)
  else if n < Place.max_rlm_nbr conf then (
    Output.printf conf "<a href=\"%sm=L&data=place&k=%s&nb=%d"
      (commd conf :> string)
      (enc place) n;
    List.iteri
      (fun i ip ->
        Output.printf conf "&i%d=%s&p%d=%s" i (Driver.Iper.to_string ip) i
          (enc place))
      ipl;
    Output.printf conf "\">%d</a>)" n)
  else Output.printf conf "%d)" n

(* the detailed display: the places of the page, each with its surnames *)
let sort_places conf l =
  if p_getenv conf.env "f_sort" = Some "on" then
    let up = p_getenv conf.env "up" = Some "on" in
    List.stable_sort
      (fun (_, n1) (_, n2) -> if up then compare n1 n2 else compare n2 n1)
      l
  else if p_getenv conf.env "a_sort" = Some "on" then List.rev l
  else l

let print_details conf base places =
  Output.print_sstring conf "<ul class=\"list-unstyled\">\n";
  List.iter
    (fun (istr, _) ->
      let s = Driver.sou base istr in
      let place = Place.normalize_place (Place.places_inverted conf) s in
      Output.printf conf
        "<li class=\"mb-1\"><span class=\"fw-semibold\">%s</span>" (esc s);
      Output.print_sstring conf (book_link conf (terms conf s));
      Output.print_sstring conf "<br><span class=\"ms-3\">";
      Mutil.list_iter_first
        (fun first sn ->
          if not first then Output.print_sstring conf ", ";
          print_surname conf base place sn)
        (surnames conf base [ istr ]);
      Output.print_sstring conf "</span></li>\n")
    places;
  Output.print_sstring conf "</ul>\n"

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
  |> sort_rows conf

(* the rows [shown] of the [total] places under a level, after the places it
   names exactly; in a fragment (unfolded in place), a link to the level
   when some are not shown *)
let print_children conf base ~budget ~fragment lv shown total exact =
  let last r = List.fold_left (fun _ t -> t) "" r in
  Output.print_sstring conf
    (if fragment then "<ul class=\"list-unstyled ms-4\">\n"
     else "<ul class=\"list-unstyled\">\n");
  (* the places named exactly by the level: itself, then its suburbs *)
  let by_suburb = Hashtbl.create 8 in
  List.iter
    (fun (istr, n) ->
      let sb = Place.only_suburb (Driver.sou base istr) in
      let n', l =
        Option.value ~default:(0, []) (Hashtbl.find_opt by_suburb sb)
      in
      Hashtbl.replace by_suburb sb (n + n', istr :: l))
    exact;
  (match Hashtbl.find_opt by_suburb "" with
  | Some (n, istrs) ->
      Output.printf conf "<li><span class=\"ps-leaf\">%s</span>"
        (esc (if fragment then last lv else label lv));
      let rlm = print_counts conf base ~budget ~exact:true lv n istrs in
      Output.print_sstring conf (book_link conf lv);
      Output.print_sstring conf rlm;
      Output.print_sstring conf "</li>\n"
  | None -> ());
  List.iter
    (fun (sb, (n, istrs)) ->
      Output.printf conf "<li><span class=\"ps-leaf fst-italic\">%s</span>"
        (esc sb);
      let rlm = print_counts conf base ~budget ~suburb:sb lv n istrs in
      Output.print_sstring conf (suburb_book_link conf base lv istrs);
      Output.print_sstring conf rlm;
      Output.print_sstring conf "</li>\n")
    (List.sort
       (fun (s1, _) (s2, _) -> Gutil.alphabetic_order s1 s2)
       (Hashtbl.fold
          (fun sb v acc -> if sb = "" then acc else (sb, v) :: acc)
          by_suburb []));
  List.iter (print_row conf base ~budget ~text:last) shown;
  if fragment && List.length shown < total then
    Output.printf conf "<li class=\"ps-leaf\"><a href=\"%s\">… %d</a></li>\n"
      (level_url conf lv) total;
  Output.print_sstring conf "</ul>\n"

(* m=PLACES&snl=on: the surnames of the places designated, each with the list
   of its persons there *)
let print_surnames conf base lv istrs =
  let f_sort = p_getenv conf.env "f_sort" = Some "on" in
  let sns = surnames conf base istrs in
  let sns =
    if f_sort then
      List.stable_sort
        (fun (_, l1) (_, l2) -> compare (List.length l2) (List.length l1))
        sns
    else sns
  in
  let des =
    designation
      ~exact:(p_getenv conf.env "lx" = Some "on")
      ?suburb:
        (match p_getenv conf.env "sb" with
        | Some sb when sb <> "" -> Some sb
        | Some _ | None -> None)
      lv
  in
  Output.print_sstring conf "<p class=\"ps-surnames\">\n";
  Mutil.list_iter_first
    (fun first (sn, ipl) ->
      if not first then Output.print_sstring conf ", ";
      Output.printf conf
        "<a href=\"%sm=N&v=%s\">%s</a>&nbsp;(<a href=\"%s\">%d</a>)"
        (commd conf :> string)
        (enc sn) (esc sn)
        (persons_href conf base
           (Printf.sprintf "%sm=L&data=place%s&snf=%s"
              (commd conf :> string)
              des (enc sn))
           ipl)
        (List.length ipl))
    sns;
  Output.print_sstring conf "</p>\n"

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
  let lv = level conf in
  let budget = ref page_budget in
  if p_getenv conf.env "frag" = Some "on" && p_getenv conf.env "snl" = Some "on"
  then (
    (* the surnames of a place, unfolded under it *)
    let under, exact = entries conf base lv in
    let istrs = designated conf base under exact in
    if lv <> [] && sum istrs <= max_list then (
      Output.print_sstring conf "<div class=\"ps-sn ms-4\">";
      print_surnames conf base lv (List.map fst istrs);
      Output.print_sstring conf "</div>\n"))
  else if p_getenv conf.env "frag" = Some "on" then
    (* the places under [lv], unfolded in the page that asked them *)
    let under, exact = entries conf base lv in
    let rows = children conf base lv under in
    let n = ListBar.page_size ~gwf_key:page_size_key conf in
    print_children conf base ~budget ~fragment:true lv
      (List.filteri (fun i _ -> i < n) rows)
      (List.length rows) exact
  else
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
    let k =
      match p_getenv conf.env "k" with
      | Some k when String.trim k <> "" -> Some k
      | Some _ | None -> None
    in
    let long = p_getenv conf.env "display" = Some "long" in
    let asked = k <> None || p_getenv conf.env "lv" <> None in
    let has_index = Driver.dict_has base (section conf) in
    (if asked && not has_index then (
       if conf.wizard then
         Output.printf conf
           "<div class=\"alert alert-warning py-2 mt-2\">%s %s</div>\n"
           (Utf8.capitalize_fst (transl conf "places: no index"))
           (Printf.sprintf
              (ftransl conf "places: no index, reindex %s")
              ("<kbd>gwc -reindex " ^ esc conf.bname ^ "</kbd>")))
     else if asked then
       (* the page without [n] and [from] *)
       (* [k] last in the links *)
       let href, tail =
         match k with
         | Some k ->
             ( Printf.sprintf "%sm=PLACES%s"
                 (commd conf :> string)
                 (get_opt conf),
               "&k=" ^ enc k )
         | None -> (level_url conf lv, "")
       in
       let hidden () =
         let h n v = Util.hidden_input_s conf n v in
         h "m" "PLACES";
         List.iter
           (fun n -> if p_getenv conf.env n = Some "on" then h n "on")
           opt_names;
         (let n = Place.max_rlm_nbr conf in
          if n <> Place.max_rlm_nbr_of_base conf then h "rlm" (string_of_int n));
         if p_getenv conf.env "lv" <> None then h "lv" (level_key lv);
         if long then h "display" "long";
         Option.iter (h "k") k
       in
       let offer_all = conf.wizard in
       let bar total =
         ListBar.print_list_bar ~gwf_key:page_size_key ~begins:false ~offer_all
           ~tail conf
           ~href:(href ^ if long then "&display=long" else "")
           ~hidden
           (Some
              (total, ListBar.slice ~gwf_key:page_size_key ~offer_all conf total))
       in
       let page l =
         ListBar.take
           (ListBar.slice ~gwf_key:page_size_key ~offer_all conf (List.length l))
           l
       in
       let under, exact = entries conf base lv in
       let all = List.rev_append (List.rev exact) under in
       match k with
       | Some k ->
           (* the search, in any place: each place found is shown down to the
            term found *)
           let found =
             rows conf base
               (fun tl ->
                 if Place.find_in conf tl k then
                   Some
                     (List.filteri
                        (fun i _ -> i < max 1 (Place.match_depth conf tl k))
                        tl)
                 else None)
               under
             |> sort_rows conf
           in
           bar (List.length found);
           Output.print_sstring conf "<ul class=\"list-unstyled\">\n";
           List.iter (print_row conf base ~budget) (page found);
           Output.print_sstring conf "</ul>\n"
       | None when p_getenv conf.env "snl" = Some "on" && lv <> [] ->
           let istrs = List.map fst (designated conf base under exact) in
           print_breadcrumb conf base ~budget:(ref 0) lv (sum all) istrs;
           (match p_getenv conf.env "sb" with
           | Some sb when sb <> "" ->
               Output.printf conf "<p class=\"fw-semibold\">[%s] - %s</p>\n"
                 (esc sb)
                 (esc (label lv))
           | Some _ | None ->
               if p_getenv conf.env "lx" = Some "on" then
                 Output.printf conf "<p class=\"fw-semibold\"><em>%s</em></p>\n"
                   (esc (label lv)));
           if sum all <= page_budget then print_surnames conf base lv istrs
       | None when long ->
           (* the places of the level in the order of the book *)
           print_breadcrumb conf base ~budget lv (sum all) (List.map fst all);
           bar (List.length all);
           print_details conf base (page (sort_places conf all))
       | None ->
           let rows = children conf base lv under in
           print_breadcrumb conf base ~budget lv (sum all) (List.map fst all);
           if rows <> [] then bar (List.length rows);
           print_children conf base ~budget ~fragment:false lv (page rows)
             (List.length rows) exact);
    Output.print_sstring conf "<div class=\"clearfix\"></div>\n";
    Hutil.trailer conf
