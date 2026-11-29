(* Copyright (c) 1998-2007 INRIA *)

open Config
open Util
module Driver = Geneweb_db.Driver
module Gutil = Geneweb_db.Gutil

type 'a env = Vother of 'a

let get_vother = function Vother x -> Some x
let set_vother x = Vother x

let opt_names =
  [
    "bi";
    "ba";
    "de";
    "bu";
    "ma";
    "f_sort";
    "up";
    "a_sort";
    "lower";
    "word";
    "case";
    "any";
  ]

let get_opt conf =
  String.concat ""
    (List.map
       (fun s ->
         if p_getenv conf.env s = Some "on" then "&" ^ s ^ "=on" else "")
       opt_names)

let rec sort_place_utf8 k1 k2 =
  match (k1, k2) with
  | ([], sub1), ([], sub2) -> Gutil.alphabetic_order sub1 sub2
  | _, ([], _) -> 1
  | ([], _), _ -> -1
  | (p1 :: pl1, sub1), (p2 :: pl2, sub2) ->
      if Gutil.alphabetic_order p1 p2 = 0 then
        sort_place_utf8 (pl1, sub1) (pl2, sub2)
      else Gutil.alphabetic_order p1 p2

let get_ip_list (snl : (string * Driver.iper list) list) =
  List.map snd snl |> List.flatten |> List.sort_uniq compare

(* TODO clean-up pi (place) and qi (suburb??) *)

(** print the number of items in ip_list and a call to m=L for them **)
let print_ip_list conf places opt link_to_ind ipl =
  let len = List.length ipl in
  if len > Place.max_rlm_nbr conf && link_to_ind then
    Output.printf conf "(%d)" len
  else
    let places = (Mutil.encode places :> string) in
    let head =
      Printf.sprintf "&nbsp;(<a href=\"%sm=L&data=place%s&k=%s&nb=%d&p0=%s"
        (commd conf :> string)
        opt places len places
    in
    let body =
      let rec loop i acc = function
        | [] -> acc
        | ip :: ipl ->
            loop (i + 1)
              (Printf.sprintf "&i%d=%s" i (Driver.Iper.to_string ip) ^ acc)
              ipl
      in
      loop 0 "" ipl
    in
    let tail =
      Printf.sprintf "\" title=\"%s\">%d</a>)"
        (Utf8.capitalize (transl conf "summary book ascendants"))
        (List.length ipl)
    in
    Output.print_sstring conf (head ^ body ^ tail)

(** print a call to m=PS with a new k value *)
let pps_call conf opt long keep k places =
  Printf.sprintf "<a href=\"%sm=PS%s&display=%s&keep=%s&k=%s\">%s</a>"
    (commd conf :> string)
    opt
    (if long then "long" else "short")
    (string_of_int keep) k
    (String.concat ", " places)

(* conserve only keep elements of pll *)
let strip_pl keep pll =
  if List.length pll <= keep then pll
  else
    let rec loop acc i pll =
      match pll with
      | [] -> List.rev acc
      | _ when i > keep -> List.rev acc
      | pl :: pll -> loop (pl :: acc) (i + 1) pll
    in
    loop [] 1 pll

(* in the order from the last term ([o=r]), a level of places is one interval
   of the book of places *)
let dict_link conf base =
  if not (conf.wizard && Driver.dict_has base Geneweb_db.Dict.Place) then
    fun ~leaf:_ _ -> ""
  else
    let inverted = Place.places_inverted conf in
    let rev =
      (not inverted) && Driver.dict_has base Geneweb_db.Dict.Place_last
    in
    let book =
      Utf8.capitalize_fst
        (Printf.sprintf
           (ftransl conf "book of %s")
           (transl_nth conf "place/places" 1))
    in
    fun ~leaf pl ->
      let s =
        if pl = [] then None
        else if inverted || rev then Some (String.concat ", " pl)
        else if leaf then Some (Place.places_to_string false pl)
        else None
      in
      match s with
      | None -> ""
      | Some s ->
          let title =
            (Util.escape_html (book ^ transl conf ":" ^ " “" ^ s ^ "”")
              :> string)
          in
          Printf.sprintf
            "<a href=\"%sm=MOD_DATA&data=place%s&s=%s\" title=\"%s\" \
             aria-label=\"%s\"><i class=\"fa fa-wand-magic-sparkles fa-fw \
             ms-1\" aria-hidden=\"true\"></i></a>"
            (commd conf :> string)
            (if rev then "&o=r" else "")
            (Mutil.encode s :> string)
            title title

(* the group [label] added to the place searched: each part must match a
   term ({!Place.find_in}), so the search is kept *)
let drill_k conf label =
  match p_getenv conf.env "k" with
  | Some k when String.trim k <> "" ->
      let parts s =
        List.filter_map
          (fun p ->
            let p = String.trim p in
            if p = "" then None else Some p)
          (String.split_on_char ',' s)
      in
      let l =
        List.fold_left
          (fun acc p ->
            if List.exists (fun q -> Name.lower q = Name.lower p) acc then acc
            else p :: acc)
          []
          (List.rev_append (List.rev (parts k)) (parts label))
      in
      String.concat ", " (List.rev l)
  | Some _ | None -> label

(* down to the term found by [k]: "Châteaumeillant, Cher", not "Cher" *)
let short_depth conf keep =
  match p_getenv conf.env "k" with
  | Some k when String.trim k <> "" ->
      fun pl -> max keep (Place.match_depth conf pl k)
  | Some _ | None -> fun _ -> keep

(* [rows]: the rows of the page, in their order, with their number of uses;
   [persons r]: the persons of the row [r] when they were read. *)
let print_html_places_surnames_short conf ~rows ~persons =
  let keep = match p_getint conf.env "keep" with Some t -> t | None -> 1 in
  let opt = get_opt conf in
  let max_rlm = Place.max_rlm_nbr conf in
  (* a row read without any person for the events chosen is not shown *)
  let rows = List.filter (fun (pl, _) -> persons pl <> Some []) rows in
  Mutil.list_iter_first
    (fun first (pl, count) ->
      if not first then Output.print_sstring conf ", ";
      let str = Place.places_to_string false pl in
      Output.printf conf
        "<a href=\"%sm=PS%s&display=short&keep=%d&k=%s\">%s</a>"
        (commd conf :> string)
        opt (keep + 1)
        (Mutil.encode (drill_k conf str) :> string)
        str;
      match persons pl with
      | Some ipl when List.length ipl < max_rlm ->
          let str2 = (Mutil.encode str :> string) in
          Output.printf conf "&nbsp;(<a href=\"%sm=L&data=place%s&k=%s&nb=%d"
            (commd conf :> string)
            opt str2 (List.length ipl);
          List.iteri
            (fun i ip ->
              Output.printf conf "&i%d=%s&p%d=%s" i (Driver.Iper.to_string ip) i
                str2)
            ipl;
          Output.printf conf "\" title=\"%s\">%d</a>)"
            (Utf8.capitalize (transl conf "summary book ascendants"))
            (List.length ipl)
      | Some _ | None -> Output.printf conf "&nbsp;(%d)" count)
    rows;
  Output.print_sstring conf "<p>"

let print_html_places_surnames_long conf base link_to_ind ~dict_link ~rank
    (arry : ((string list * string) * (string * Driver.iper list) list) array) =
  (* (sub_places_list * suburb) * (surname * ip_list) list *)
  let k =
    (Mutil.encode (match p_getenv conf.env "k" with Some s -> s | _ -> "")
      :> string)
  in
  let keep = match p_getint conf.env "keep" with Some t -> t | None -> 1 in
  let a_sort = p_getenv conf.env "a_sort" = Some "on" in
  let f_sort = p_getenv conf.env "f_sort" = Some "on" in
  let up = p_getenv conf.env "up" = Some "on" in
  let opt = get_opt conf in
  Array.sort
    (fun (k1, _) (k2, _) ->
      if a_sort then sort_place_utf8 k2 k1 else sort_place_utf8 k1 k2)
    arry;
  (* the places in the order of the rows of the page *)
  let l =
    List.stable_sort
      (fun ((p1, _), _) ((p2, _), _) -> compare (rank p1) (rank p2))
      (Array.to_list arry)
  in
  let print_sn (sn, ips) (pl, _sub) =
    (* Warn : do same sort_uniq in short mode *)
    let ips = List.sort_uniq compare ips in
    (* child-first order (like short mode), so the place key matches the
       per-person *_place_norm values compared by the m=L list markers *)
    let places = Place.places_to_string false pl in
    if link_to_ind then (
      match ips with
      | [ ip ] ->
          Output.printf conf "<a href=\"%s" (commd conf :> string);
          Output.print_string conf (acces conf base @@ pget conf base @@ ip);
          Output.printf conf "\" title=\"%s\">%s</a>"
            (Driver.sou base (Driver.get_first_name (Driver.poi base ip)))
            sn
      | _ ->
          Output.printf conf "<a href=\"%s" (commd conf :> string);
          Output.printf conf "m=N&v=%s" (sn :> string);
          Output.printf conf "\">%s</a>" sn)
    else Output.printf conf "%s" (sn :> string);
    print_ip_list conf places opt link_to_ind ips
  in
  let print_sn_list (pl, sub) (snl : (string * Driver.iper list) list) =
    Output.printf conf "<li>%s\n" (if sub <> "" then sub else "");
    let snl =
      (* sort surname list according to a_sort, f_sort *)
      if f_sort then
        List.sort
          (fun (_, ipl1) (_, ipl2) ->
            if up then List.length ipl1 - List.length ipl2
            else List.length ipl2 - List.length ipl1)
          snl
      else
        List.sort
          (fun (p1, _) (p2, _) ->
            if a_sort then Gutil.alphabetic_order p2 p1
            else Gutil.alphabetic_order p1 p2)
          snl
    in
    Mutil.list_iter_first
      (fun first x ->
        if not first then Output.printf conf ",\n";
        print_sn x (pl, sub))
      snl;
    Output.printf conf "\n";
    Output.print_sstring conf "</li>\n"
  in

  (* number of leading terms shared by two places *)
  let rec common l1 l2 =
    match (l1, l2) with
    | x1 :: l1, x2 :: l2 when x1 = x2 -> 1 + common l1 l2
    | _ -> 0
  in
  let rec loop prev = function
    | ((pl, sub), snl) :: l ->
        (* close the levels of [prev] not shared with [pl], open those of [pl] *)
        let c = common prev pl in
        List.iteri
          (fun i _ -> if i >= c then Output.print_sstring conf "</ul></li>\n")
          prev;
        let n = List.length pl in
        List.iteri
          (fun i x ->
            if i >= c then
              Output.printf conf "<li>%s%s<ul>\n"
                (pps_call conf opt true keep k [ x ])
                (dict_link
                   ~leaf:(i = n - 1)
                   (List.filteri (fun j _ -> j <= i) pl)))
          pl;
        print_sn_list (pl, sub) snl;
        loop pl l
    | [] -> List.iter (fun _ -> Output.print_sstring conf "</ul></li>\n") prev
  in
  Output.print_sstring conf "<ul>\n";
  loop [] l;
  Output.print_sstring conf "</ul>\n"

let page_size_key = "places_page_size"

(* a place with its suburbs in the long display, a group of places in the
   short one *)
let row_key ~long depth ((pl, _sub) : string list * string) =
  if long then pl else strip_pl (depth pl) pl

let sort_rows conf (rows : (string list * int) list) =
  let a_sort = p_getenv conf.env "a_sort" = Some "on" in
  let f_sort = p_getenv conf.env "f_sort" = Some "on" in
  let up = p_getenv conf.env "up" = Some "on" in
  let alpha r1 r2 = sort_place_utf8 (r1, "") (r2, "") in
  List.sort
    (fun (r1, w1) (r2, w2) ->
      if f_sort then
        let c = if up then compare w1 w2 else compare w2 w1 in
        if c <> 0 then c else alpha r1 r2
      else if a_sort then alpha r2 r1
      else alpha r1 r2)
    rows

(* the number of uses of a row counts every event and record of the index,
   whatever the events chosen and the access rights *)
let index_rows base ~long depth fold filter =
  let rows : (string list, int ref) Hashtbl.t = Hashtbl.create 2048 in
  let row_of : (Driver.istr, string list) Hashtbl.t = Hashtbl.create 2048 in
  List.iter
    (fun (istr, count) ->
      let s = Driver.sou base istr in
      if s <> "" then
        let key = fold s in
        if filter key then (
          let r = row_key ~long depth key in
          Hashtbl.replace row_of istr r;
          match Hashtbl.find_opt rows r with
          | Some w -> w := !w + count
          | None -> Hashtbl.replace rows r (ref count)))
    (Driver.dict_entries_count base Geneweb_db.Dict.Place "");
  (Hashtbl.fold (fun r w acc -> (r, !w) :: acc) rows [], row_of)

let print_all_places_surnames_aux conf base ~add_birth ~add_baptism ~add_death
    ~add_burial ~add_marriage filter =
  let inverted = Place.places_inverted conf in
  let long = p_getenv conf.env "display" = Some "long" in
  let keep = match p_getint conf.env "keep" with Some t -> t | None -> 1 in
  let fold = Place.fold_place_long inverted in
  let depth = short_depth conf keep in
  let get_all ?only () =
    Place.get_all ?only conf base ~add_birth ~add_baptism ~add_death ~add_burial
      ~add_marriage ([], "") [] fold filter
      (fun prev p ->
        (* add one ip to a list flagged by surname *)
        let value = (Driver.get_surname p, Driver.get_iper p) in
        match prev with Some l -> value :: l | None -> [ value ])
      (fun v ->
        let v = List.sort (fun (a, _) (b, _) -> compare a b) v in
        let rec loop acc l =
          match (l, acc) with
          | [], _ -> acc
          | (sn, iper) :: tl_list, (sn', iper_list) :: tl_acc
            when Driver.sou base sn = sn' ->
              loop ((sn', iper :: iper_list) :: tl_acc) tl_list
          | (sn, iper) :: tl_list, _ ->
              loop ((Driver.sou base sn, [ iper ]) :: acc) tl_list
        in
        loop [] v)
  in
  let k = p_getenv conf.env "k" in
  let go = p_getenv conf.env "go" = Some "on" in
  let chosen = go || match k with Some k -> k <> "" | None -> false in
  (* every row on one page (n=all) only for wizards: on the whole list, it
     reads the whole base *)
  let offer_all = conf.wizard in
  let page rows =
    let rows = sort_rows conf rows in
    let total = List.length rows in
    let sl = ListBar.slice ~gwf_key:page_size_key ~offer_all conf total in
    (total, sl, ListBar.take sl rows)
  in
  let set rows =
    let h = Hashtbl.create 256 in
    List.iter (fun (r, _) -> Hashtbl.replace h r ()) rows;
    h
  in
  let total, sl, rows, read, arry =
    if
      (not chosen)
      || not
           (add_birth || add_baptism || add_death || add_burial || add_marriage)
    then (0, (1, 0), [], (fun _ -> false), [||])
    else if Driver.dict_has base Geneweb_db.Dict.Place then
      let all_rows, row_of = index_rows base ~long depth fold filter in
      let total, sl, rows = page all_rows in
      (* [only]: the persons are read for the rows of the page, in the short
         display for those used less than max_rlm_nbr times, linked to m=L *)
      let read =
        set
          (if long then rows
           else
             let max_rlm = Place.max_rlm_nbr conf in
             List.filter (fun (_, w) -> w < max_rlm) rows)
      in
      let only istr =
        match Hashtbl.find_opt row_of istr with
        | Some r -> Hashtbl.mem read r
        | None -> false
      in
      (total, sl, rows, Hashtbl.mem read, get_all ~only ())
    else
      let arry = get_all () in
      let weights : (string list, int ref) Hashtbl.t = Hashtbl.create 2048 in
      Array.iter
        (fun (key, snl) ->
          let n = List.fold_left (fun n (_, l) -> n + List.length l) 0 snl in
          let r = row_key ~long depth key in
          match Hashtbl.find_opt weights r with
          | Some w -> w := !w + n
          | None -> Hashtbl.replace weights r (ref n))
        arry;
      let total, sl, rows =
        page (Hashtbl.fold (fun r w acc -> (r, !w) :: acc) weights [])
      in
      let page = set rows in
      let arry =
        Array.of_list
          (List.filter
             (fun (key, _) -> Hashtbl.mem page (row_key ~long depth key))
             (Array.to_list arry))
      in
      (total, sl, rows, (fun _ -> true), arry)
  in
  let title _ =
    Output.printf conf "%s / %s"
      (Utf8.capitalize (transl_nth conf "place/places" 0))
      (Utf8.capitalize (transl_nth conf "surname/surnames" 0))
  in
  let opt = get_opt conf in
  Hutil.header conf title;
  let ifun =
    Templ.
      {
        eval_var = (fun _ -> raise Not_found);
        eval_transl = (fun _ -> Templ.eval_transl conf);
        eval_predefined_apply = (fun _ -> raise Not_found);
        get_vother;
        set_vother;
        print_foreach = (fun _ -> raise Not_found);
      }
  in
  Templ.output conf ifun Templ.Env.empty
    (Driver.empty_person base Driver.Iper.dummy)
    "buttons_places";
  if conf.wizard && not (Driver.dict_has base Geneweb_db.Dict.Place) then
    Output.printf conf
      "<div class=\"alert alert-warning py-2 mt-2\">%s %s</div>\n"
      (Utf8.capitalize_fst (transl conf "places: no index"))
      (Printf.sprintf
         (ftransl conf "places: no index, reindex %s")
         ("<kbd>gwc -reindex "
         ^ (Util.escape_html conf.bname :> string)
         ^ "</kbd>"));
  let link_to_ind =
    match List.assoc_opt "place_surname_link_to_ind" conf.base_env with
    | Some "yes" -> true
    | _ -> false
  in
  let max_rlm = p_getenv conf.env "max_rlm_nbr" in
  (* the page without [n] and [from], in [display] *)
  let href display =
    Printf.sprintf "%sm=PS%s&display=%s&keep=%d%s%s%s"
      (commd conf :> string)
      opt display keep
      (match k with
      | Some k when k <> "" -> "&k=" ^ (Mutil.encode k :> string)
      | Some _ | None -> "")
      (if go then "&go=on" else "")
      (match max_rlm with
      | Some m -> "&max_rlm_nbr=" ^ (Mutil.encode m :> string)
      | None -> "")
  in
  let hidden () =
    let h n v = Util.hidden_input_s conf n v in
    h "m" "PS";
    h "display" (if long then "long" else "short");
    h "keep" (string_of_int keep);
    List.iter
      (fun n -> if p_getenv conf.env n = Some "on" then h n "on")
      opt_names;
    (match k with Some k when k <> "" -> h "k" k | Some _ | None -> ());
    if go then h "go" "on";
    Option.iter (h "max_rlm_nbr") max_rlm
  in
  if chosen then (
    Output.printf conf "<p>\n<a href=\"%s&n=%s\">%s</a>\n"
      (href (if long then "short" else "long"))
      (ListBar.n_param ~gwf_key:page_size_key ~offer_all conf)
      (Utf8.capitalize
         (transl conf (if long then "short display" else "long display")));
    ListBar.print_list_bar ~gwf_key:page_size_key ~begins:false ~offer_all conf
      ~href:(href (if long then "long" else "short"))
      ~hidden
      (Some (total, sl)));
  if long then (
    if arry <> [||] then
      let rank =
        let h = Hashtbl.create 256 in
        List.iteri (fun i (r, _) -> Hashtbl.replace h r i) rows;
        fun r -> Option.value ~default:max_int (Hashtbl.find_opt h r)
      in
      print_html_places_surnames_long conf base link_to_ind
        ~dict_link:(dict_link conf base) ~rank arry)
  else if rows <> [] then (
    let persons = Hashtbl.create 256 in
    Array.iter
      (fun (key, snl) ->
        let r = row_key ~long:false depth key in
        Hashtbl.replace persons r
          (List.rev_append (get_ip_list snl)
             (Option.value ~default:[] (Hashtbl.find_opt persons r))))
      arry;
    print_html_places_surnames_short conf ~rows ~persons:(fun r ->
        if read r then
          Some
            (List.sort_uniq compare
               (Option.value ~default:[] (Hashtbl.find_opt persons r)))
        else None));
  Hutil.trailer conf

let print_all_places_surnames conf base =
  let add_marriage = p_getenv conf.env "ma" = Some "on" in
  let add_birth = p_getenv conf.env "bi" = Some "on" in
  let add_baptism = p_getenv conf.env "ba" = Some "on" in
  let add_death = p_getenv conf.env "de" = Some "on" in
  let add_burial = p_getenv conf.env "bu" = Some "on" in
  let filter =
    match p_getenv conf.env "k" with
    | Some ini when ini <> "" -> fun (x, _) -> Place.find_in conf x ini
    | Some _ | None -> fun _ -> true
  in
  print_all_places_surnames_aux conf base ~add_birth ~add_baptism ~add_death
    ~add_burial ~add_marriage filter
