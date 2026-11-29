(* Copyright (c) 1998-2007 INRIA *)

open Config
open Util
module Driver = Geneweb_db.Driver
module Gutil = Geneweb_db.Gutil

type 'a env = Vother of 'a

let get_vother = function Vother x -> Some x
let set_vother x = Vother x

let get_opt conf =
  let to_url_param s =
    if p_getenv conf.env s = Some "on" then Printf.sprintf "&%s=on" s else ""
  in
  let l =
    List.map to_url_param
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
  in
  String.concat "" l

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

(* For wizards, a link from a place of the long display of m=PS to the
   book of places (m=MOD_DATA), at the entries starting with it: [dict_link
   pl] for the place or the level [pl] (its terms, country first). None in
   the short display, where it would be too intrusive. The book
   is read from the last term ("France, Manche, Granville", [o=r]), so that
   a group of places is one interval of it; a base recording its places
   country first ([places_inverted]) is read in the alphabetic order. An
   index without the order from the last term only links whole places
   ([~leaf:true]), the book listing them as written. No link without index:
   the book needs it. *)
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
          Printf.sprintf
            "<a href=\"%sm=MOD_DATA&data=place%s&s=%s\" title=\"%s%s “%s”\"><i \
             class=\"fa fa-wand-magic-sparkles fa-fw ms-1\" \
             aria-hidden=\"true\"></i></a>"
            (commd conf :> string)
            (if rev then "&o=r" else "")
            (Mutil.encode s :> string)
            (Util.escape_html book :> string)
            (transl conf ":")
            (Util.escape_html s :> string)

(* The [k] of a link from a group [label] of the short display to its
   details: the group added to the place searched, so that the search is
   kept ("Chateaumeillant" found in "Chateaumeillant, Cher" leads to
   "Chateaumeillant, Cher", not to every place of the Cher). With several
   comma-separated parts, each must match a term of the place
   ({!Place.find_in}); a part already there is not repeated. *)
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
            else acc @ [ p ])
          []
          (parts k @ parts label)
      in
      String.concat ", " l
  | Some _ | None -> label

(* The number of terms of a place in a group of the short display: [keep],
   or more, down to the term found by the place searched [k]
   ("Châteaumeillant" searched in any term shows "Châteaumeillant, Cher",
   not "Cher"). *)
let short_depth conf keep =
  match p_getenv conf.env "k" with
  | Some k when String.trim k <> "" ->
      fun pl -> max keep (Place.match_depth conf pl k)
  | Some _ | None -> fun _ -> keep

let print_html_places_surnames_short conf _base _link_to_ind
    (arry : ((string list * string) * (string * Driver.iper list) list) array) =
  (* (sub_places_list * suburb) * (surname * ip_list) list *)
  let long = p_getenv conf.env "display" = Some "long" in
  let keep = match p_getint conf.env "keep" with Some t -> t | None -> 1 in
  let a_sort = p_getenv conf.env "a_sort" = Some "on" in
  let f_sort = p_getenv conf.env "f_sort" = Some "on" in
  let up = p_getenv conf.env "up" = Some "on" in
  let opt = get_opt conf in
  let depth = short_depth conf keep in
  Array.sort (fun (k1, _) (k2, _) -> sort_place_utf8 k1 k2) arry;
  let l = Array.to_list arry in
  (* build new list of (places, ipl) *)
  (* accumulate snl according to keep *)
  let new_l =
    let rec loop prev_pl acc_snl acc_l = function
      | ((pl, _sub), snl) :: l when prev_pl = strip_pl (depth pl) pl ->
          loop (strip_pl (depth pl) pl) (get_ip_list snl :: acc_snl) acc_l l
      | ((pl, _sub), snl) :: l when acc_snl <> [] ->
          let acc_snl = List.sort_uniq compare (List.flatten acc_snl) in
          loop
            (strip_pl (depth pl) pl)
            [ get_ip_list snl ]
            ((prev_pl, acc_snl) :: acc_l)
            l
      | ((pl, _sub), snl) :: l ->
          loop (strip_pl (depth pl) pl) [ get_ip_list snl ] acc_l l
      | [] ->
          let acc_snl = List.sort_uniq compare (List.flatten acc_snl) in
          (prev_pl, acc_snl) :: acc_l
    in
    loop [] [] [] l
  in
  (* sort *)
  let new_l =
    if a_sort then
      List.sort
        (fun (pl1, _) (pl2, _) -> sort_place_utf8 (pl1, "") (pl2, ""))
        new_l
    else
      List.sort
        (fun (pl1, _) (pl2, _) -> sort_place_utf8 (pl2, "") (pl1, ""))
        new_l
  in
  let new_l =
    if f_sort then
      List.sort
        (fun (_, ipl1) (_, ipl2) ->
          if up then List.length ipl1 - List.length ipl2
          else List.length ipl2 - List.length ipl1)
        new_l
    else new_l
  in
  (* accumulate snl entries with same pl value *)
  let new_l =
    let rec loop prev acc_snl acc_l new_l =
      match (new_l, prev) with
      | (pl, snl) :: l, prev when prev = strip_pl (depth pl) pl ->
          loop pl ((pl, snl) :: acc_snl) acc_l l
      | (pl, snl) :: l, prev when prev <> strip_pl (depth pl) pl ->
          loop pl
            [ (pl, snl) ]
            (if acc_snl <> [] then acc_snl :: acc_l else acc_l)
            l
      | (pl, snl) :: l, _ -> loop pl [] ([ (pl, snl) ] :: acc_l) l
      | [], _ -> if acc_snl <> [] then acc_snl :: acc_l else acc_l
    in
    loop [ "" ] [] [] new_l
  in
  let print_one_entry l =
    let len = List.fold_left (fun acc (_, ipl) -> acc + List.length ipl) 0 l in
    let rec loop0 l =
      match l with
      | [] -> ()
      | (pl, ipl) :: l ->
          let str = Place.places_to_string false pl in
          let str2 = (Mutil.encode str :> string) in
          Output.printf conf
            "<a href=\"%sm=PS%s&display=%s&keep=%s&k=%s\">%s</a>"
            (commd conf :> string)
            opt
            (if long then "long" else "short")
            (string_of_int (keep + 1))
            (Mutil.encode (drill_k conf str) :> string)
            str;
          if len < Place.max_rlm_nbr conf then (
            Output.printf conf "&nbsp;(<a href=\"%sm=L&data=place%s&k=%s&nb=%d"
              (commd conf :> string)
              opt str2 len;
            let rec loop1 i = function
              | [] -> ()
              | (pl, ipl) :: l ->
                  let rec loop2 i = function
                    | [] -> loop1 i l
                    | ip :: ipl ->
                        Output.printf conf "&i%d=%s&p%d=%s" i
                          (Driver.Iper.to_string ip) i
                          (Mutil.encode (Place.places_to_string false pl)
                            :> string);
                        loop2 (i + 1) ipl
                  in
                  loop2 i ipl
            in
            loop1 0 ((pl, ipl) :: l);
            Output.printf conf "\" title=\"%s\">%d</a>)"
              (Utf8.capitalize (transl conf "summary book ascendants"))
              len)
          else Output.printf conf "&nbsp;(%d)" len;
          loop0 l
    in
    loop0 l
  in
  let rec loop first = function
    | l1 :: l ->
        Output.print_sstring conf (if first then "" else ", ");
        print_one_entry l1;
        loop false l
    | [] -> ()
  in
  loop true new_l;
  Output.print_sstring conf "<p>"

let print_html_places_surnames_long conf base link_to_ind ~dict_link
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
  Array.sort (fun (k1, _) (k2, _) -> sort_place_utf8 k1 k2) arry;
  let l = Array.to_list arry in
  (* sort global list according to a_sort, f_sort *)
  let l =
    if f_sort then
      List.sort
        (fun (_, ipl1) (_, ipl2) ->
          if up then List.length ipl1 - List.length ipl2
          else List.length ipl2 - List.length ipl1)
        l
    else if a_sort then
      List.sort (fun (p1, _) (p2, _) -> sort_place_utf8 p2 p1) l
    else l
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
        (* close the levels of [prev] not shared with [pl], open those of
           [pl]: each level is linked to the book of places with the terms
           above it *)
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

(* ---- pages of m=PS ---- *)

let page_size_key = "places_page_size"

(* A row of m=PS: a place with its suburbs in the long display, the group of
   its first terms (country first) in the short one: [depth pl] terms, see
   {!short_depth}. *)
let row_key ~long depth ((pl, _sub) : string list * string) =
  if long then pl else strip_pl (depth pl) pl

(* The rows in the order of the display ([a_sort]: reversed), or by their
   number of uses ([f_sort], fewest first with [up]). *)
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

(* The rows of the places of the index of the dictionaries kept by [filter],
   each with its number of uses ({!Driver.dict_count}: every event and
   record, without reading them), and the row of each place string. *)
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
          | None -> Hashtbl.add rows r (ref count)))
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
  let page rows =
    let rows = sort_rows conf rows in
    let total = List.length rows in
    let sl = ListBar.slice ~gwf_key:page_size_key ~offer_all:true conf total in
    let page = Hashtbl.create 256 in
    List.iter (fun (r, _) -> Hashtbl.replace page r ()) (ListBar.take sl rows);
    (total, sl, page)
  in
  (* The places come from the index of the dictionaries, in rows; only the
     persons and families of the places of the page are read. On a base of
     an earlier format, without index, every place is read, then a page of
     them kept. The page opens empty, without reading anything: the places
     are listed once the user has chosen them: a place ([k]) or all of
     them ([go=on]). *)
  let k = p_getenv conf.env "k" in
  let go = p_getenv conf.env "go" = Some "on" in
  let chosen = go || match k with Some k -> k <> "" | None -> false in
  let total, sl, arry =
    if not chosen then (0, (1, 0), [||])
    else if
      not (add_birth || add_baptism || add_death || add_burial || add_marriage)
    then (0, (1, 0), [||])
    else if Driver.dict_has base Geneweb_db.Dict.Place then
      let rows, row_of = index_rows base ~long depth fold filter in
      let total, sl, page = page rows in
      let only istr =
        match Hashtbl.find_opt row_of istr with
        | Some r -> Hashtbl.mem page r
        | None -> false
      in
      (total, sl, get_all ~only ())
    else
      let arry = get_all () in
      let weights : (string list, int ref) Hashtbl.t = Hashtbl.create 2048 in
      Array.iter
        (fun (key, snl) ->
          let n = List.fold_left (fun n (_, l) -> n + List.length l) 0 snl in
          let r = row_key ~long depth key in
          match Hashtbl.find_opt weights r with
          | Some w -> w := !w + n
          | None -> Hashtbl.add weights r (ref n))
        arry;
      let total, sl, page =
        page (Hashtbl.fold (fun r w acc -> (r, !w) :: acc) weights [])
      in
      let arry =
        Array.of_list
          (List.filter
             (fun (key, _) -> Hashtbl.mem page (row_key ~long depth key))
             (Array.to_list arry))
      in
      (total, sl, arry)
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
  (* without index, every person and family is read *)
  if not (Driver.dict_has base Geneweb_db.Dict.Place) then (
    Output.printf conf "<div class=\"alert alert-warning py-2 mt-2\">%s"
      (Utf8.capitalize_fst (transl conf "places: no index"));
    if conf.wizard then
      Output.printf conf " %s"
        (Printf.sprintf
           (ftransl conf "places: no index, reindex %s")
           (Util.escape_html conf.bname :> string));
    Output.print_sstring conf "</div>\n");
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
      ];
    (match k with Some k when k <> "" -> h "k" k | Some _ | None -> ());
    if go then h "go" "on";
    Option.iter (h "max_rlm_nbr") max_rlm
  in
  (* the place is chosen by the field [k] of the form above: no field
     "starting with" in the bar; an empty page has no bar *)
  if chosen then (
    (* the other display keeps [n], from the first row *)
    Output.printf conf "<p>\n<a href=\"%s&n=%s\">%s</a>\n"
      (href (if long then "short" else "long"))
      (ListBar.n_param ~gwf_key:page_size_key ~offer_all:true conf)
      (Utf8.capitalize
         (transl conf (if long then "short display" else "long display")));
    ListBar.print_list_bar ~gwf_key:page_size_key ~begins:false ~offer_all:true
      conf
      ~href:(href (if long then "long" else "short"))
      ~hidden
      (Some (total, sl)));
  (if arry <> [||] then
     let dict_link = dict_link conf base in
     if long then
       print_html_places_surnames_long conf base link_to_ind ~dict_link arry
     else print_html_places_surnames_short conf base link_to_ind arry);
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
