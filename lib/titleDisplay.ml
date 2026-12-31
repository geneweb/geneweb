open Config
open Def
open Util
open Title
module Driver = Geneweb_db.Driver
module Gutil = Geneweb_db.Gutil

let sort_by_key cmp key l =
  let l = List.rev_map (fun x -> (x, key x)) l in
  let l = List.sort (fun (_, k1) (_, k2) -> cmp k2 k1) l in
  List.rev_map fst l

let sort_uniq_by_key cmp key l =
  let l = List.rev_map (fun x -> (x, key x)) l in
  let l = List.sort_uniq (fun (_, k1) (_, k2) -> cmp k2 k1) l in
  List.rev_map fst l

let my_alphabetic n1 n2 = compare (Name.lower n1) (Name.lower n2)

let string_cnt_list_uniq l =
  List.fold_left
    (fun acc (e, c) ->
      match acc with
      | (x, m, d) :: tl when my_alphabetic e x = 0 ->
          (if c > m then (e, c, c + d) else (x, m, c + d)) :: tl
      | _ -> (e, c, c) :: acc)
    [] l
  |> List.rev_map (fun (x, _, d) -> (x, d))

let compare_titles2 (t1, _) (t2, _) = my_alphabetic t1 t2

let give_access_someone conf base (x, t) list =
  let t_date_start = Date.cdate_to_dmy_opt t.t_date_start in
  let t_date_end = Date.cdate_to_dmy_opt t.t_date_end in
  let has_dates =
    match (t_date_start, t_date_end) with
    | Some _d, _ | _, Some _d -> true
    | _ -> false
  in
  (if has_dates then
     match t_date_start with
     | None -> ()
     | Some d -> Output.print_sstring conf (string_of_int d.year));
  (match t_date_end with
  | None -> ()
  | Some d ->
      Output.print_sstring conf "–";
      Output.print_sstring conf (string_of_int d.year));
  if has_dates then Output.print_sstring conf (transl conf ":");
  Output.print_sstring conf " ";
  if List.mem x list then Output.print_sstring conf "<em>"
  else
    Output.print_string conf
      ({|<a href="|} ^<^ commd conf ^^^ acces conf base x ^>^ {|" id="i|}
      ^ Driver.Iper.to_string (Driver.get_iper x)
      ^ {|">|});
  (match (t.t_name, Driver.get_public_name x, Driver.get_qualifiers x) with
  | Tmain, pn, nn :: _ when Driver.sou base pn <> "" ->
      Output.print_string conf (escape_html @@ Driver.sou base pn);
      Output.print_sstring conf " <em>";
      Output.print_string conf (escape_html @@ Driver.sou base nn);
      Output.print_sstring conf "</em> ";
      Output.print_string conf (escape_html @@ Driver.p_surname base x)
  | Tmain, pn, [] when Driver.sou base pn <> "" ->
      Output.print_string conf (escape_html @@ Driver.sou base pn);
      Output.print_sstring conf " ";
      Output.print_string conf (escape_html @@ Driver.p_surname base x)
  | Tname n, _, nn :: _ ->
      Output.print_string conf (escape_html @@ Driver.sou base n);
      Output.print_sstring conf " <em>";
      Output.print_string conf (escape_html @@ Driver.sou base nn);
      Output.print_sstring conf "</em> ";
      Output.print_string conf (escape_html @@ Driver.p_surname base x)
  | Tname n, _, [] ->
      Output.print_string conf (escape_html @@ Driver.sou base n);
      Output.print_sstring conf " ";
      Output.print_string conf (escape_html @@ Driver.p_surname base x)
  | _ -> Output.print_string conf (gen_person_text conf base x));
  Output.print_string conf (DateDisplay.short_dates_text conf base x);
  if t.t_nth <> 0 then (
    Output.print_sstring conf " (";
    Output.print_sstring conf
      (if t.t_nth >= 100 then string_of_int t.t_nth
       else transl_nth conf "nth" t.t_nth);
    Output.print_sstring conf ")");
  if List.mem x list then Output.print_sstring conf "</em>"
  else Output.print_sstring conf "</a>"

let give_access_title_aux conf xhref content =
  Output.print_sstring conf {|<a href="|};
  Output.print_string conf (commd conf);
  Output.print_sstring conf "m=TT&sm=S";
  Output.print_string conf xhref;
  Output.print_sstring conf {|">|};
  Output.print_string conf content;
  Output.print_sstring conf "</a>"

let give_access_title conf t p =
  give_access_title_aux conf
    ("&t=" ^<^ Mutil.encode t ^^^ "&p=" ^<^ Mutil.encode p)
    (escape_html t)

let give_access_all_titles conf t absolute =
  give_access_title_aux conf
    ("&t=" ^<^ Mutil.encode t ^>^ if absolute then "&a=A" else "")
    (escape_html t)

let give_access_all_places conf t =
  give_access_title_aux conf
    ("&p=" ^<^ Mutil.encode t)
    ("... " ^<^ escape_html t)

let propose_tree_for_list list conf =
  let list, _ =
    List.fold_left
      (fun (list, n) (p, _) ->
        let list = if List.mem_assq p list then list else (p, n) :: list in
        (list, n + 1))
      ([], 1) list
  in
  match List.rev list with
  | _ :: _ :: _ as list ->
      Output.print_sstring conf {|<p><a class="ms-3" href="|};
      Output.print_string conf (commd conf);
      Output.print_sstring conf {|m=RLM|};
      ignore
      @@ List.fold_left
           (fun i (p, n) ->
             Output.print_sstring conf "&i";
             Output.print_sstring conf (string_of_int i);
             Output.print_sstring conf "=";
             Output.print_sstring conf
               (Driver.Iper.to_string @@ Driver.get_iper p);
             Output.print_sstring conf "&t";
             Output.print_sstring conf (string_of_int i);
             Output.print_sstring conf "=";
             Output.print_sstring conf (string_of_int n);
             i + 1)
           1 list;
      Output.print_sstring conf {|&lim=6">|};
      Output.print_sstring conf (Utf8.capitalize_fst (transl conf "tree"));
      Output.print_sstring conf {|</a></p>|}
  | _ -> ()

let print_title_place_list conf base t p t_equiv list =
  let absolute = p_getenv conf.env "a" = Some "A" in
  let title h =
    if h || absolute then (
      Output.print_string conf (escape_html t);
      if p <> "" then (
        Output.print_sstring conf " ";
        Output.print_string conf (escape_html p)))
    else
      Mutil.list_iter_first
        (fun first t ->
          if not first then Output.print_sstring conf ", ";
          give_access_title_aux conf
            ("&a=A&t=" ^<^ Mutil.encode t)
            (escape_html t);
          if p <> "" then (
            Output.print_sstring conf " ";
            give_access_title_aux conf
              ("&a=A&p=" ^<^ Mutil.encode p)
              (escape_html p)))
        t_equiv
  in
  Hutil.header ~fluid:(wide_list list) ~h1_class:"ms-3" conf title;
  Output.printf conf "<ul%s>" (columns_attrs ~wide:true list);
  ignore
  @@ List.fold_left
       (fun list x ->
         Output.print_sstring conf "<li>";
         give_access_someone conf base x list;
         Output.print_sstring conf "</li>";
         fst x :: list)
       [] list;
  Output.print_sstring conf "</ul>";
  propose_tree_for_list list conf;
  Hutil.trailer conf

let print_all_with_place_list conf base p list =
  let title _ =
    Output.print_sstring conf "... ";
    Output.print_string conf (escape_html p)
  in
  Hutil.header ~fluid:(wide_list list) ~h1_class:"ms-3" conf title;
  Output.printf conf "<ul%s>" (columns_attrs ~wide:true list);
  List.iter
    (fun ((_, t) as x) ->
      Output.print_sstring conf "<li>";
      give_access_someone conf base x [];
      Output.print_sstring conf ", ";
      Output.print_string conf (Driver.sou base t.t_ident |> escape_html);
      Output.printf conf "</li>")
    list;
  Output.print_sstring conf "</ul>\n";
  propose_tree_for_list list conf;
  Hutil.trailer conf

let select_title_place conf base title place =
  Title.select_title_place conf base title place
    ~absolute:(p_getenv conf.env "a" = Some "A")

let select_title conf base title =
  Title.select_title conf base title ~absolute:(p_getenv conf.env "a" = Some "A")

let print_title_place conf base t p =
  let l, t_equiv = select_title_place conf base t p in
  let l = List.sort (Title.compare_title_order conf base) l in
  print_title_place_list conf base t p t_equiv l

let print_all_with_place conf base p =
  let l = Title.select_all_with_place conf base p in
  let l = List.sort (Title.compare_title_dates conf base) l in
  print_all_with_place_list conf base p l

let print_places_list conf base t t_equiv list =
  let title h =
    if h || List.length t_equiv = 1 then
      Output.print_string conf (escape_html t)
    else
      Mutil.list_iter_first
        (fun first t ->
          Output.print_sstring conf (if first then "" else ", ");
          give_access_all_titles conf t true)
        t_equiv
  in
  let order = surname_without_particle base in
  let list = sort_by_key Gutil.alphabetic_order order list in
  let absolute = p_getenv conf.env "a" = Some "A" in
  let wprint_elem p =
    let add_absolute = absolute && p = "" in
    give_access_title_aux conf
      ("&t=" ^<^ Mutil.encode t ^^^ "&p=" ^<^ Mutil.encode p
      ^>^ if add_absolute then "&a=A" else "")
      (if p = "" then Adef.safe "..."
       else
         ((escape_html @@ surname_without_particle base p)
          ^^^ escape_html @@ surname_particle base p
           :> Adef.safe_string))
  in
  Hutil.header ~fluid:(wide_list list) ~h1_class:"ms-3" conf title;
  wprint_in_columns conf order wprint_elem list;
  Hutil.trailer conf

let print_places conf base t =
  let l, t_equiv = select_title conf base t in
  match sort_uniq_by_key String.compare Name.lower l with
  | [ p ] -> print_title_place conf base t p
  | _ -> print_places_list conf base t t_equiv l

let print_titles conf base p =
  let l = Title.select_place conf base p in
  let l =
    sort_uniq_by_key String.compare Name.lower l
    |> List.sort Gutil.alphabetic_order
  in
  let title _ =
    Output.print_sstring conf "... ";
    Output.print_string conf (escape_html p)
  in
  Hutil.header ~fluid:(wide_list l) ~h1_class:"ms-3" conf title;
  Output.printf conf "<ul%s>" (columns_attrs l);
  List.iter
    (fun t ->
      Output.print_sstring conf "<li>";
      give_access_title conf t p;
      Output.print_sstring conf "</li>\n")
    l;
  Output.print_sstring conf "</ul>\n";
  if List.compare_length_with l 1 > 0 then (
    Output.print_sstring conf {|<a href="|};
    Output.print_string conf (commd conf);
    Output.print_sstring conf "m=TT&sm=A&p=";
    Output.print_string conf (Mutil.encode p);
    Output.print_sstring conf {|">|};
    Output.print_sstring conf
      (Utf8.capitalize_fst (transl conf "the whole list"));
    Output.print_sstring conf "</a>");
  Hutil.trailer conf

let print_all_titles conf base =
  let title _ =
    Output.print_sstring conf
      (Utf8.capitalize_fst (transl conf "all the titles"))
  in
  let list =
    let l = select_all_titles conf base in
    string_cnt_list_uniq
      (sort_by_key String.compare (fun (t, _) -> Name.lower t) l)
    |> List.sort (fun (t1, _) (t2, _) -> Gutil.alphabetic_order t1 t2)
  in
  let wprint_elem (t, cnt) =
    give_access_all_titles conf t false;
    Output.printf conf " (%d)" cnt
  in
  Hutil.header ~fluid:(wide_list list) ~h1_class:"ms-3" conf title;
  wprint_in_columns conf fst wprint_elem list;
  Hutil.trailer conf

let print_all_places conf base =
  let title _ =
    Output.print_sstring conf
      (Utf8.capitalize_fst (transl conf "all the estates"))
  in
  let l =
    let l = select_all_places conf base in
    sort_uniq_by_key String.compare Name.lower l
    |> List.sort Gutil.alphabetic_order
  in
  Hutil.header ~fluid:(wide_list l) ~h1_class:"ms-3" conf title;
  Output.printf conf "<ul%s>" (columns_attrs l);
  List.iter
    (fun t ->
      Output.print_sstring conf "<li>";
      give_access_all_places conf t;
      Output.print_sstring conf "</li>\n")
    l;
  Output.print_sstring conf "</ul>\n";
  Hutil.trailer conf

let print conf base =
  match
    (p_getenv conf.env "sm", p_getenv conf.env "t", p_getenv conf.env "p")
  with
  | Some "S", Some t, Some p -> print_title_place conf base t p
  | Some "S", Some t, None -> print_places conf base t
  | Some "S", None, Some p -> print_titles conf base p
  | Some "A", None, Some p -> print_all_with_place conf base p
  | _, (Some "" | None), (Some "" | None) -> print_all_titles conf base
  | _, (Some "" | None), Some "*" -> print_all_places conf base
  | _, (Some "" | None), Some p -> print_titles conf base p
  | _, Some t, (Some "" | None) -> print_places conf base t
  | _, Some t, Some p -> print_title_place conf base t p
