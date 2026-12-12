(* The pages of the bulk corrections of places (m=PLACE_TERMS&fix=...); the
   rules are in PlaceFix, the preview and its confirmation are shared with
   the other pages of the places (PlaceTermsDisplay). *)

open Config
open Util
module T = PlaceTermsDisplay
module Driver = Geneweb_db.Driver

let esc = T.esc
let enc = T.enc
let prefix = T.prefix
let vis = T.vis
let place_edit_link = T.place_edit_link
let gwf_key = T.gwf_key
let print_plan = T.print_plan
let apply_confirmed = T.apply_confirmed
let fix_href = T.fix_href
let bulk_allowed = T.bulk_allowed

let fix_rule conf =
  Option.bind (p_getenv conf.env "fix") PlaceFix.rule_of_string

let print_bulk_denied conf =
  Output.printf conf "<div class=\"alert alert-warning\">%s</div>\n"
    (esc
       (Utf8.capitalize_fst
          (transl conf "bulk corrections are reserved to some wizards")))

(* the filters of the list: [fw] a word of the place, [fx] a word it has
   not, [fv] the town of
   m=PLACE_TERMS&fix=commune; [et] and [eb], the term to edit and its
   replacement of m=PLACE_TERMS&fix=term *)
let filter_keys = [ "fw"; "fx"; "fv"; "et"; "eb"; "fd" ]

(* the text to edit and its replacement are taken as they are, spaces
   included *)
let filter_value conf k =
  let v =
    if k = "et" || k = "eb" then
      Option.map (Mutil.gen_decode false) (List.assoc_opt k conf.env)
    else Option.map String.trim (p_getenv conf.env k)
  in
  match v with
  | Some v when String.trim v <> "" -> Some v
  | Some _ | None -> None

let fix_filters conf = (filter_value conf "fw", filter_value conf "fv")

(* [go=on]: the list was asked for; a tab opens on its filters only, not to
   compute a rule over the whole base before the wizard chooses *)
let fix_go conf = p_getenv conf.env "go" = Some "on"

(* [fd]: the tolerance of the filters, case always ignored: "x" exact (the
   accents count), else the accents ignored and the letters that may differ,
   0 (by default), 1 or 2 *)
let filter_exact conf = p_getenv conf.env "fd" = Some "x"

let filter_dist conf =
  match p_getint conf.env "fd" with Some d -> max 0 (min 2 d) | None -> 0

(* [raw] containing the word of [fw] and not the one of [fx], within the
   tolerance of [fd] *)
let words_ok conf raw =
  let has k =
    Option.map
      (fun w ->
        PlaceFix.has_word ~exact:(filter_exact conf) ~dist:(filter_dist conf) w
          raw)
      (filter_value conf k)
  in
  Option.value ~default:true (has "fw")
  && not (Option.value ~default:false (has "fx"))

let term_of_env conf =
  Option.bind (filter_value conf "et") (fun t ->
      PlaceFix.term_edit t
        ~by:(Option.value ~default:"" (filter_value conf "eb")))

let filters_query conf =
  String.concat ""
    (List.filter_map
       (fun k ->
         Option.map
           (fun v -> Printf.sprintf "&%s=%s" k (enc v))
           (filter_value conf k))
       filter_keys)

let hidden_filters conf =
  List.iter
    (fun k -> Option.iter (Util.hidden_input_s conf k) (filter_value conf k))
    filter_keys

let fix_description conf rule =
  match rule with
  | PlaceFix.Dept_suffix ->
      transl conf "(info) terms, department → [info] - terms (department)"
  | PlaceFix.Dept_info_last ->
      transl conf "terms, department, info → [info] - terms (department)"
  | PlaceFix.Dept_number ->
      transl conf "terms (department number) → terms (department)"
  | PlaceFix.Address ->
      transl conf
        "address or parish, terms (department) → [address] - terms (department)"
  | PlaceFix.Saint -> transl conf "St, Ste → Saint, Sainte"
  | PlaceFix.Words -> transl conf "[église, moulin, rue…]: spelling and case"
  | PlaceFix.Commune -> transl conf "xxx, town → xxx, town (department)"
  | PlaceFix.Term -> transl conf "edit a term"

(* one tab per rule, each a separate pass *)
(* the rules, one per line, numbered in the order of [PlaceFix.rules] so that
   they can be named by their number; the current one is not a link *)
let print_fix_tabs conf rule =
  Output.print_sstring conf "<ol class=\"mt-2 mb-3\">\n";
  List.iter
    (fun r ->
      if r = rule then
        Output.printf conf "<li><strong>%s</strong></li>\n"
          (esc (fix_description conf r))
      else
        Output.printf conf "<li><a href=\"%s\">%s</a></li>\n" (fix_href conf r)
          (esc (fix_description conf r)))
    PlaceFix.rules;
  Output.print_sstring conf "</ol>\n"

(* the page [pg] of the places rewritten by a rule, [n] lines a page
   ({!page_size}) *)
let fix_page conf total =
  let size = ListBar.page_size ~gwf_key conf in
  let pages = max 1 ((total + size - 1) / size) in
  let pg =
    match p_getint conf.env "pg" with
    | Some p when p >= 1 -> min p pages
    | Some _ | None -> 1
  in
  (size, pg, pages)

let fix_page_href conf rule ~pg ~size =
  Printf.sprintf "%s&go=on&pg=%d&n=%d%s" (fix_href conf rule) pg size
    (filters_query conf)

(* previous and next pages, a field to go to a page, the rows per page *)
let print_fix_bar conf rule ~size ~pg ~pages =
  let button label pg =
    Printf.sprintf
      "<a class=\"btn btn-sm btn-outline-primary\" href=\"%s\">%s</a>"
      (fix_page_href conf rule ~pg ~size)
      (esc (Utf8.capitalize_fst (transl conf label)))
  in
  Output.printf conf
    "<form method=\"get\" action=\"%s\" class=\"d-flex flex-wrap \
     align-items-center gap-2 my-2\">\n"
    conf.command;
  Util.hidden_env conf;
  Util.hidden_input conf "m" (Adef.encoded "PLACE_TERMS");
  Util.hidden_input_s conf "fix" (PlaceFix.string_of_rule rule);
  hidden_filters conf;
  if pg > 1 then Output.print_sstring conf (button "previous" (pg - 1));
  Output.printf conf
    "<input type=\"number\" class=\"form-control form-control-sm w-auto\" \
     name=\"pg\" value=\"%d\" min=\"1\" max=\"%d\" aria-label=\"%s\"><span \
     class=\"text-nowrap\">/ %d</span>\n"
    pg pages
    (esc (Printf.sprintf (ftransl conf "page %d/%d") pg pages))
    pages;
  if pg < pages then Output.print_sstring conf (button "next" (pg + 1));
  Output.printf conf
    "<select class=\"form-select form-select-sm w-auto ms-3 auto-submit\" \
     name=\"n\" aria-label=\"%s\" title=\"%s\">\n"
    (esc (Utf8.capitalize_fst (transl conf "rows per page")))
    (esc (Utf8.capitalize_fst (transl conf "rows per page")));
  List.iter
    (fun k ->
      Output.printf conf "<option value=\"%d\"%s>%d</option>\n" k
        (if k = size then " selected" else "")
        k)
    (List.sort_uniq compare (size :: ListBar.page_sizes));
  Output.print_sstring conf "</select>\n</form>\n"

(* [raw] with the occurrences of the term marked; the spaces around them
   are no spaces at the ends of [raw], not to be shown as such *)
let mark_term_html conf e raw =
  match PlaceFix.term_spans e raw with
  | [] -> vis conf raw
  | spans ->
      let n = String.length raw in
      let b = Buffer.create (2 * n) in
      let last =
        List.fold_left
          (fun k (pos, len) ->
            Buffer.add_string b (esc (String.sub raw k (pos - k)));
            Buffer.add_string b
              ("<mark>" ^ esc (String.sub raw pos len) ^ "</mark>");
            pos + len)
          0 spans
      in
      Buffer.add_string b (esc (String.sub raw last (n - last)));
      "<span class=\"inv-hl\">" ^ Buffer.contents b ^ "</span>"

(* a word to look for in the places, and for m=PLACE_TERMS&fix=commune the
   town, among those of the list (datalist, most used first) *)
let print_fix_filter conf rule ~is_commune all =
  let fv = filter_value conf "fv" in
  (* a label and its field stay on the same line *)
  let field ?(cls = "") ?(required = false) label k =
    Output.printf conf
      "<span class=\"d-inline-flex align-items-center gap-2 text-nowrap \
       %s\"><label for=\"%s\">%s</label>\n\
       <input type=\"search\" class=\"form-control form-control-sm w-auto\" \
       id=\"%s\" name=\"%s\" value=\"%s\"%s></span>\n"
      cls k
      (esc (Utf8.capitalize_fst (transl conf label)))
      k k
      (esc (Option.value ~default:"" (filter_value conf k)))
      (if required then " required" else "")
  in
  Output.printf conf
    "<form method=\"get\" action=\"%s\" class=\"d-flex flex-wrap \
     align-items-center gap-2 my-2\">\n"
    conf.command;
  Util.hidden_env conf;
  Util.hidden_input conf "m" (Adef.encoded "PLACE_TERMS");
  Util.hidden_input_s conf "fix" (PlaceFix.string_of_rule rule);
  Util.hidden_input_s conf "n" (string_of_int (ListBar.page_size ~gwf_key conf));
  if rule = PlaceFix.Term then (
    field ~required:true
      "text to replace (commas, parentheses and spaces included)" "et";
    field ~cls:"ms-2" "replace by" "eb");
  field
    ~cls:(if rule = PlaceFix.Term then "ms-3" else "")
    "containing the word" "fw";
  field ~cls:"ms-2" "not containing the word" "fx";
  let d = if filter_exact conf then "x" else string_of_int (filter_dist conf) in
  Output.printf conf
    "<span class=\"d-inline-flex align-items-center gap-2 text-nowrap \
     ms-2\"><label for=\"fd\">%s</label>\n\
     <select class=\"form-select form-select-sm w-auto\" id=\"fd\" name=\"fd\">\n"
    (esc (Utf8.capitalize_fst (transl conf "spelling tolerance")));
  let no_accents = transl conf "without accents" in
  List.iter
    (fun (k, label) ->
      Output.printf conf "<option value=\"%s\"%s>%s</option>\n" k
        (if k = d then " selected" else "")
        (esc label))
    [
      ("x", transl conf "exact, accents included");
      ("0", no_accents);
      ( "1",
        Printf.sprintf "%s, 1 %s" no_accents
          (transl_nth conf "letter/letters" 0) );
      ( "2",
        Printf.sprintf "%s, 2 %s" no_accents
          (transl_nth conf "letter/letters" 1) );
    ];
  Output.print_sstring conf "</select></span>\n";
  if is_commune then (
    let h = Hashtbl.create 1024 in
    List.iter
      (fun (it : PlaceRename.item) ->
        let t = PlaceFix.town_of it.new_s in
        Hashtbl.replace h t (1 + Option.value ~default:0 (Hashtbl.find_opt h t)))
      all;
    let towns =
      Hashtbl.fold (fun t n acc -> (t, n) :: acc) h []
      |> List.sort (fun (t1, n1) (t2, n2) ->
          match compare n2 n1 with 0 -> compare t1 t2 | c -> c)
      |> List.filteri (fun i _ -> i < 1000)
    in
    Output.printf conf
      "<span class=\"d-inline-flex align-items-center gap-2 text-nowrap \
       ms-3\"><label for=\"fv\">%s</label>\n\
       <input type=\"search\" class=\"form-control form-control-sm w-auto\" \
       id=\"fv\" name=\"fv\" value=\"%s\" list=\"fv-dl\"></span>\n\
       <datalist id=\"fv-dl\">\n"
      (esc (Utf8.capitalize_fst (transl conf "town")))
      (esc (Option.value ~default:"" fv));
    List.iter
      (fun (t, n) ->
        Output.printf conf "<option value=\"%s\">%s (%d)</option>\n" (esc t)
          (esc t) n)
      towns;
    Output.print_sstring conf "</datalist>\n");
  Output.printf conf
    "<input type=\"hidden\" name=\"go\" value=\"on\">\n\
     <button type=\"submit\" class=\"btn btn-sm %s\">%s</button>\n\
     </form>\n"
    (if fix_go conf then "btn-outline-primary" else "btn-primary")
    (esc
       (Utf8.capitalize_fst
          (transl conf
             (if fix_go conf then "filter" else "show the corrections"))))

(* a page of the places rewritten by [rule]; the new places can be edited,
   the lines come unchecked *)
let rec print_fix conf base rule =
  print_fix_tabs conf rule;
  let communes, missing =
    match rule with
    | PlaceFix.Commune -> (
        match PlaceFix.load_communes () with
        | Some r -> (Some r, false)
        | None -> (None, true))
    | PlaceFix.Dept_suffix | PlaceFix.Dept_info_last | PlaceFix.Dept_number
    | PlaceFix.Address | PlaceFix.Saint | PlaceFix.Words | PlaceFix.Term ->
        (None, false)
  in
  if missing then
    Output.printf conf "<div class=\"alert alert-warning\">%s</div>\n"
      (esc
         (Utf8.capitalize_fst
            (transl conf "the list of the communes of France is missing")));
  let term = term_of_env conf in
  let is_term = rule = PlaceFix.Term in
  match term with
  | _ when not (fix_go conf) -> print_fix_filter conf rule ~is_commune:false []
  | None when is_term -> print_fix_filter conf rule ~is_commune:false []
  | Some e when is_term && filter_value conf "eb" = None ->
      print_fix_filter conf rule ~is_commune:false [];
      print_term_places conf base e
  | Some _ | None -> print_fix_plan ?communes ?term conf base rule

(* the places containing the term of m=PLACE_TERMS&fix=term, its occurrences
   marked, before a replacement is given *)
and print_term_places conf base e =
  let places =
    PlaceTerms.place_uses base
    |> List.filter_map (fun (istr, uses) ->
        let raw = Driver.sou base istr in
        if words_ok conf raw && PlaceFix.term_spans e raw <> [] then
          Some (raw, uses)
        else None)
    |> List.sort (fun (a, _) (b, _) -> Place.compare_places a b)
  in
  let total = List.length places in
  Output.printf conf "<p>%d %s</p>\n" total
    (transl_nth conf "full place/full places" (if total > 1 then 1 else 0));
  if places <> [] then (
    Output.print_sstring conf "<ul class=\"list-unstyled ms-3\">\n";
    List.iteri
      (fun i (raw, uses) ->
        if i < ListBar.page_size ~gwf_key conf then
          Output.printf conf
            "<li>%s <span class=\"text-body-secondary\">(%d)</span>%s</li>\n"
            (mark_term_html conf e raw)
            uses (place_edit_link conf raw))
      places;
    Output.print_sstring conf "</ul>\n")

and print_fix_plan ?communes ?term conf base rule =
  let all = PlaceFix.plan ?communes ?term base rule in
  let _, fv = fix_filters conf in
  let is_commune = rule = PlaceFix.Commune in
  print_fix_filter conf rule ~is_commune all;
  let all =
    List.filter
      (fun (it : PlaceRename.item) ->
        words_ok conf it.old_s
        &&
        match fv with
        | Some v when is_commune ->
            PlaceFix.same_name ~exact:(filter_exact conf)
              ~dist:(filter_dist conf)
              (PlaceFix.town_of it.new_s)
              v
        | Some _ | None -> true)
      all
  in
  let total = List.length all in
  let size, pg, pages = fix_page conf total in
  if total = 0 then
    Output.printf conf "<p>%s</p>\n"
      (Utf8.capitalize_fst (transl conf "no modification"))
  else (
    if pages > 1 then print_fix_bar conf rule ~size ~pg ~pages;
    let items = ListBar.take (((pg - 1) * size) + 1, pg * size) all in
    print_plan ~keys:true ~range:(pg, pages, total) ~size conf base
      (PlaceRename.usage base) items
      ~hidden:(fun () ->
        Util.hidden_input_s conf "fix" (PlaceFix.string_of_rule rule);
        hidden_filters conf;
        Util.hidden_input_s conf "pg" (string_of_int pg);
        Util.hidden_input_s conf "n" (string_of_int size))
      ~back:(prefix conf ^ "m=PLACE_TERMS")
      ~old_html:(fun (it : PlaceRename.item) ->
        match term with
        | Some e -> mark_term_html conf e it.old_s
        | None -> vis conf it.old_s))

let print conf base =
  let title = Utf8.capitalize_fst (transl conf "bulk corrections") in
  T.header ~title conf;
  (match fix_rule conf with
  | Some rule when bulk_allowed conf -> print_fix conf base rule
  | Some _ | None -> print_bulk_denied conf);
  Hutil.trailer conf

let print_ok conf base =
  T.header
    ~title:(Utf8.capitalize_fst (transl conf "modification successful"))
    conf;
  (match fix_rule conf with
  | Some _ when not (bulk_allowed conf) -> print_bulk_denied conf
  | None -> print_bulk_denied conf
  | Some rule ->
      (* recomputed: the base may have changed since the preview; only the
         lines shown and checked are changed *)
      let items =
        PlaceFix.plan
          ~only:(PlaceRename.places_of_env conf)
          ?term:(term_of_env conf) base rule
      in
      apply_confirmed ~valid:PlaceRename.valid_place ~shown_only:true conf base
        items;
      Output.printf conf "<p><a href=\"%s\">%s</a></p>\n"
        (fix_page_href conf rule
           ~pg:(Option.value ~default:1 (p_getint conf.env "pg"))
           ~size:(ListBar.page_size ~gwf_key conf))
        (Utf8.capitalize_fst (transl conf "continue correcting")));
  Hutil.trailer conf
