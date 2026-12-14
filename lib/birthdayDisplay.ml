(* Copyright (c) 1998-2007 INRIA *)

open Config
open Def
open Util
module Driver = Geneweb_db.Driver
module Collection = Geneweb_db.Collection

type date_event = DeBirth | DeDeath of death_reason

let print_age conf a_ref a =
  Output.print_sstring conf " <em>";
  Output.print_sstring conf (string_of_int a);
  Output.print_sstring conf "</em>";
  Output.print_sstring conf ", ";
  match a_ref - a with
  | 0 -> Output.print_sstring conf (transl conf "birth")
  | 1 -> Output.print_sstring conf (transl conf "one year old")
  | n ->
      Output.print_sstring conf (string_of_int n);
      Output.print_sstring conf " ";
      Output.print_sstring conf (transl conf "years old")

let print_anniversary_day conf base dead_people liste =
  let a_ref = conf.today.year in
  Output.print_sstring conf "<ul>";
  List.iter
    (fun (p, a, date_event, txt_of) ->
      let is = index_of_sex (Driver.get_sex p) in
      Output.print_sstring conf "<li>";
      Output.print_string conf (txt_of conf base p);
      if not dead_people then print_age conf a_ref a
      else (
        Output.print_sstring conf ", <em>";
        (Output.print_sstring conf
        @@
        match date_event with
        | DeBirth -> transl_nth conf "born" is
        | DeDeath Unspecified -> transl_nth conf "died" is
        | DeDeath Killed -> transl_nth conf "killed (in action)" is
        | DeDeath Murdered -> transl_nth conf "murdered" is
        | DeDeath Executed -> transl_nth conf "executed (legally killed)" is
        | DeDeath Disappeared -> transl_nth conf "disappeared" is);
        Output.print_sstring conf " ";
        Output.print_sstring conf (transl conf "in (year)");
        Output.print_sstring conf " ";
        Output.print_sstring conf (string_of_int a);
        Output.print_sstring conf "</em>");
      Output.print_sstring conf "</li>")
    liste;
  Output.print_sstring conf "</ul>"

let propose_months conf ?max_d mode =
  let is_cousins = p_getenv conf.env "m" = Some "C" in
  let max_d = Option.value max_d ~default:250 in
  let d_val =
    match p_getint conf.env "d" with
    | Some d when d > 0 -> string_of_int d
    | _ -> ""
  in
  let sel_month =
    match p_getint conf.env "v" with
    | Some v when v >= 1 && v <= 12 -> v
    | _ -> conf.today.month
  in
  let month_options =
    let buf = Buffer.create 256 in
    for i = 1 to 12 do
      Printf.bprintf buf {|<option value="%d"%s>%s</option>|} i
        (if i = sel_month then " selected" else "")
        (transl_nth conf "(month)" (i - 1)
        |> Util.translate_eval |> Utf8.capitalize_fst)
    done;
    Buffer.contents buf
  in
  Output.printf conf
    {|<form class="d-flex align-items-center gap-3 my-3 d-print-none"
method="get" action="%s">|}
    conf.command;
  Util.hidden_env conf;
  mode ();
  Output.printf conf
    {|<label for="v_month">%s</label>
  <select class="form-select w-auto" name="v" id="v_month">%s</select>|}
    (Utf8.capitalize_fst (transl_nth conf "year/month/day" 1))
    month_options;
  if is_cousins then
    Output.printf conf
      {|<label for="d_deg">%s</label>
  <div class="input-group flex-nowrap w-auto">
    <button type="button" class="btn btn-outline-secondary"
      onclick="var i=document.getElementById('d_deg');
      i.value=Math.max(1,+i.value-1)">&minus;</button>
    <input type="number" name="d" id="d_deg" class="form-control text-center"
      value="%s" min="1" max="%d" placeholder="∞" style="width:4em">
    <button type="button" class="btn btn-outline-secondary"
      onclick="var i=document.getElementById('d_deg');
      i.value=Math.min(%d,+i.value+1)">+</button></div>|}
      (Utf8.capitalize_fst (transl_nth conf "degree of kinship" 0))
      d_val max_d max_d;
  Output.printf conf
    {|<button type="submit" class="btn btn-primary">%s</button>
</form>|}
    (Utf8.capitalize_fst (transl_nth conf "validate/delete" 0))

let relatives_title conf base p dead_people h =
  let raw = (Util.gen_person_text ~html:false conf base p :> string) in
  Util.transl_a_of_b conf
    (transl conf
       (if dead_people then "anniversaries of dead relatives"
        else "family birthday"))
    (if h then raw else (Util.referenced_person_text conf base p :> string))
    raw

let relatives_subtitle conf mois dead_people =
  let month =
    Option.map
      (fun m -> transl_nth conf "(month)" (m - 1) |> Util.translate_eval)
      mois
  in
  let degree =
    match p_getint conf.env "d" with
    | Some d when d > 0 ->
        Some
          (Printf.sprintf "%d %s" d
             (transl_nth conf "degree of kinship" (if d > 1 then 1 else 0)))
    | _ -> None
  in
  let events =
    let births = transl_nth conf "birth/births" 1 in
    if dead_people then
      Printf.sprintf "%s %s %s" births (transl conf "and")
        (transl_nth conf "death/deaths" 1)
    else births
  in
  String.concat " — " (List.filter_map Fun.id [ month; degree; Some events ])
  |> Utf8.capitalize_fst

let print_header conf base ?mois ?root dead_people title =
  match root with
  | None -> Hutil.header conf title
  | Some p ->
      let sub = relatives_subtitle conf mois dead_people in
      Hutil.header conf (fun h ->
          relatives_title conf base p dead_people h
          |> Utf8.capitalize_fst |> Output.print_sstring conf;
          if h then Output.printf conf " — %s" sub);
      Output.printf conf {|<p class="lead">%s</p>|} sub

let gen_print conf base mois f_scan ?max_d ?mode ?root dead_people =
  let tab = Array.make 31 [] in
  let title _ =
    let lab =
      if dead_people then transl conf "anniversaries"
      else transl conf "birthdays"
    in
    Output.printf conf "%s %s" (Utf8.capitalize_fst lab)
      (Util.translate_eval (transl_nth conf "(month)" (mois - 1)))
  in
  (try
     while true do
       let p, txt_of = f_scan () in
       if not dead_people then
         match
           ( Date.cdate_to_dmy_opt (Driver.get_birth p),
             Util.effective_death conf p )
         with
         | Some d, (NotDead | DontKnowIfDead) ->
             if
               d.prec = Sure && d.day <> 0 && d.month <> 0 && d.month = mois
               && d.delta = 0
             then
               if authorized_age conf base p then
                 let j = d.day in
                 tab.(pred j) <- (p, d.year, DeBirth, txt_of) :: tab.(pred j)
         | _ -> ()
       else
         match Driver.get_death p with
         | NotDead | DontKnowIfDead -> ()
         | Death _ | DeadYoung | DeadDontKnowWhen | OfCourseDead -> (
             (match Date.cdate_to_dmy_opt (Driver.get_birth p) with
             | None -> ()
             | Some dt ->
                 if
                   dt.prec = Sure && dt.day <> 0 && dt.month <> 0
                   && dt.month = mois && dt.delta = 0
                 then
                   if authorized_age conf base p then
                     let j = dt.day in
                     tab.(pred j) <-
                       (p, dt.year, DeBirth, txt_of) :: tab.(pred j));
             match Driver.get_death p with
             | NotDead | DeadYoung | DeadDontKnowWhen | DontKnowIfDead
             | OfCourseDead ->
                 ()
             | Death (dr, d) -> (
                 match Date.cdate_to_dmy_opt d with
                 | None -> ()
                 | Some dt ->
                     if
                       dt.prec = Sure && dt.day <> 0 && dt.month <> 0
                       && dt.month = mois && dt.delta = 0
                     then
                       if authorized_age conf base p then
                         let j = dt.day in
                         let a = dt.year in
                         tab.(pred j) <-
                           (p, a, DeDeath dr, txt_of) :: tab.(pred j)))
     done
   with Not_found -> ());
  print_header conf base ~mois ?root dead_people title;
  Option.iter (propose_months conf ?max_d) mode;
  if Array.for_all (( = ) []) tab then (
    Output.print_sstring conf "<p>\n";
    Output.printf conf "%s.\n"
      (Utf8.capitalize_fst (transl conf "no anniversary"));
    Output.print_sstring conf "</p>\n");
  Output.print_sstring conf "<ul>\n";
  for j = 1 to 31 do
    if tab.(pred j) <> [] then (
      Output.print_sstring conf "<li>\n";
      Output.printf conf "%d\n" j;
      (let liste =
         List.sort
           (fun (_, a1, _, _) (_, a2, _, _) -> compare a1 a2)
           tab.(pred j)
       in
       print_anniversary_day conf base dead_people liste);
      Output.print_sstring conf "</li>\n")
  done;
  Output.print_sstring conf "</ul>\n";
  Hutil.trailer conf

let print_anniversary_list conf base dead_people dt liste =
  let a_ref = dt.Adef.year in
  Output.print_sstring conf "<ul>\n";
  List.iter
    (fun (p, a, date_event, txt_of) ->
      Output.print_sstring conf "<li>";
      if dead_people then (
        Output.print_sstring conf "<em>";
        (match date_event with
        | DeBirth -> Output.print_sstring conf (transl conf "birth")
        | DeDeath _ -> Output.print_sstring conf (transl conf "death"));
        Output.print_sstring conf "</em> -&gt; ";
        Output.print_string conf (txt_of conf base p);
        Output.print_sstring conf " <em>";
        Output.print_sstring conf (transl conf "in (year)");
        Output.print_sstring conf " ";
        Output.print_sstring conf (string_of_int a);
        Output.print_sstring conf " (";
        Output.print_sstring conf
          (Printf.sprintf (ftransl conf "%d years ago") (conf.today.year - a));
        Output.print_sstring conf ")</em>")
      else (
        Output.print_string conf (txt_of conf base p);
        (* TODO year of birth *)
        match Util.effective_death conf p with
        | NotDead -> print_age conf a_ref a
        | _ -> ());
      Output.print_sstring conf "</li>")
    liste;
  Output.print_sstring conf "</ul>"

let f_scan conf base =
  let next = Collection.iterator (Driver.ipers base) in
  fun () ->
    match next () with
    | Some i -> (pget conf base i, referenced_person_title_text)
    | None -> raise Not_found

let print_birth conf base mois =
  gen_print conf base mois (f_scan conf base) false

let print_dead conf base mois = gen_print conf base mois (f_scan conf base) true

let print_birth_day conf base day_name fphrase wd dt list =
  match list with
  | [] ->
      Output.print_sstring conf "<p>";
      Output.print_sstring conf
        (Utf8.capitalize_fst (transl conf "no birthday"));
      Output.print_sstring conf " ";
      Output.print_string conf day_name;
      Output.print_sstring conf ".</p>"
  | _ ->
      Output.print_sstring conf "<p>\n";
      let txt =
        transl_nth conf "(week day)" wd ^ " " ^ DateDisplay.code_dmy conf dt
        |> transl_decline conf "on (weekday day month year)"
        |> Adef.safe
      in
      Output.printf conf fphrase
        (Utf8.capitalize_fst (day_name : Adef.safe_string :> string)
         ^<^ ",\n"
         ^<^ std_color conf ("<b>" ^<^ txt ^>^ "</b>")
          : Adef.safe_string
          :> string)
        (transl conf "the birthday");
      Output.print_sstring conf "...</p>";
      print_anniversary_list conf base false dt list

let day_after d =
  let day, r =
    if d.Adef.day >= Date.nb_days_in_month d.month d.year then (1, 1)
    else (succ d.day, 0)
  in
  let month, r = if d.month + r > 12 then (1, 1) else (d.month + r, 0) in
  let year = d.year + r in
  { Adef.day; month; year; prec = Sure; delta = 0 }

let print_anniv conf base day_name fphrase wd dt = function
  | [] ->
      Output.print_sstring conf "<p>";
      transl conf "no anniversary"
      |> Utf8.capitalize_fst |> Output.print_sstring conf;
      Output.print_sstring conf " ";
      Output.print_string conf day_name;
      Output.print_sstring conf ".</p>"
  | list ->
      Output.print_sstring conf "<p>";
      let txt =
        transl_nth conf "(week day)" wd ^ " " ^ DateDisplay.code_dmy conf dt
        |> transl_decline conf "on (weekday day month year)"
        |> Adef.safe
      in
      Output.printf conf fphrase
        (Utf8.capitalize_fst (day_name : Adef.safe_string :> string)
         ^<^ ",\n"
         ^<^ std_color conf ("<b>" ^<^ txt ^>^ "</b>")
          : Adef.safe_string
          :> string)
        (transl conf "the anniversary");
      Output.print_sstring conf "...</p>";
      print_anniversary_list conf base true dt list

let list_aux conf base list cb =
  Output.print_sstring conf "<ul>";
  List.iter
    (fun (fam, year) ->
      Output.print_sstring conf "<li>";
      Output.print_string conf
        (referenced_person_title_text conf base
           (pget conf base (Driver.get_father fam)));
      Output.print_sstring conf " ";
      Output.print_sstring conf (transl_nth conf "and" 0);
      Output.print_sstring conf " ";
      Output.print_string conf
        (referenced_person_title_text conf base
           (pget conf base (Driver.get_mother fam)));
      Output.print_sstring conf ", <em>";
      Output.print_sstring conf (transl conf "in (year)");
      Output.print_sstring conf " ";
      Output.print_sstring conf (string_of_int year);
      cb conf year;
      Output.print_sstring conf "</em></li>")
    list;
  Output.print_sstring conf "</ul>"

let print_marriage conf base month =
  let title _ =
    let lab = transl conf "anniversaries of marriage" in
    Output.printf conf "%s %s" (Utf8.capitalize_fst lab)
      (transl_decline conf "in (month year)"
         (transl_nth conf "(month)" (month - 1)))
  in
  let tab = Array.make 31 [] in
  Hutil.header conf title;
  Collection.iter
    (fun ifam ->
      let fam = Driver.foi base ifam in
      match Date.cdate_to_dmy_opt (Driver.get_marriage fam) with
      | Some { day = d; month = m; year = y; prec = Sure; _ }
        when d <> 0 && m <> 0 ->
          let father = pget conf base (Driver.get_father fam) in
          let mother = pget conf base (Driver.get_mother fam) in
          if
            m = month
            && authorized_age conf base father
            && (not (is_hidden father))
            && authorized_age conf base mother
            && not (is_hidden mother)
          then tab.(pred d) <- (fam, y) :: tab.(pred d)
      | _ -> ())
    (Geneweb_db.Driver.ifams base);
  Output.print_sstring conf "<ul>";
  for i = 1 to 31 do
    match tab.(i - 1) with
    | [] -> ()
    | list ->
        let list = List.sort (fun (_, y1) (_, y2) -> compare y1 y2) list in
        Output.print_sstring conf " <li>";
        Output.print_sstring conf (string_of_int i);
        list_aux conf base list (fun _ _ -> ());
        Output.print_sstring conf " </li>"
  done;
  Output.print_sstring conf "</ul>";
  Hutil.trailer conf

let print_anniversaries_of_marriage conf base list =
  list_aux conf base list (fun conf year ->
      Output.print_sstring conf " (";
      Printf.sprintf (ftransl conf "%d years ago") (conf.today.year - year)
      |> Output.print_sstring conf;
      Output.print_sstring conf ")")

let print_marriage_day conf base day_name fphrase wd dt = function
  | [] ->
      Output.print_sstring conf "<p>";
      transl conf "no anniversary"
      |> Utf8.capitalize_fst |> Output.print_sstring conf;
      Output.print_sstring conf " ";
      Output.print_string conf day_name;
      Output.print_sstring conf ".</p>"
  | list ->
      Output.print_sstring conf "<p>";
      Output.printf conf fphrase
        (Utf8.capitalize_fst (day_name : Adef.safe_string :> string)
         ^<^ ",\n"
         ^<^ std_color conf
               ("<b>"
                ^ transl_decline conf "on (weekday day month year)"
                    (transl_nth conf "(week day)" wd
                    ^ " "
                    ^ DateDisplay.code_dmy conf dt)
                ^ "</b>"
               |> Adef.safe)
          : Adef.safe_string
          :> string)
        (transl conf "the anniversary of marriage");
      Output.print_sstring conf "...</p>";
      print_anniversaries_of_marriage conf base list

let match_dates conf base p d1 d2 =
  if d1.Adef.day = d2.Adef.day && d1.month = d2.month then
    authorized_age conf base p
  else if
    d1.day = 29 && d1.month = 2 && d2.day = 1 && d2.month = 3
    && not (Date.leap_year d2.year)
  then authorized_age conf base p
  else false

let gen_print_menu_birth conf base f_scan ?root mode =
  let title _ =
    transl conf "birthdays" |> Utf8.capitalize_fst |> Output.print_sstring conf
  in
  let tom = day_after conf.today in
  let aft = day_after tom in
  let list_tod = ref [] in
  let list_tom = ref [] in
  let list_aft = ref [] in
  print_header conf base ?root false title;
  propose_months conf mode;
  (try
     while true do
       let p, txt_of = f_scan () in
       match
         ( Date.cdate_to_dmy_opt (Driver.get_birth p),
           Util.effective_death conf p )
       with
       | Some d, (NotDead | DontKnowIfDead) ->
           if d.prec = Sure && d.day <> 0 && d.month <> 0 then
             if match_dates conf base p d conf.today then
               list_tod := (p, d.year, DeBirth, txt_of) :: !list_tod
             else if match_dates conf base p d tom then
               list_tom := (p, d.year, DeBirth, txt_of) :: !list_tom
             else if match_dates conf base p d aft then
               list_aft := (p, d.year, DeBirth, txt_of) :: !list_aft
       | _ -> ()
     done
   with Not_found -> ());
  List.iter
    (fun xx ->
      xx := List.sort (fun (_, a1, _, _) (_, a2, _, _) -> compare a1 a2) !xx)
    [ list_tod; list_tom; list_aft ];
  print_birth_day conf base
    (transl conf "today" |> Adef.safe)
    (ftransl conf "%s, it is %s of")
    conf.today_wd conf.today !list_tod;
  print_birth_day conf base
    (transl conf "tomorrow" |> Adef.safe)
    (ftransl conf "%s, it will be %s of")
    ((conf.today_wd + 1) mod 7)
    tom !list_tom;
  print_birth_day conf base
    (transl conf "the day after tomorrow" |> Adef.safe)
    (ftransl conf "%s, it will be %s of")
    ((conf.today_wd + 2) mod 7)
    aft !list_aft;
  Hutil.trailer conf

let print_menu_birth conf base =
  let f_scan =
    let next = Collection.iterator (Geneweb_db.Driver.ipers base) in
    fun () ->
      match next () with
      | Some i -> (pget conf base i, referenced_person_title_text)
      | None -> raise Not_found
  in
  let mode () =
    Output.print_sstring conf
      "<input type=\"hidden\" name=\"m\" value=\"AN\">\n"
  in
  gen_print_menu_birth conf base f_scan mode

let gen_print_menu_dead conf base f_scan ?root mode =
  let title _ =
    transl conf "anniversaries of dead people"
    |> Utf8.capitalize_fst |> Output.print_sstring conf
  in
  let tom = day_after conf.today in
  let aft = day_after tom in
  let list_tod = ref [] in
  let list_tom = ref [] in
  let list_aft = ref [] in
  print_header conf base ?root true title;
  propose_months conf mode;
  (try
     while true do
       let p, txt_of = f_scan () in
       match Driver.get_death p with
       | NotDead | DontKnowIfDead -> ()
       | Death _ | DeadYoung | DeadDontKnowWhen | OfCourseDead -> (
           (match Date.cdate_to_dmy_opt (Driver.get_birth p) with
           | None -> ()
           | Some d ->
               if d.prec = Sure && d.day <> 0 && d.month <> 0 then
                 if match_dates conf base p d conf.today then
                   list_tod := (p, d.year, DeBirth, txt_of) :: !list_tod
                 else if match_dates conf base p d tom then
                   list_tom := (p, d.year, DeBirth, txt_of) :: !list_tom
                 else if match_dates conf base p d aft then
                   list_aft := (p, d.year, DeBirth, txt_of) :: !list_aft);
           match Driver.get_death p with
           | Death (dr, d) -> (
               match Date.cdate_to_dmy_opt d with
               | None -> ()
               | Some d ->
                   if d.prec = Sure && d.day <> 0 && d.month <> 0 then
                     if match_dates conf base p d conf.today then
                       list_tod := (p, d.year, DeDeath dr, txt_of) :: !list_tod
                     else if match_dates conf base p d tom then
                       list_tom := (p, d.year, DeDeath dr, txt_of) :: !list_tom
                     else if match_dates conf base p d aft then
                       list_aft := (p, d.year, DeDeath dr, txt_of) :: !list_aft)
           | NotDead | DeadYoung | DeadDontKnowWhen | DontKnowIfDead
           | OfCourseDead ->
               ())
     done
   with Not_found -> ());
  List.iter
    (fun xx ->
      xx := List.sort (fun (_, a1, _, _) (_, a2, _, _) -> compare a1 a2) !xx)
    [ list_tod; list_tom; list_aft ];
  print_anniv conf base
    (transl conf "today" |> Adef.safe)
    (ftransl conf "%s, it is %s of")
    conf.today_wd conf.today !list_tod;
  print_anniv conf base
    (transl conf "tomorrow" |> Adef.safe)
    (ftransl conf "%s, it will be %s of")
    ((conf.today_wd + 1) mod 7)
    tom !list_tom;
  print_anniv conf base
    (transl conf "the day after tomorrow" |> Adef.safe)
    (ftransl conf "%s, it will be %s of")
    ((conf.today_wd + 2) mod 7)
    aft !list_aft;
  Hutil.trailer conf

let print_menu_dead conf base =
  let f_scan =
    let next = Collection.iterator (Geneweb_db.Driver.ipers base) in
    fun () ->
      match next () with
      | Some i -> (pget conf base i, referenced_person_title_text)
      | None -> raise Not_found
  in
  gen_print_menu_dead conf base f_scan (fun () ->
      Util.hidden_input conf "m" @@ Adef.encoded "AD")

let match_mar_dates conf base cpl d1 d2 =
  if d1.Adef.day = d2.Adef.day && d1.month = d2.month then
    authorized_age conf base (pget conf base (Driver.get_father cpl))
    && authorized_age conf base (pget conf base (Driver.get_mother cpl))
  else if
    d1.day = 29 && d1.month = 2 && d2.day = 1 && d2.month = 3
    && not (Date.leap_year d2.year)
  then
    authorized_age conf base (pget conf base (Driver.get_father cpl))
    && authorized_age conf base (pget conf base (Driver.get_mother cpl))
  else false

let print_menu_marriage conf base =
  let title _ =
    transl conf "anniversaries of marriage"
    |> Utf8.capitalize_fst |> Output.print_sstring conf
  in
  let tom = day_after conf.today in
  let aft = day_after tom in
  let list_tod = ref [] in
  let list_tom = ref [] in
  let list_aft = ref [] in
  Hutil.header conf title;
  Collection.iter
    (fun ifam ->
      let fam = Driver.foi base ifam in
      match
        ( Date.cdate_to_dmy_opt (Driver.get_marriage fam),
          Driver.get_divorce fam,
          Driver.get_separation fam )
      with
      | Some d, NotDivorced, NotDivorced
        when d.day <> 0 && d.month <> 0 && d.prec = Sure ->
          let update_list cpl =
            if match_mar_dates conf base cpl d conf.today then
              list_tod := (cpl, d.year) :: !list_tod
            else if match_mar_dates conf base cpl d tom then
              list_tom := (cpl, d.year) :: !list_tom
            else if match_mar_dates conf base cpl d aft then
              list_aft := (cpl, d.year) :: !list_aft
          in
          if conf.use_restrict then (
            let father = pget conf base (Driver.get_father fam) in
            let mother = pget conf base (Driver.get_mother fam) in
            if (not (is_hidden father)) && not (is_hidden mother) then
              update_list fam)
          else update_list fam
      | _ -> ())
    (Driver.ifams base);
  List.iter
    (fun xx -> xx := List.sort (fun (_, y1) (_, y2) -> compare y1 y2) !xx)
    [ list_tod; list_tom; list_aft ];
  print_marriage_day conf base
    (transl conf "today" |> Adef.safe)
    (ftransl conf "%s, it is %s of")
    conf.today_wd conf.today !list_tod;
  print_marriage_day conf base
    (transl conf "tomorrow" |> Adef.safe)
    (ftransl conf "%s, it will be %s of")
    ((conf.today_wd + 1) mod 7)
    tom !list_tom;
  print_marriage_day conf base
    (transl conf "the day after tomorrow" |> Adef.safe)
    (ftransl conf "%s, it will be %s of")
    ((conf.today_wd + 2) mod 7)
    aft !list_aft;
  Output.print_sstring conf "\n";
  propose_months conf (fun () ->
      Util.hidden_input conf "m" @@ Adef.encoded "AM");
  Output.print_sstring conf "\n";
  Hutil.trailer conf

(* template *)
type 'a env = Vother of 'a

let get_vother = function Vother x -> Some x
let set_vother x = Vother x

let print_anniversaries conf =
  if p_getenv conf.env "old" = Some "on" then ()
  else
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
    Templ.output conf ifun Templ.Env.empty () "annivmenu"
