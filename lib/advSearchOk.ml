(* Copyright (c) 1998-2007 INRIA *)

open Config
open Def
open Util
module Driver = Geneweb_db.Driver
module Collection = Geneweb_db.Collection
module Gutil = Geneweb_db.Gutil
module Iper = Driver.Iper

let get_number var key env = p_getint env (var ^ "_" ^ key)

let reconstitute_date_dmy conf var =
  match get_number var "yyyy" conf.env with
  | Some y -> (
      match get_number var "mm" conf.env with
      | Some m -> (
          match get_number var "dd" conf.env with
          | Some d ->
              if d >= 1 && d <= 31 && m >= 1 && m <= 12 then
                Some
                  { Adef.day = d; month = m; year = y; prec = Sure; delta = 0 }
              else None
          | None ->
              if m >= 1 && m <= 12 then
                Some { day = 0; month = m; year = y; prec = Sure; delta = 0 }
              else None)
      | None -> Some { day = 0; month = 0; year = y; prec = Sure; delta = 0 })
  | None -> None

let reconstitute_date conf var =
  match reconstitute_date_dmy conf var with
  | Some d -> Some (Adef.Dgreg (d, Dgregorian))
  | None -> None

let rec skip_spaces x i =
  if i = String.length x then i
  else if String.unsafe_get x i = ' ' then skip_spaces x (i + 1)
  else i

let rec skip_no_spaces x i =
  if i = String.length x then i
  else if String.unsafe_get x i != ' ' then skip_no_spaces x (i + 1)
  else i

let string_incl x y =
  let rec loop j_ini =
    if j_ini = String.length y then false
    else
      let rec loop1 i j =
        if i = String.length x then
          if j = String.length y then true
          else String.unsafe_get y j = ' ' || String.unsafe_get y (j - 1) = ' '
        else if
          j < String.length y && String.unsafe_get x i = String.unsafe_get y j
        then loop1 (i + 1) (j + 1)
        else loop (skip_spaces y (skip_no_spaces y j_ini))
      in
      loop1 0 j_ini
  in
  loop 0

let abbrev_lower x = Name.abbrev (Name.lower x)

(* Get the field name of an event criteria depending of the search type. *)
let get_event_field_name gets event_criteria event_name search_type =
  if search_type <> "OR" then event_name ^ "_" ^ event_criteria
  else if "on" = gets ("event_" ^ event_name) then event_criteria
  else ""

(*
  Search for other persons in the base matching with the provided infos.

  On search semantic:

   Search can be set to be exact on the first name and/or the surname,
   if no first name or surname is provided then the search ignores the
   parameter in both the exact and the loose case.

   - When search is loose it is only necessary for each name atom (name atoms
   for "Jean-Pierre" are: [Jean] [Pierre]) to be found at least once in another
   person's name atoms in the base.

   - When search is exact, it is necessary for each atom to be found exactly the
   number of times it occurs in the given name but order is not considered for
   a person from the base to match. (ie. "Pierre-Jean de Bourbon de Vallois" matches
   with "Jean Pierre de Vallois de Bourbon" but not with "Jean de Bourbon")
*)
let advanced_search conf base max_answers =
  let hs = Hashtbl.create 73 in
  let hss = Hashtbl.create 73 in
  let hd = Hashtbl.create 73 in
  let getd x =
    try Hashtbl.find hd x
    with Not_found ->
      let v =
        (reconstitute_date conf (x ^ "1"), reconstitute_date conf (x ^ "2"))
      in
      Hashtbl.add hd x v;
      v
  in
  let gets x =
    try Hashtbl.find hs x
    with Not_found ->
      let v = match p_getenv conf.env x with Some v -> v | None -> "" in
      Hashtbl.add hs x v;
      v
  in
  let getss x =
    let y = gets x in
    if y <> "" then [ y ]
    else
      match Hashtbl.find_opt hss @@ x with
      | Some v -> v
      | None ->
          let rec loop acc i =
            let k = x ^ "_" ^ string_of_int i in
            match p_getenv conf.env k with
            | Some v -> loop (if v <> "" then v :: acc else acc) (i + 1)
            | None -> acc
          in
          let v = loop [] 1 in
          Hashtbl.add hss x v;
          v
  in
  let fn_list =
    List.map
      (fun s -> List.map Name.lower @@ Name.split_fname s)
      (getss "first_name")
  in
  let sn_list =
    List.map
      (fun s -> List.map Name.lower @@ Name.split_sname s)
      (getss "surname")
  in
  let sp_fn_list =
    List.map
      (fun s -> List.map Name.lower @@ Name.split_fname s)
      (getss "spouse_first_name")
  in
  let sp_sn_list =
    List.map
      (fun s -> List.map Name.lower @@ Name.split_sname s)
      (getss "spouse_surname")
  in
  let exact_fn = gets "exact_first_name" = "on" in
  let exact_sn = gets "exact_surname" = "on" in
  (* Search type can be AND or OR. *)
  let search_type = gets "search_type" in
  (* Return empty_field_value if the field is empty. Apply function cmp to the field value. Also check the authorization. *)
  let apply_to_field_value_raw p x cmp empty_default_value =
    let y = gets x in
    if y = "" then empty_default_value
    else if authorized_age conf base p then cmp y
    else false
  in
  let apply_to_field_value p x get cmp empty_default_value =
    let y = gets x in
    if y = "" then empty_default_value
    else if authorized_age conf base p then
      cmp (abbrev_lower y) (abbrev_lower @@ Driver.sou base @@ get p)
    else false
  in
  let do_compare p y get cmp =
    let s = abbrev_lower @@ get p in
    List.exists (fun s' -> cmp (abbrev_lower s') s) y
  in
  let apply_to_field_values_raw p x get cmp empty_default_value =
    let y = getss x in
    if y = [] then empty_default_value
    else if authorized_age conf base p then do_compare p y get cmp
    else false
  in
  let apply_to_field_values p x get cmp empty_default_value =
    let get p = Driver.sou base @@ get p in
    apply_to_field_values_raw p x get cmp empty_default_value
  in
  (* Check if the date matches with the person event. *)
  let match_date p x df empty_default_value =
    let d1, d2 = getd x in
    let dmy () =
      match df () with
      | Some (Adef.Dgreg (d, cal)) -> Some (Date.approx_gregorian ~from:cal d)
      | _ -> None
    in
    authorized_age conf base p
    &&
    match (d1, d2) with
    | Some (Adef.Dgreg (d1, _)), Some (Adef.Dgreg (d2, _)) -> (
        match dmy () with
        | Some d ->
            Date.compare_dmy_period d d1 >= 0
            && Date.compare_dmy_period d d2 <= 0
        | None -> false)
    | Some (Dgreg (d1, _)), _ -> (
        match dmy () with
        | Some d -> Date.compare_dmy_period d d1 >= 0
        | None -> false)
    | _, Some (Dgreg (d2, _)) -> (
        match dmy () with
        | Some d -> Date.compare_dmy_period d d2 <= 0
        | None -> false)
    | _ -> empty_default_value
  in

  let match_sex p empty_default_value =
    apply_to_field_value_raw p "sex"
      (function
        | "M" -> Driver.get_sex p = Male
        | "F" -> Driver.get_sex p = Female
        | _ -> true)
      empty_default_value
  in

  let match_death p empty_default_value =
    let death = Util.effective_death conf p in
    let is_dead =
      match death with
      | Death _ | DeadYoung | DeadDontKnowWhen | OfCourseDead -> true
      | NotDead | DontKnowIfDead -> false
    in
    apply_to_field_value_raw p "death"
      (function
        | "Dead" -> is_dead
        | "NotDead" -> death = NotDead
        | "DontKnowIfDead" -> death = DontKnowIfDead
        | _ -> true)
      empty_default_value
  in

  let bapt_date_field_name =
    get_event_field_name gets "date" "bapt" search_type
  in
  let birth_date_field_name =
    get_event_field_name gets "date" "birth" search_type
  in
  let death_date_field_name =
    get_event_field_name gets "date" "death" search_type
  in
  let burial_date_field_name =
    get_event_field_name gets "date" "burial" search_type
  in
  let marriage_date_field_name =
    get_event_field_name gets "date" "marriage" search_type
  in
  let bapt_place_field_name =
    get_event_field_name gets "place" "bapt" search_type
  in
  let birth_place_field_name =
    get_event_field_name gets "place" "birth" search_type
  in
  let death_place_field_name =
    get_event_field_name gets "place" "death" search_type
  in
  let burial_place_field_name =
    get_event_field_name gets "place" "burial" search_type
  in
  let marriage_place_field_name =
    get_event_field_name gets "place" "marriage" search_type
  in
  let match_baptism_date p empty_default_value =
    match_date p bapt_date_field_name
      (fun () -> Date.od_of_cdate (fst (Event.any_baptism p)))
      empty_default_value
  in
  let match_birth_date p empty_default_value =
    match_date p birth_date_field_name
      (fun () -> Date.od_of_cdate (Driver.get_birth p))
      empty_default_value
  in
  let match_death_date p empty_default_value =
    match_date p death_date_field_name
      (fun () -> Date.date_of_death (Driver.get_death p))
      empty_default_value
  in
  let match_burial_date p empty_default_value =
    match_date p burial_date_field_name
      (fun () ->
        (* TODO Date.cdate_of_burial *)
        match Driver.get_burial p with
        | Buried cod | Cremated cod -> Date.od_of_cdate cod
        | UnknownBurial -> None)
      empty_default_value
  in
  let cmp_place = if "on" = gets "exact_place" then ( = ) else string_incl in
  let match_baptism_place p empty_default_value =
    apply_to_field_values p bapt_place_field_name
      (fun p -> snd (Event.any_baptism p))
      cmp_place empty_default_value
  in
  let match_birth_place p empty_default_value =
    apply_to_field_values p birth_place_field_name Driver.get_birth_place
      cmp_place empty_default_value
  in
  let match_death_place p empty_default_value =
    apply_to_field_values p death_place_field_name Driver.get_death_place
      cmp_place empty_default_value
  in
  let match_burial_place p empty_default_value =
    apply_to_field_values p burial_place_field_name Driver.get_burial_place
      cmp_place empty_default_value
  in
  let match_occupation p empty_default_value =
    apply_to_field_value p "occu" Driver.get_occupation string_incl
      empty_default_value
  in
  let match_name search_list exact : string list -> bool =
    let eq : string list -> string list -> bool =
      if exact then fun x search ->
        List.sort compare search = List.sort compare x
      else fun x search -> List.for_all (fun s -> List.mem s x) search
    in
    fun x -> List.exists (eq x) search_list
  in
  let name_matcher n_list exact split get =
    if n_list = [] then fun _ -> true
    else
      let eq = match_name n_list exact in
      fun p -> eq (List.map Name.lower @@ split @@ Driver.sou base @@ get p)
  in
  let match_first_name =
    name_matcher fn_list exact_fn Name.split_fname Driver.get_first_name
  in
  let match_surname =
    name_matcher sn_list exact_sn Name.split_sname Driver.get_surname
  in
  (* Spouse criteria. They are always combined with AND, whatever the
     search type, and they must all hold for the same spouse. *)
  let match_spouse_first_name =
    name_matcher sp_fn_list exact_fn Name.split_fname Driver.get_first_name
  in
  let match_spouse_surname =
    name_matcher sp_sn_list exact_sn Name.split_sname Driver.get_surname
  in
  let date_given x =
    let d1, d2 = getd x in
    d1 <> None || d2 <> None
  in
  let spouse_names_given = sp_fn_list <> [] || sp_sn_list <> [] in
  let spouse_dates_given =
    date_given "spouse_birth_date" || date_given "spouse_death_date"
  in
  let spouse_criteria = spouse_names_given || spouse_dates_given in
  let match_spouse_in_family p fam =
    (not spouse_criteria)
    ||
    let sp = Driver.poi base @@ Gutil.spouse (Driver.get_iper p) fam in
    ((not spouse_names_given)
    || Util.visible_in_search conf base sp
       && match_spouse_first_name sp && match_spouse_surname sp)
    && ((not spouse_dates_given)
       || match_date sp "spouse_birth_date"
            (fun () -> Date.od_of_cdate (Driver.get_birth sp))
            true
          && match_date sp "spouse_death_date"
               (fun () -> Date.date_of_death (Driver.get_death sp))
               true)
  in
  let match_spouse p =
    (not spouse_criteria)
    || Array.exists
         (fun ifam -> match_spouse_in_family p (Driver.foi base ifam))
         (Driver.get_family p)
  in
  let match_married p empty_default_value =
    apply_to_field_value_raw p "married"
      (function
        | "Y" -> Driver.get_family p <> [||]
        | "N" -> Driver.get_family p = [||]
        | _ -> true)
      empty_default_value
  in
  let match_marriage p x y empty_default_value =
    let d1, d2 = getd x in
    let y = getss y in
    let test_date_place df =
      Array.exists
        (fun ifam ->
          let fam = Driver.foi base ifam in
          let sp = Driver.poi base @@ Gutil.spouse (Driver.get_iper p) fam in
          if authorized_age conf base sp then
            df fam
            && (y = []
               || do_compare fam y
                    (fun f -> Driver.sou base @@ Driver.get_marriage_place f)
                    cmp_place)
            && match_spouse_in_family p fam
          else false)
        (Driver.get_family p)
    in
    let marriage_date fam =
      match Date.od_of_cdate (Driver.get_marriage fam) with
      | Some (Dgreg (d, cal)) ->
          Some (Adef.Dgreg (Date.approx_gregorian ~from:cal d, Dgregorian))
      | _ -> None
    in
    match (d1, d2) with
    | Some d1, Some d2 ->
        test_date_place (fun fam ->
            match marriage_date fam with
            | Some d ->
                if Date.compare_date_period d d1 < 0 then false
                else if Date.compare_date_period d2 d < 0 then false
                else true
            | _ -> false)
    | Some d1, _ ->
        test_date_place (fun fam ->
            match marriage_date fam with
            | Some d when authorized_age conf base p ->
                if Date.compare_date_period d d1 < 0 then false else true
            | _ -> false)
    | _, Some d2 ->
        test_date_place (fun fam ->
            match marriage_date fam with
            | Some d when authorized_age conf base p ->
                if Date.compare_date_period d d2 > 0 then false else true
            | _ -> false)
    | _ ->
        if y = [] then empty_default_value else test_date_place (fun _ -> true)
  in
  (* Check the civil status. The test is the same for an AND or a OR search request. *)
  let match_civil_status ~skip_fname ~skip_sname p =
    match_sex p true && match_death p true
    && (skip_fname || match_first_name p)
    && (skip_sname || match_surname p)
    && match_married p true && match_occupation p true && match_spouse p
  in
  let match_person ?(skip_fname = false) ?(skip_sname = false)
      ((list, len) as acc) p search_type =
    if search_type <> "OR" then
      if
        (not (Util.is_empty_name p))
        && match_civil_status ~skip_fname ~skip_sname p
        && match_baptism_date p true && match_baptism_place p true
        && match_birth_date p true && match_birth_place p true
        && match_burial_date p true && match_burial_place p true
        && match_death_date p true && match_death_place p true
        && match_marriage p marriage_date_field_name marriage_place_field_name
             true
      then (p :: list, len + 1)
      else acc
    else if
      (not (Util.is_empty_name p))
      && match_civil_status ~skip_fname ~skip_sname p
      && (getss "place" = []
          && gets "date2_yyyy" = ""
          && gets "date1_yyyy" = ""
         || (match_baptism_date p false || match_baptism_place p false)
            && match_baptism_date p true && match_baptism_place p true
         || (match_birth_date p false || match_birth_place p false)
            && match_birth_date p true && match_birth_place p true
         || (match_burial_date p false || match_burial_place p false)
            && match_burial_date p true && match_burial_place p true
         || (match_death_date p false || match_death_place p false)
            && match_death_date p true && match_death_place p true
         || match_marriage p marriage_date_field_name marriage_place_field_name
              false)
    then (p :: list, len + 1)
    else acc
  in
  let list, len =
    if "on" = gets "sosa_filter" then
      match Util.find_sosa_ref conf base with
      | Some sosa_ref ->
          let rec loop p (set, acc) =
            if not (Iper.Set.mem (Driver.get_iper p) set) then
              let set = Iper.Set.add (Driver.get_iper p) set in
              let acc = match_person acc p search_type in
              match Driver.get_parents p with
              | Some ifam ->
                  let fam = Driver.foi base ifam in
                  let set, acc =
                    loop (pget conf base @@ Driver.get_mother fam) (set, acc)
                  in
                  loop (pget conf base @@ Driver.get_father fam) (set, acc)
              | None -> (set, acc)
            else (set, acc)
          in
          loop
            (pget conf base @@ Driver.get_iper sosa_ref)
            (Iper.Set.empty, ([], 0))
          |> snd
      | None -> ([], 0)
    else if fn_list <> [] || sn_list <> [] || spouse_names_given then
      (* Persons whose surname (or first name) matches, found through the
         name indexes. *)
      let persons_of_name ~use_sname fn_list sn_list =
        let strings_of, persons_of, split, n_list, exact =
          if use_sname then
            ( Driver.base_strings_of_surname,
              Driver.persons_of_surname,
              Name.split_sname,
              sn_list,
              exact_sn )
          else
            ( Driver.base_strings_of_first_name,
              Driver.persons_of_first_name,
              Name.split_fname,
              fn_list,
              exact_fn )
        in
        let eq = match_name n_list exact in
        List.fold_left
          (fun acc words ->
            List.fold_left
              (fun acc x ->
                List.fold_left
                  (fun acc istr ->
                    let str = Mutil.nominative (Driver.sou base istr) in
                    if eq (List.map Name.lower @@ split str) then istr :: acc
                    else acc)
                  acc (strings_of base x))
              acc words)
          [] n_list
        |> List.sort_uniq compare
        |> List.fold_left
             (fun acc istr ->
               List.rev_append (Driver.spi_find (persons_of base) istr) acc)
             []
        |> List.sort_uniq compare
      in
      let skip_fname, skip_sname, list =
        if sn_list <> [] then
          (false, true, persons_of_name ~use_sname:true fn_list sn_list)
        else if fn_list <> [] then
          (true, false, persons_of_name ~use_sname:false fn_list sn_list)
        else
          (* Only the spouse is named: look the spouse up in the indexes
             and take the persons married to the matches. The spouse
             criteria are checked again by [match_person]. *)
          let spouses =
            persons_of_name ~use_sname:(sp_sn_list <> []) sp_fn_list sp_sn_list
          in
          ( false,
            false,
            List.fold_left
              (fun acc ip ->
                Array.fold_left
                  (fun acc ifam ->
                    Gutil.spouse ip (Driver.foi base ifam) :: acc)
                  acc
                  (Driver.get_family (Driver.poi base ip)))
              [] spouses
            |> List.sort_uniq compare )
      in
      let rec loop ((_, len) as acc) l =
        match l with
        | [] -> acc
        | _ when len > max_answers -> acc
        | ip :: l ->
            loop
              (match_person ~skip_fname ~skip_sname acc (pget conf base ip)
                 search_type)
              l
      in
      loop ([], 0) list
    else
      let matching d cmp y =
        let y = List.map abbrev_lower y in
        Driver.dict_select base d (fun istr ->
            let s = abbrev_lower (Driver.sou base istr) in
            List.exists (fun s' -> cmp s' s) y)
      in
      let candidates =
        if search_type = "OR" then None
        else
          match
            List.find_opt
              (fun x -> getss x <> [])
              [
                birth_place_field_name;
                bapt_place_field_name;
                death_place_field_name;
                burial_place_field_name;
              ]
          with
          | Some x ->
              Some (fst (matching Geneweb_db.Dict.Place cmp_place (getss x)))
          | None when gets "occu" <> "" ->
              Some
                (fst
                   (matching Geneweb_db.Dict.Occupation string_incl
                      [ gets "occu" ]))
          | None when getss marriage_place_field_name <> [] ->
              let _, iter_families =
                matching Geneweb_db.Dict.Place cmp_place
                  (getss marriage_place_field_name)
              in
              let spouses = ref [] in
              iter_families (fun ifam ->
                  let fam = Driver.foi base ifam in
                  spouses :=
                    Driver.get_father fam :: Driver.get_mother fam :: !spouses);
              let spouses = List.sort_uniq Iper.compare !spouses in
              Some (fun f -> List.iter f spouses)
          | None -> None
      in
      match candidates with
      | Some iter ->
          let acc = ref ([], 0) in
          iter (fun i ->
              if snd !acc <= max_answers then
                acc := match_person !acc (pget conf base i) search_type);
          !acc
      | None ->
          Collection.fold_until
            (fun (_, len) -> len <= max_answers)
            (fun acc i -> match_person acc (pget conf base i) search_type)
            ([], 0)
            (Geneweb_db.Driver.ipers base)
  in
  (List.rev list, len)

let searching_fields conf base =
  let test_date x =
    reconstitute_date conf (x ^ "1") <> None
    || reconstitute_date conf (x ^ "2") <> None
  in
  let gets x =
    match p_getenv conf.env x with
    | Some v when v <> "" -> v
    | _ ->
        let rec loop acc i =
          let k = x ^ "_" ^ string_of_int i in
          match p_getenv conf.env k with
          | Some v ->
              loop
                (if acc = "" then v else if v = "" then acc else acc ^ " / " ^ v)
                (i + 1)
          | None -> acc
        in
        loop "" 1
  in
  let test_string x = gets x <> "" in
  let getd x =
    (reconstitute_date conf (x ^ "1"), reconstitute_date conf (x ^ "2"))
  in
  let sex = match gets "sex" with "M" -> 0 | "F" -> 1 | _ -> 2 in
  (* Fonction pour tester un simple champ texte (e.g: first_name). *)
  let string_field x (search : Adef.safe_string) =
    if test_string x then
      search ^^^ " " ^<^ (escape_html (gets x) :> Adef.safe_string)
    else search
  in
  (* Returns the place and date request. (e.g.: ...in Paris between 1800 and 1900) *)
  let get_place_date_request place_prefix_field_name date_prefix_field_name
      search =
    let search =
      match getd date_prefix_field_name with
      | Some d1, Some d2 ->
          search ^^^ " "
          ^<^ transl conf "between (date)"
          ^<^ " "
          ^<^ DateDisplay.string_of_date conf d1
          ^^^ " " ^<^ transl conf "and" ^<^ " "
          ^<^ DateDisplay.string_of_date conf d2
      | Some d1, _ ->
          search ^^^ " " ^<^ transl conf "after (date)" ^<^ " "
          ^<^ DateDisplay.string_of_date conf d1
      | _, Some d2 ->
          search ^^^ " "
          ^<^ transl conf "before (date)"
          ^<^ " "
          ^<^ DateDisplay.string_of_date conf d2
      | _ -> search
    in
    if test_string place_prefix_field_name then
      search ^^^ " " ^<^ transl conf "in (place)" ^<^ " "
      ^<^ (escape_html (gets place_prefix_field_name) :> Adef.safe_string)
    else search
  in
  (* Returns the event request. (e.g.: born in...) *)
  let get_event_field_request place_prefix_field_name date_prefix_field_name
      event_name search search_type =
    (* Separator character depends on search type operator, a comma for AND search, a slash for OR search. *)
    let sep : Adef.safe_string =
      if (search : Adef.safe_string :> string) <> "" then
        if search_type <> "OR" then Adef.safe ", " else Adef.safe " / "
      else Adef.safe ""
    in
    let search =
      if test_string place_prefix_field_name || test_date date_prefix_field_name
      then search ^^^ sep ^>^ transl_nth conf event_name sex
      else search
    in
    (* The place and date have to be shown after each event only for the AND request. *)
    if search_type <> "OR" then
      get_place_date_request place_prefix_field_name date_prefix_field_name
        search
    else search
  in
  let sosa_field search =
    if gets "sosa_filter" <> "" then
      match Util.find_sosa_ref conf base with
      | Some p ->
          let s =
            Adef.safe
            @@ Printf.sprintf
                 (ftransl conf "direct ancestor of %s")
                 (Util.gen_person_text conf base p : Adef.safe_string :> string)
          in
          if (search : Adef.safe_string :> string) = "" then s
          else if (s :> string) = "" then search
          else search ^^^ ", " ^<^ s
      | None -> search
    else search
  in
  (* Search type can be AND or OR. *)
  let search_type = gets "search_type" in
  let bapt_date_field_name =
    get_event_field_name gets "date" "bapt" search_type
  in
  let birth_date_field_name =
    get_event_field_name gets "date" "birth" search_type
  in
  let death_date_field_name =
    get_event_field_name gets "date" "death" search_type
  in
  let burial_date_field_name =
    get_event_field_name gets "date" "burial" search_type
  in
  let marriage_date_field_name =
    get_event_field_name gets "date" "marriage" search_type
  in
  let bapt_place_field_name =
    get_event_field_name gets "place" "bapt" search_type
  in
  let birth_place_field_name =
    get_event_field_name gets "place" "birth" search_type
  in
  let death_place_field_name =
    get_event_field_name gets "place" "death" search_type
  in
  let burial_place_field_name =
    get_event_field_name gets "place" "burial" search_type
  in
  let marriage_place_field_name =
    get_event_field_name gets "place" "marriage" search_type
  in
  let search = Adef.safe "" in
  let search = string_field "first_name" search in
  let search = string_field "surname" search in
  let search = sosa_field search in
  let event_search = Adef.safe "" in
  let event_search =
    get_event_field_request birth_place_field_name birth_date_field_name "born"
      event_search search_type
  in
  let event_search =
    get_event_field_request bapt_place_field_name bapt_date_field_name
      "baptized" event_search search_type
  in
  let event_search =
    get_event_field_request marriage_place_field_name marriage_date_field_name
      "married" event_search search_type
  in
  let event_search =
    get_event_field_request death_place_field_name death_date_field_name "died"
      event_search search_type
  in
  let event_search =
    get_event_field_request burial_place_field_name burial_date_field_name
      "buried" event_search search_type
  in
  let search =
    if (search :> string) = "" then event_search
    else if (event_search :> string) = "" then search
    else search ^^^ ", " ^<^ event_search
  in
  (* Adding the place and date at the end for the OR request. *)
  let search =
    if
      search_type = "OR"
      && (gets "place" != ""
         || gets "date2_yyyy" != ""
         || gets "date1_yyyy" != "")
    then get_place_date_request "place" "date" search
    else search
  in
  let search =
    let sep = if (search :> string) <> "" then ", " else "" in
    if gets "death" = "Dead" then search ^>^ sep ^ transl_nth conf "died" 2
    else if gets "death" = "NotDead" then
      search ^>^ sep ^ transl_nth conf "alive" 0
    else if gets "death" = "DontKnowIfDead" then
      search ^>^ sep ^ transl conf "maybe alive"
    else search
  in
  let search =
    if not (test_string marriage_place_field_name || test_date "marriage") then
      let sep = if (search :> string) <> "" then ", " else "" in
      if gets "married" = "Y" then
        search ^>^ sep ^ transl conf "having a family"
      else if gets "married" = "N" then
        search ^>^ sep ^ transl conf "having no family"
      else search
    else search
  in
  let sep = Adef.safe (if test_string "occu" then ", " else "") in
  let search = string_field "occu" (search ^^^ sep) in
  (* Spouse criteria, e.g. "spouse Marie Martin, born after 1800". *)
  let spouse_search =
    let spouse_event date_field event_name s =
      if test_date date_field then
        let sep = if (s : Adef.safe_string :> string) = "" then " " else ", " in
        get_place_date_request "" date_field
          (s ^>^ sep ^ transl_nth conf event_name 2)
      else s
    in
    let s = string_field "spouse_first_name" (Adef.safe "") in
    let s = string_field "spouse_surname" s in
    let s = spouse_event "spouse_birth_date" "born" s in
    spouse_event "spouse_death_date" "died" s
  in
  if (spouse_search :> string) = "" then search
  else
    let sep = if (search :> string) = "" then "" else ", " in
    let search = search ^>^ sep ^ transl_nth conf "spouse/spouses" 0 in
    search ^^^ spouse_search
