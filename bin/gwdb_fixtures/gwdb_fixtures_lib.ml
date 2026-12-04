(** Low-level test fixture generator, patch injection, and preservation assertions. *)

type scenario_mode =
  | Light
  | Heavy
  | Vital_events
  | Identity
  | Topology
  | Notes
  | Full
  | Corrupt

let scenario_mode_of_string = function
  | "light" -> Ok Light
  | "heavy" -> Ok Heavy
  | "vital_events" | "vitals" -> Ok Vital_events
  | "identity" -> Ok Identity
  | "topology" | "graph" -> Ok Topology
  | "notes" -> Ok Notes
  | "full" | "comprehensive" -> Ok Full
  | "corrupt" | "integrity" -> Ok Corrupt
  | other ->
      Error
        (Printf.sprintf
           "Unknown scenario mode '%s': expected 'light', 'heavy', \
            'vital_events', 'identity', 'topology', 'notes', 'full', or \
            'corrupt'"
           other)

let string_of_scenario_mode = function
  | Light -> "light"
  | Heavy -> "heavy"
  | Vital_events -> "vital_events"
  | Identity -> "identity"
  | Topology -> "topology"
  | Notes -> "notes"
  | Full -> "full"
  | Corrupt -> "corrupt"

module Io : sig
  val with_base : string -> (Gwdb.base -> 'a) -> 'a
end = struct
  let with_base bdir f =
    Secure.set_base_dir (Filename.dirname bdir);
    let base = Gwdb.open_base bdir in
    Gwdb.set_fpoi_cache base false;
    Fun.protect ~finally:(fun () -> Gwdb.close_base base) (fun () -> f base)
end

module Patch : sig
  val apply_occupation : string -> int -> string -> unit
  val apply_name : string -> int -> string -> string -> unit
  val create_scenario : string -> scenario_mode -> (unit, string) result
  val assert_preserved : string -> scenario_mode -> (unit, string) result
end = struct
  let apply_occupation bdir iper_int new_occ =
    Io.with_base bdir (fun base ->
        let ip = Gwdb.iper_of_int iper_int in
        let p = Gwdb.poi base ip in
        let istr = Gwdb.insert_string base new_occ in
        let gen_p = { (Gwdb.gen_person_of_person p) with occupation = istr } in
        Gwdb.patch_person base ip gen_p;
        Gwdb.commit_patches base;
        Printf.printf "PATCH_COMMITTED: iper=%d occ='%s'\n" iper_int new_occ)

  let apply_name bdir iper_int new_fn new_sn =
    Io.with_base bdir (fun base ->
        let ip = Gwdb.iper_of_int iper_int in
        let p = Gwdb.poi base ip in
        let ifn = Gwdb.insert_string base new_fn in
        let isn = Gwdb.insert_string base new_sn in
        let gen_p =
          { (Gwdb.gen_person_of_person p) with first_name = ifn; surname = isn }
        in
        Gwdb.patch_person base ip gen_p;
        Gwdb.commit_patches base;
        Printf.printf "PATCH_NAME_COMMITTED: iper=%d new_name='%s %s'\n"
          iper_int new_fn new_sn)

  let check_field name expected actual =
    if expected <> actual then
      Error
        (Printf.sprintf "DATA LOSS in %s: expected '%s', got '%s'" name expected
           actual)
    else Ok ()

  let check_equal name expected actual to_string =
    if expected <> actual then
      Error
        (Printf.sprintf "DATA LOSS in %s: expected '%s', got '%s'" name
           (to_string expected) (to_string actual))
    else Ok ()

  let inject_vital_events base =
    let np = Gwdb.nb_of_persons base in
    let nf = Gwdb.nb_of_families base in
    (if np > 0 then
     let ip0 = Gwdb.iper_of_int 0 in
     let p0 = Gwdb.poi base ip0 in
     let bplace = Gwdb.insert_string base "Paris 75001" in
     let bnote = Gwdb.insert_string base "Born in 14th arrondissement" in
     let bsrc = Gwdb.insert_string base "Birth Certificate 1980-42" in
     let bap_place = Gwdb.insert_string base "Saint-Germain" in
     let bap_note = Gwdb.insert_string base "Godparents attended" in
     let bap_src = Gwdb.insert_string base "Parish Reg 1980" in
     let dplace = Gwdb.insert_string base "Lyon 69001" in
     let dnote = Gwdb.insert_string base "Peacefully at home" in
     let dsrc = Gwdb.insert_string base "Death Cert 2050-99" in
     let bur_place = Gwdb.insert_string base "Pere Lachaise" in
     let bur_note = Gwdb.insert_string base "Family vault" in
     let bur_src = Gwdb.insert_string base "Cemetery Register" in
     let bdate =
       Adef.Cdate
         (Adef.Dgreg
            ( { day = 12; month = 5; year = 1980; prec = Adef.Sure; delta = 0 },
              Adef.Dgregorian ))
     in
     let ddate =
       Def.Death
         ( Def.Unspecified,
           Adef.Cdate
             (Adef.Dgreg
                ( {
                    day = 1;
                    month = 1;
                    year = 2050;
                    prec = Adef.Sure;
                    delta = 0;
                  },
                  Adef.Dgregorian )) )
     in
     let burdate = Def.Buried (Adef.Ctext "2050-01-05") in
     let empty_istr = Gwdb.insert_string base "" in
     let b_event : (Gwdb.iper, Gwdb.istr) Def.gen_pers_event =
       {
         epers_name = Def.Epers_Birth;
         epers_date = bdate;
         epers_place = bplace;
         epers_reason = empty_istr;
         epers_note = bnote;
         epers_src = bsrc;
         epers_witnesses = [||];
       }
     in
     let bap_event : (Gwdb.iper, Gwdb.istr) Def.gen_pers_event =
       {
         epers_name = Def.Epers_Baptism;
         epers_date = Adef.Ctext "Spring 1980";
         epers_place = bap_place;
         epers_reason = empty_istr;
         epers_note = bap_note;
         epers_src = bap_src;
         epers_witnesses = [||];
       }
     in
     let d_event : (Gwdb.iper, Gwdb.istr) Def.gen_pers_event =
       {
         epers_name = Def.Epers_Death;
         epers_date =
           Adef.Cdate
             (Adef.Dgreg
                ( {
                    day = 1;
                    month = 1;
                    year = 2050;
                    prec = Adef.Sure;
                    delta = 0;
                  },
                  Adef.Dgregorian ));
         epers_place = dplace;
         epers_reason = empty_istr;
         epers_note = dnote;
         epers_src = dsrc;
         epers_witnesses = [||];
       }
     in
     let bur_event : (Gwdb.iper, Gwdb.istr) Def.gen_pers_event =
       {
         epers_name = Def.Epers_Burial;
         epers_date = Adef.Ctext "2050-01-05";
         epers_place = bur_place;
         epers_reason = empty_istr;
         epers_note = bur_note;
         epers_src = bur_src;
         epers_witnesses = [||];
       }
     in
     let other_pevents =
       List.filter
         (fun (e : (Gwdb.iper, Gwdb.istr) Def.gen_pers_event) ->
           e.epers_name <> Def.Epers_Birth
           && e.epers_name <> Def.Epers_Baptism
           && e.epers_name <> Def.Epers_Death
           && e.epers_name <> Def.Epers_Burial
           && e.epers_name <> Def.Epers_Cremation)
         (Gwdb.gen_person_of_person p0).pevents
     in
     let pevents =
       b_event :: bap_event :: d_event :: bur_event :: other_pevents
     in
     let gen_p0 =
       {
         (Gwdb.gen_person_of_person p0) with
         birth = bdate;
         birth_place = bplace;
         birth_note = bnote;
         birth_src = bsrc;
         baptism = Adef.Ctext "Spring 1980";
         baptism_place = bap_place;
         baptism_note = bap_note;
         baptism_src = bap_src;
         death = ddate;
         death_place = dplace;
         death_note = dnote;
         death_src = dsrc;
         burial = burdate;
         burial_place = bur_place;
         burial_note = bur_note;
         burial_src = bur_src;
         pevents;
       }
     in
     Gwdb.patch_person base ip0 gen_p0);
    (if nf > 0 then
     let ifam0 = Gwdb.ifam_of_int 0 in
     let f0 = Gwdb.foi base ifam0 in
     let mplace = Gwdb.insert_string base "Marseille 13001" in
     let mnote = Gwdb.insert_string base "Town hall civil union" in
     let msrc = Gwdb.insert_string base "Civil Marriage Register 2010-123" in
     let fsrc = Gwdb.insert_string base "Divorce Decree 2020" in
     let mdate =
       Adef.Cdate
         (Adef.Dgreg
            ( { day = 20; month = 6; year = 2010; prec = Adef.Sure; delta = 0 },
              Adef.Dgregorian ))
     in
     let empty_istr = Gwdb.insert_string base "" in
     let mar_event : (Gwdb.iper, Gwdb.istr) Def.gen_fam_event =
       {
         efam_name = Def.Efam_Marriage;
         efam_date = mdate;
         efam_place = mplace;
         efam_reason = empty_istr;
         efam_note = mnote;
         efam_src = msrc;
         efam_witnesses = [||];
       }
     in
     let div_event : (Gwdb.iper, Gwdb.istr) Def.gen_fam_event =
       {
         efam_name = Def.Efam_Divorce;
         efam_date = Adef.Ctext "2020-05-01";
         efam_place = empty_istr;
         efam_reason = empty_istr;
         efam_note = empty_istr;
         efam_src = fsrc;
         efam_witnesses = [||];
       }
     in
     let other_fevents =
       List.filter
         (fun (e : (Gwdb.iper, Gwdb.istr) Def.gen_fam_event) ->
           e.efam_name <> Def.Efam_Marriage && e.efam_name <> Def.Efam_Divorce)
         (Gwdb.gen_family_of_family f0).fevents
     in
     let gen_f0 =
       {
         (Gwdb.gen_family_of_family f0) with
         marriage = mdate;
         marriage_place = mplace;
         marriage_note = mnote;
         marriage_src = msrc;
         relation = Def.Married;
         divorce = Def.Divorced (Adef.Ctext "2020-05-01");
         fsources = fsrc;
         fevents = mar_event :: div_event :: other_fevents;
       }
     in
     Gwdb.patch_family base ifam0 gen_f0);
    Gwdb.commit_patches base

  let assert_vital_events base =
    let np = Gwdb.nb_of_persons base in
    let nf = Gwdb.nb_of_families base in
    let check_person () =
      if np = 0 then Ok ()
      else
        let ip0 = Gwdb.iper_of_int 0 in
        let p0 = Gwdb.poi base ip0 in
        let bplace = Gwdb.sou base (Gwdb.get_birth_place p0) in
        let bnote = Gwdb.sou base (Gwdb.get_birth_note p0) in
        let bsrc = Gwdb.sou base (Gwdb.get_birth_src p0) in
        let dplace = Gwdb.sou base (Gwdb.get_death_place p0) in
        let dnote = Gwdb.sou base (Gwdb.get_death_note p0) in
        let dsrc = Gwdb.sou base (Gwdb.get_death_src p0) in
        let bur_place = Gwdb.sou base (Gwdb.get_burial_place p0) in
        let exp_bdate =
          Adef.Cdate
            (Adef.Dgreg
               ( {
                   day = 12;
                   month = 5;
                   year = 1980;
                   prec = Adef.Sure;
                   delta = 0;
                 },
                 Adef.Dgregorian ))
        in
        let exp_ddate =
          Def.Death
            ( Def.Unspecified,
              Adef.Cdate
                (Adef.Dgreg
                   ( {
                       day = 1;
                       month = 1;
                       year = 2050;
                       prec = Adef.Sure;
                       delta = 0;
                     },
                     Adef.Dgregorian )) )
        in
        match check_field "person 0 birth_place" "Paris 75001" bplace with
        | Error _ as err -> err
        | Ok () -> (
            match
              check_field "person 0 birth_note" "Born in 14th arrondissement"
                bnote
            with
            | Error _ as err -> err
            | Ok () -> (
                match
                  check_field "person 0 birth_src" "Birth Certificate 1980-42"
                    bsrc
                with
                | Error _ as err -> err
                | Ok () -> (
                    match
                      check_field "person 0 death_place" "Lyon 69001" dplace
                    with
                    | Error _ as err -> err
                    | Ok () -> (
                        match
                          check_field "person 0 death_note" "Peacefully at home"
                            dnote
                        with
                        | Error _ as err -> err
                        | Ok () -> (
                            match
                              check_field "person 0 death_src"
                                "Death Cert 2050-99" dsrc
                            with
                            | Error _ as err -> err
                            | Ok () -> (
                                match
                                  check_field "person 0 burial_place"
                                    "Pere Lachaise" bur_place
                                with
                                | Error _ as err -> err
                                | Ok () -> (
                                    if Gwdb.get_birth p0 <> exp_bdate then
                                      Error "DATA LOSS in person 0 birth date"
                                    else if Gwdb.get_death p0 <> exp_ddate then
                                      Error
                                        "DATA LOSS in person 0 death \
                                         status/date"
                                    else
                                      match Gwdb.get_burial p0 with
                                      | Def.Buried (Adef.Ctext "2050-01-05") ->
                                          Ok ()
                                      | _ ->
                                          Error
                                            "DATA LOSS in person 0 burial date")
                                ))))))
    in
    let check_family () =
      if nf = 0 then Ok ()
      else
        let ifam0 = Gwdb.ifam_of_int 0 in
        let f0 = Gwdb.foi base ifam0 in
        let mplace = Gwdb.sou base (Gwdb.get_marriage_place f0) in
        let mnote = Gwdb.sou base (Gwdb.get_marriage_note f0) in
        let msrc = Gwdb.sou base (Gwdb.get_marriage_src f0) in
        let fsrc = Gwdb.sou base (Gwdb.get_fsources f0) in
        let exp_mdate =
          Adef.Cdate
            (Adef.Dgreg
               ( {
                   day = 20;
                   month = 6;
                   year = 2010;
                   prec = Adef.Sure;
                   delta = 0;
                 },
                 Adef.Dgregorian ))
        in
        match
          check_field "family 0 marriage_place" "Marseille 13001" mplace
        with
        | Error _ as err -> err
        | Ok () -> (
            match
              check_field "family 0 marriage_note" "Town hall civil union" mnote
            with
            | Error _ as err -> err
            | Ok () -> (
                match
                  check_field "family 0 marriage_src"
                    "Civil Marriage Register 2010-123" msrc
                with
                | Error _ as err -> err
                | Ok () -> (
                    match
                      check_field "family 0 fsources" "Divorce Decree 2020" fsrc
                    with
                    | Error _ as err -> err
                    | Ok () -> (
                        if Gwdb.get_marriage f0 <> exp_mdate then
                          Error "DATA LOSS in family 0 marriage date"
                        else if Gwdb.get_relation f0 <> Def.Married then
                          Error "DATA LOSS in family 0 relation kind"
                        else
                          match Gwdb.get_divorce f0 with
                          | Def.Divorced (Adef.Ctext "2020-05-01") -> Ok ()
                          | _ -> Error "DATA LOSS in family 0 divorce status")))
            )
    in
    match check_person () with
    | Error _ as err -> err
    | Ok () -> check_family ()

  let inject_identity base =
    let np = Gwdb.nb_of_persons base in
    (if np > 0 then
     let ip0 = Gwdb.iper_of_int 0 in
     let p0 = Gwdb.poi base ip0 in
     let fn = Gwdb.insert_string base "FixtureFN_0" in
     let sn = Gwdb.insert_string base "FixtureSN_0" in
     let pub = Gwdb.insert_string base "FixturePubName_0" in
     let q1 = Gwdb.insert_string base "FixtureQ1_0" in
     let q2 = Gwdb.insert_string base "FixtureQ2_0" in
     let a1 = Gwdb.insert_string base "FixtureAlias1_0" in
     let a2 = Gwdb.insert_string base "FixtureAlias2_0" in
     let fa = Gwdb.insert_string base "FixtureFAlias_0" in
     let sa = Gwdb.insert_string base "FixtureSAlias_0" in
     let curr_birth = (Gwdb.gen_person_of_person p0).birth in
     let birth =
       match curr_birth with
       | Adef.Cdate (Adef.Dgreg (d, _)) when d.year >= 1980 -> curr_birth
       | _ ->
           Adef.Cdate
             (Adef.Dgreg
                ( {
                    day = 1;
                    month = 1;
                    year = 1980;
                    prec = Adef.Sure;
                    delta = 0;
                  },
                  Adef.Dgregorian ))
     in
     let gen_p0 =
       {
         (Gwdb.gen_person_of_person p0) with
         first_name = fn;
         surname = sn;
         public_name = pub;
         qualifiers = [ q1; q2 ];
         aliases = [ a1; a2 ];
         first_names_aliases = [ fa ];
         surnames_aliases = [ sa ];
         sex = Def.Male;
         access = Def.Private;
         birth;
       }
     in
     Gwdb.patch_person base ip0 gen_p0);
    (if np > 1 then
     let ip1 = Gwdb.iper_of_int 1 in
     let p1 = Gwdb.poi base ip1 in
     let fn = Gwdb.insert_string base "FixtureFN_1" in
     let sn = Gwdb.insert_string base "FixtureSN_1" in
     let gen_p1 =
       {
         (Gwdb.gen_person_of_person p1) with
         first_name = fn;
         surname = sn;
         sex = Def.Female;
         access = Def.Public;
       }
     in
     Gwdb.patch_person base ip1 gen_p1);
    Gwdb.commit_patches base

  let assert_identity base =
    let np = Gwdb.nb_of_persons base in
    if np = 0 then Ok ()
    else
      let ip0 = Gwdb.iper_of_int 0 in
      let p0 = Gwdb.poi base ip0 in
      let fn0 = Gwdb.p_first_name base p0 in
      let sn0 = Gwdb.p_surname base p0 in
      let pub0 = Gwdb.sou base (Gwdb.get_public_name p0) in
      let quals0 = List.map (Gwdb.sou base) (Gwdb.get_qualifiers p0) in
      let aliases0 = List.map (Gwdb.sou base) (Gwdb.get_aliases p0) in
      let sex0 = Gwdb.get_sex p0 in
      let acc0 = Gwdb.get_access p0 in
      if fn0 <> "FixtureFN_0" || sn0 <> "FixtureSN_0" then
        Error (Printf.sprintf "DATA LOSS in person 0 name: got '%s %s'" fn0 sn0)
      else if pub0 <> "FixturePubName_0" then
        Error
          (Printf.sprintf "DATA LOSS in person 0 public name: got '%s'" pub0)
      else if quals0 <> [ "FixtureQ1_0"; "FixtureQ2_0" ] then
        Error "DATA LOSS in person 0 qualifiers"
      else if aliases0 <> [ "FixtureAlias1_0"; "FixtureAlias2_0" ] then
        Error "DATA LOSS in person 0 aliases"
      else if sex0 <> Def.Male then Error "DATA LOSS in person 0 sex"
      else if acc0 <> Def.Private then Error "DATA LOSS in person 0 access"
      else if
        np > 1
        &&
        let ip1 = Gwdb.iper_of_int 1 in
        let p1 = Gwdb.poi base ip1 in
        let fn1 = Gwdb.p_first_name base p1 in
        let sn1 = Gwdb.p_surname base p1 in
        let sex1 = Gwdb.get_sex p1 in
        let acc1 = Gwdb.get_access p1 in
        fn1 <> "FixtureFN_1" || sn1 <> "FixtureSN_1" || sex1 <> Def.Female
        || acc1 <> Def.Public
      then Error "DATA LOSS in person 1 identity attributes"
      else
        let occ0 = Gwdb.get_occ p0 in
        match Gwdb.person_of_key base "FixtureFN_0" "FixtureSN_0" occ0 with
        | Some found_ip when Gwdb.int_of_iper found_ip = 0 -> Ok ()
        | _ ->
            Error "DATA LOSS: person_of_key failed for FixtureFN_0 FixtureSN_0"

  let inject_topology base =
    let np = Gwdb.nb_of_persons base in
    let nf = Gwdb.nb_of_families base in
    if nf > 0 && np > 2 then (
      let ifam0 = Gwdb.ifam_of_int 0 in
      let f0 = Gwdb.foi base ifam0 in
      let fath = Gwdb.get_father f0 in
      let moth = Gwdb.get_mother f0 in
      let rec find_child i =
        if i >= np then Gwdb.iper_of_int (np - 1)
        else
          let ip = Gwdb.iper_of_int i in
          if ip <> fath && ip <> moth then ip else find_child (i + 1)
      in
      let child_ip = find_child 2 in
      let new_children = [| child_ip |] in
      Gwdb.patch_descend base ifam0 { Def.children = new_children };
      Gwdb.patch_ascend base child_ip
        { Def.parents = Some ifam0; consang = Adef.no_consang });
    Gwdb.commit_patches base

  let assert_topology base =
    let np = Gwdb.nb_of_persons base in
    let nf = Gwdb.nb_of_families base in
    if nf = 0 || np <= 2 then Ok ()
    else
      let ifam0 = Gwdb.ifam_of_int 0 in
      let f0 = Gwdb.foi base ifam0 in
      let fath = Gwdb.get_father f0 in
      let moth = Gwdb.get_mother f0 in
      let rec find_child i =
        if i >= np then Gwdb.iper_of_int (np - 1)
        else
          let ip = Gwdb.iper_of_int i in
          if ip <> fath && ip <> moth then ip else find_child (i + 1)
      in
      let child_ip = find_child 2 in
      let p_child = Gwdb.poi base child_ip in
      let children = Gwdb.get_children f0 in
      if not (Array.mem child_ip children) then
        Error "DATA LOSS in family 0 children array topology"
      else if Gwdb.get_parents p_child <> Some ifam0 then
        Error "DATA LOSS in child parent ascends topology"
      else Ok ()

  let inject_notes base =
    let np = Gwdb.nb_of_persons base in
    let nf = Gwdb.nb_of_families base in
    (if np > 0 then
     let ip0 = Gwdb.iper_of_int 0 in
     let p0 = Gwdb.poi base ip0 in
     let notes =
       Gwdb.insert_string base
         "Detailed biography with markdown: [[Alexandre/Dumas]] was a \
          celebrated author."
     in
     let psources =
       Gwdb.insert_string base "National Library Archives, Ref #4567"
     in
     let occ = Gwdb.insert_string base "Novelist & Playwright" in
     let gen_p0 =
       { (Gwdb.gen_person_of_person p0) with notes; psources; occupation = occ }
     in
     Gwdb.patch_person base ip0 gen_p0);
    (if nf > 0 then
     let ifam0 = Gwdb.ifam_of_int 0 in
     let f0 = Gwdb.foi base ifam0 in
     let comment =
       Gwdb.insert_string base
         "Family history record detailing transatlantic migration from \
          Normandy."
     in
     let origin_file = Gwdb.insert_string base "geneanet_import_suite.gw" in
     let gen_f0 =
       { (Gwdb.gen_family_of_family f0) with comment; origin_file }
     in
     Gwdb.patch_family base ifam0 gen_f0);
    Gwdb.commit_patches base

  let assert_notes base =
    let np = Gwdb.nb_of_persons base in
    let nf = Gwdb.nb_of_families base in
    let check_person () =
      if np = 0 then Ok ()
      else
        let ip0 = Gwdb.iper_of_int 0 in
        let p0 = Gwdb.poi base ip0 in
        let notes = Gwdb.sou base (Gwdb.get_notes p0) in
        let psources = Gwdb.sou base (Gwdb.get_psources p0) in
        let occ = Gwdb.sou base (Gwdb.get_occupation p0) in
        match
          check_field "person 0 notes"
            "Detailed biography with markdown: [[Alexandre/Dumas]] was a \
             celebrated author."
            notes
        with
        | Error _ as err -> err
        | Ok () -> (
            match
              check_field "person 0 psources"
                "National Library Archives, Ref #4567" psources
            with
            | Error _ as err -> err
            | Ok () ->
                check_field "person 0 occupation" "Novelist & Playwright" occ)
    in
    let check_family () =
      if nf = 0 then Ok ()
      else
        let ifam0 = Gwdb.ifam_of_int 0 in
        let f0 = Gwdb.foi base ifam0 in
        let comment = Gwdb.sou base (Gwdb.get_comment f0) in
        let origin = Gwdb.sou base (Gwdb.get_origin_file f0) in
        match
          check_field "family 0 comment"
            "Family history record detailing transatlantic migration from \
             Normandy."
            comment
        with
        | Error _ as err -> err
        | Ok () ->
            check_field "family 0 origin_file" "geneanet_import_suite.gw" origin
    in
    match check_person () with
    | Error _ as err -> err
    | Ok () -> check_family ()

  let inject_light base =
    let np = Gwdb.nb_of_persons base in
    let nf = Gwdb.nb_of_families base in
    let ip0 = Gwdb.iper_of_int 0 in
    let p0 = Gwdb.poi base ip0 in
    let occ0 = Gwdb.insert_string base "LightPatch_Occupation_0" in
    let bplace0 = Gwdb.insert_string base "Paris 75001" in
    let note0 = Gwdb.insert_string base "LightNotes_Person_0" in
    let empty_istr = Gwdb.insert_string base "" in
    let b_date =
      Adef.Cdate
        (Adef.Dgreg
           ( { day = 1; month = 1; year = 1990; prec = Adef.Sure; delta = 0 },
             Adef.Dgregorian ))
    in
    let b_event0 : (Gwdb.iper, Gwdb.istr) Def.gen_pers_event =
      {
        epers_name = Def.Epers_Birth;
        epers_date = b_date;
        epers_place = bplace0;
        epers_reason = empty_istr;
        epers_note = empty_istr;
        epers_src = empty_istr;
        epers_witnesses = [||];
      }
    in
    let other_pevents0 =
      List.filter
        (fun (e : (Gwdb.iper, Gwdb.istr) Def.gen_pers_event) ->
          e.epers_name <> Def.Epers_Birth)
        (Gwdb.gen_person_of_person p0).pevents
    in
    let gen_p0 =
      {
        (Gwdb.gen_person_of_person p0) with
        occupation = occ0;
        birth_place = bplace0;
        notes = note0;
        access = Def.Private;
        birth = b_date;
        pevents = b_event0 :: other_pevents0;
      }
    in
    Gwdb.patch_person base ip0 gen_p0;
    (if np > 1 then
     let ip1 = Gwdb.iper_of_int 1 in
     let p1 = Gwdb.poi base ip1 in
     let occ1 = Gwdb.insert_string base "LightPatch_Occupation_1" in
     let fn1 = Gwdb.insert_string base "LightFN_1" in
     let sn1 = Gwdb.insert_string base "LightSN_1" in
     let dplace1 = Gwdb.insert_string base "Lyon 69001" in
     let d_event1 : (Gwdb.iper, Gwdb.istr) Def.gen_pers_event =
       {
         epers_name = Def.Epers_Death;
         epers_date = Date.cdate_None;
         epers_place = dplace1;
         epers_reason = empty_istr;
         epers_note = empty_istr;
         epers_src = empty_istr;
         epers_witnesses = [||];
       }
     in
     let other_pevents1 =
       List.filter
         (fun (e : (Gwdb.iper, Gwdb.istr) Def.gen_pers_event) ->
           e.epers_name <> Def.Epers_Death)
         (Gwdb.gen_person_of_person p1).pevents
     in
     let gen_p1 =
       {
         (Gwdb.gen_person_of_person p1) with
         occupation = occ1;
         first_name = fn1;
         surname = sn1;
         death_place = dplace1;
         sex = Def.Female;
         pevents = d_event1 :: other_pevents1;
       }
     in
     Gwdb.patch_person base ip1 gen_p1);
    (if nf > 0 then
     let ifam0 = Gwdb.ifam_of_int 0 in
     let f0 = Gwdb.foi base ifam0 in
     let mplace = Gwdb.insert_string base "Marseille 13001" in
     let comment = Gwdb.insert_string base "LightFamComment_0" in
     let empty_istr = Gwdb.insert_string base "" in
     let mar_event : (Gwdb.iper, Gwdb.istr) Def.gen_fam_event =
       {
         efam_name = Def.Efam_Marriage;
         efam_date = Date.cdate_None;
         efam_place = mplace;
         efam_reason = empty_istr;
         efam_note = empty_istr;
         efam_src = empty_istr;
         efam_witnesses = [||];
       }
     in
     let gen_f0 =
       {
         (Gwdb.gen_family_of_family f0) with
         marriage_place = mplace;
         comment;
         relation = Def.Married;
         fevents = mar_event :: (Gwdb.gen_family_of_family f0).fevents;
       }
     in
     Gwdb.patch_family base ifam0 gen_f0);
    Gwdb.commit_patches base

  let assert_light base =
    let np = Gwdb.nb_of_persons base in
    let nf = Gwdb.nb_of_families base in
    let ip0 = Gwdb.iper_of_int 0 in
    let p0 = Gwdb.poi base ip0 in
    let occ0 = Gwdb.sou base (Gwdb.get_occupation p0) in
    let bplace0 = Gwdb.sou base (Gwdb.get_birth_place p0) in
    let note0 = Gwdb.sou base (Gwdb.get_notes p0) in
    let acc0 = Gwdb.get_access p0 in
    if occ0 <> "LightPatch_Occupation_0" then
      Error (Printf.sprintf "DATA LOSS in light patch: P[0] occ '%s'" occ0)
    else if bplace0 <> "Paris 75001" then
      Error
        (Printf.sprintf "DATA LOSS in light patch: P[0] birth_place '%s'"
           bplace0)
    else if note0 <> "LightNotes_Person_0" then
      Error (Printf.sprintf "DATA LOSS in light patch: P[0] notes '%s'" note0)
    else if acc0 <> Def.Private then
      Error "DATA LOSS in light patch: P[0] access"
    else if
      np > 1
      &&
      let ip1 = Gwdb.iper_of_int 1 in
      let p1 = Gwdb.poi base ip1 in
      let occ1 = Gwdb.sou base (Gwdb.get_occupation p1) in
      let fn1 = Gwdb.p_first_name base p1 in
      let sn1 = Gwdb.p_surname base p1 in
      let dplace1 = Gwdb.sou base (Gwdb.get_death_place p1) in
      let sex1 = Gwdb.get_sex p1 in
      occ1 <> "LightPatch_Occupation_1"
      || fn1 <> "LightFN_1" || sn1 <> "LightSN_1" || dplace1 <> "Lyon 69001"
      || sex1 <> Def.Female
    then Error "DATA LOSS in light patch: person 1 attributes"
    else if
      nf > 0
      &&
      let ifam0 = Gwdb.ifam_of_int 0 in
      let f0 = Gwdb.foi base ifam0 in
      let mplace = Gwdb.sou base (Gwdb.get_marriage_place f0) in
      let comment = Gwdb.sou base (Gwdb.get_comment f0) in
      let rel = Gwdb.get_relation f0 in
      mplace <> "Marseille 13001"
      || comment <> "LightFamComment_0"
      || rel <> Def.Married
    then Error "DATA LOSS in light patch: family 0 attributes"
    else Ok ()

  let inject_heavy base =
    let np = Gwdb.nb_of_persons base in
    let nf = Gwdb.nb_of_families base in
    (* Batch 1: Vital events and places across persons 0..9 *)
    let limit1 = min np 10 in
    for i = 0 to limit1 - 1 do
      let ip = Gwdb.iper_of_int i in
      let p = Gwdb.poi base ip in
      let bplace =
        Gwdb.insert_string base (Printf.sprintf "HeavyPlace_B_%d" i)
      in
      let dplace =
        Gwdb.insert_string base (Printf.sprintf "HeavyPlace_D_%d" i)
      in
      let bnote = Gwdb.insert_string base (Printf.sprintf "HeavyNote_B_%d" i) in
      let empty_istr = Gwdb.insert_string base "" in
      let b_date =
        Adef.Cdate
          (Adef.Dgreg
             ( {
                 day = 1;
                 month = 1;
                 year = 1990 + i;
                 prec = Adef.Sure;
                 delta = 0;
               },
               Adef.Dgregorian ))
      in
      let b_event : (Gwdb.iper, Gwdb.istr) Def.gen_pers_event =
        {
          epers_name = Def.Epers_Birth;
          epers_date = b_date;
          epers_place = bplace;
          epers_reason = empty_istr;
          epers_note = bnote;
          epers_src = empty_istr;
          epers_witnesses = [||];
        }
      in
      let d_event : (Gwdb.iper, Gwdb.istr) Def.gen_pers_event =
        {
          epers_name = Def.Epers_Death;
          epers_date = Date.cdate_None;
          epers_place = dplace;
          epers_reason = empty_istr;
          epers_note = empty_istr;
          epers_src = empty_istr;
          epers_witnesses = [||];
        }
      in
      let other_pevents =
        List.filter
          (fun (e : (Gwdb.iper, Gwdb.istr) Def.gen_pers_event) ->
            e.epers_name <> Def.Epers_Birth && e.epers_name <> Def.Epers_Death)
          (Gwdb.gen_person_of_person p).pevents
      in
      let gen_p =
        {
          (Gwdb.gen_person_of_person p) with
          birth_place = bplace;
          death_place = dplace;
          birth_note = bnote;
          birth = b_date;
          pevents = b_event :: d_event :: other_pevents;
        }
      in
      Gwdb.patch_person base ip gen_p
    done;
    Gwdb.commit_patches base;
    (* Batch 2: Identity, aliases, public name, sex, access across persons 0..4 *)
    let limit2 = min np 5 in
    for i = 0 to limit2 - 1 do
      let ip = Gwdb.iper_of_int i in
      let p = Gwdb.poi base ip in
      let ifn = Gwdb.insert_string base (Printf.sprintf "HeavyFN_%d" i) in
      let isn = Gwdb.insert_string base (Printf.sprintf "HeavySN_%d" i) in
      let ipub = Gwdb.insert_string base (Printf.sprintf "HeavyPub_%d" i) in
      let gen_p =
        {
          (Gwdb.gen_person_of_person p) with
          first_name = ifn;
          surname = isn;
          public_name = ipub;
          sex = (if i mod 2 = 0 then Def.Female else Def.Male);
          access = (if i mod 2 = 0 then Def.Private else Def.Public);
        }
      in
      Gwdb.patch_person base ip gen_p
    done;
    Gwdb.commit_patches base;
    (* Batch 3: Families, marriage, divorce, comment across families 0..4 *)
    let limit_f = min nf 5 in
    for i = 0 to limit_f - 1 do
      let ifam = Gwdb.ifam_of_int i in
      let f = Gwdb.foi base ifam in
      let mplace =
        Gwdb.insert_string base (Printf.sprintf "HeavyMarriagePlace_%d" i)
      in
      let comment =
        Gwdb.insert_string base (Printf.sprintf "HeavyFamComment_%d" i)
      in
      let empty_istr = Gwdb.insert_string base "" in
      let mar_event : (Gwdb.iper, Gwdb.istr) Def.gen_fam_event =
        {
          efam_name = Def.Efam_Marriage;
          efam_date = Date.cdate_None;
          efam_place = mplace;
          efam_reason = empty_istr;
          efam_note = empty_istr;
          efam_src = empty_istr;
          efam_witnesses = [||];
        }
      in
      let div_event : (Gwdb.iper, Gwdb.istr) Def.gen_fam_event =
        {
          efam_name = Def.Efam_Divorce;
          efam_date = Adef.Ctext "2022-01-01";
          efam_place = empty_istr;
          efam_reason = empty_istr;
          efam_note = empty_istr;
          efam_src = empty_istr;
          efam_witnesses = [||];
        }
      in
      let other_fevents =
        List.filter
          (fun (e : (Gwdb.iper, Gwdb.istr) Def.gen_fam_event) ->
            e.efam_name <> Def.Efam_Marriage && e.efam_name <> Def.Efam_Divorce)
          (Gwdb.gen_family_of_family f).fevents
      in
      let gen_f =
        {
          (Gwdb.gen_family_of_family f) with
          marriage_place = mplace;
          comment;
          relation = Def.Married;
          divorce = Def.Divorced (Adef.Ctext "2022-01-01");
          fevents = mar_event :: div_event :: other_fevents;
        }
      in
      Gwdb.patch_family base ifam gen_f
    done;
    Gwdb.commit_patches base;
    (* Batch 4: Multi-pass overwrites / notes across persons 0..19 *)
    let limit3 = min np 20 in
    for i = 0 to limit3 - 1 do
      let ip = Gwdb.iper_of_int i in
      let p = Gwdb.poi base ip in
      let iocc =
        Gwdb.insert_string base (Printf.sprintf "HeavyPatch_FinalOcc_%d" i)
      in
      let inote =
        Gwdb.insert_string base (Printf.sprintf "HeavyPatch_FinalNotes_%d" i)
      in
      let gen_p =
        { (Gwdb.gen_person_of_person p) with occupation = iocc; notes = inote }
      in
      Gwdb.patch_person base ip gen_p
    done;
    Gwdb.commit_patches base

  let assert_heavy base =
    let np = Gwdb.nb_of_persons base in
    let nf = Gwdb.nb_of_families base in
    let limit2 = min np 5 in
    let rec check_identity i =
      if i = limit2 then Ok ()
      else
        let ip = Gwdb.iper_of_int i in
        let p = Gwdb.poi base ip in
        let fn = Gwdb.p_first_name base p in
        let sn = Gwdb.p_surname base p in
        let pub = Gwdb.sou base (Gwdb.get_public_name p) in
        let sex = Gwdb.get_sex p in
        let acc = Gwdb.get_access p in
        let exp_fn = Printf.sprintf "HeavyFN_%d" i in
        let exp_sn = Printf.sprintf "HeavySN_%d" i in
        let exp_pub = Printf.sprintf "HeavyPub_%d" i in
        let exp_sex = if i mod 2 = 0 then Def.Female else Def.Male in
        let exp_acc = if i mod 2 = 0 then Def.Private else Def.Public in
        if fn <> exp_fn || sn <> exp_sn then
          Error
            (Printf.sprintf "DATA LOSS in heavy patch: P[%d] name '%s %s'" i fn
               sn)
        else if pub <> exp_pub then
          Error
            (Printf.sprintf "DATA LOSS in heavy patch: P[%d] public name '%s'" i
               pub)
        else if sex <> exp_sex then
          Error (Printf.sprintf "DATA LOSS in heavy patch: P[%d] sex" i)
        else if acc <> exp_acc then
          Error (Printf.sprintf "DATA LOSS in heavy patch: P[%d] access" i)
        else
          let occ = Gwdb.get_occ p in
          match Gwdb.person_of_key base fn sn occ with
          | Some found_ip when Gwdb.int_of_iper found_ip = i ->
              check_identity (i + 1)
          | _ ->
              Error
                (Printf.sprintf
                   "DATA LOSS: person_of_key failed for P[%d] '%s %s'" i fn sn)
    in
    let limit_f = min nf 5 in
    let rec check_families i =
      if i = limit_f then Ok ()
      else
        let ifam = Gwdb.ifam_of_int i in
        let f = Gwdb.foi base ifam in
        let mplace = Gwdb.sou base (Gwdb.get_marriage_place f) in
        let comment = Gwdb.sou base (Gwdb.get_comment f) in
        let rel = Gwdb.get_relation f in
        let exp_mplace = Printf.sprintf "HeavyMarriagePlace_%d" i in
        let exp_comment = Printf.sprintf "HeavyFamComment_%d" i in
        if mplace <> exp_mplace then
          Error
            (Printf.sprintf
               "DATA LOSS in heavy patch: F[%d] marriage_place '%s'" i mplace)
        else if comment <> exp_comment then
          Error
            (Printf.sprintf "DATA LOSS in heavy patch: F[%d] comment '%s'" i
               comment)
        else if rel <> Def.Married then
          Error (Printf.sprintf "DATA LOSS in heavy patch: F[%d] relation" i)
        else
          match Gwdb.get_divorce f with
          | Def.Divorced (Adef.Ctext "2022-01-01") -> check_families (i + 1)
          | _ ->
              Error (Printf.sprintf "DATA LOSS in heavy patch: F[%d] divorce" i)
    in
    let limit3 = min np 20 in
    let rec check_overwrites i =
      if i = limit3 then Ok ()
      else
        let ip = Gwdb.iper_of_int i in
        let p = Gwdb.poi base ip in
        let occ = Gwdb.sou base (Gwdb.get_occupation p) in
        let note = Gwdb.sou base (Gwdb.get_notes p) in
        let exp_occ = Printf.sprintf "HeavyPatch_FinalOcc_%d" i in
        let exp_note = Printf.sprintf "HeavyPatch_FinalNotes_%d" i in
        if occ <> exp_occ then
          Error
            (Printf.sprintf "DATA LOSS in heavy patch: P[%d] occ '%s'" i occ)
        else if note <> exp_note then
          Error
            (Printf.sprintf "DATA LOSS in heavy patch: P[%d] notes '%s'" i note)
        else check_overwrites (i + 1)
    in
    match check_identity 0 with
    | Error _ as err -> err
    | Ok () -> (
        match check_families 0 with
        | Error _ as err -> err
        | Ok () -> check_overwrites 0)

  let inject_corrupt base =
    let np = Gwdb.nb_of_persons base in
    let nf = Gwdb.nb_of_families base in
    if np > 0 then (
      let ip0 = Gwdb.iper_of_int 0 in
      let p0 = Gwdb.poi base ip0 in
      let gen_p0 = { (Gwdb.gen_person_of_person p0) with occ = -1 } in
      Gwdb.patch_person base ip0 gen_p0;
      (if nf > 0 then
       let ifam0 = Gwdb.ifam_of_int 0 in
       let f0 = Gwdb.foi base ifam0 in
       let empty_istr = Gwdb.insert_string base "" in
       let paris_istr = Gwdb.insert_string base "Paris" in
       let div_event : (Gwdb.iper, Gwdb.istr) Def.gen_fam_event =
         {
           efam_name = Def.Efam_Divorce;
           efam_date =
             Adef.Cdate
               (Adef.Dgreg
                  ( {
                      day = 1;
                      month = 1;
                      year = 2000;
                      prec = Adef.Sure;
                      delta = 0;
                    },
                    Adef.Dgregorian ));
           efam_place = paris_istr;
           efam_reason = empty_istr;
           efam_note = empty_istr;
           efam_src = empty_istr;
           efam_witnesses = [||];
         }
       in
       let gen_f0 =
         {
           (Gwdb.gen_family_of_family f0) with
           fevents = div_event :: (Gwdb.gen_family_of_family f0).fevents;
           divorce = Def.NotDivorced;
         }
       in
       Gwdb.patch_family base ifam0 gen_f0);
      Gwdb.commit_patches base)

  let assert_corrupt base =
    let np = Gwdb.nb_of_persons base in
    let nf = Gwdb.nb_of_families base in
    if np > 0 then
      let ip0 = Gwdb.iper_of_int 0 in
      let p0 = Gwdb.poi base ip0 in
      let occ0 = Gwdb.get_occ p0 in
      if not (Occurrence_number.is_valid occ0) then
        Error
          (Printf.sprintf
             "CORRUPT FIX FAILED: person 0 still has invalid occurrence number \
              %d"
             occ0)
      else if nf > 0 then
        let ifam0 = Gwdb.ifam_of_int 0 in
        let f0 = Gwdb.foi base ifam0 in
        match Gwdb.get_divorce f0 with
        | Def.Divorced _ -> Ok ()
        | Def.NotDivorced ->
            Error
              "CORRUPT FIX FAILED: family 0 divorce was not reconciled from \
               fevents"
        | _ -> Ok ()
      else Ok ()
    else Ok ()

  let create_scenario bdir mode =
    Io.with_base bdir (fun base ->
        let np = Gwdb.nb_of_persons base in
        if np = 0 then
          Error "Cannot create patch scenario on empty database (0 persons)"
        else (
          (match mode with
          | Light ->
              inject_light base;
              Printf.printf "PATCH_SCENARIO_CREATED: mode=light\n"
          | Heavy ->
              inject_heavy base;
              Printf.printf "PATCH_SCENARIO_CREATED: mode=heavy\n"
          | Vital_events ->
              inject_vital_events base;
              Printf.printf "PATCH_SCENARIO_CREATED: mode=vital_events\n"
          | Identity ->
              inject_identity base;
              Printf.printf "PATCH_SCENARIO_CREATED: mode=identity\n"
          | Topology ->
              inject_topology base;
              Printf.printf "PATCH_SCENARIO_CREATED: mode=topology\n"
          | Notes ->
              inject_notes base;
              Printf.printf "PATCH_SCENARIO_CREATED: mode=notes\n"
          | Full ->
              inject_vital_events base;
              inject_identity base;
              inject_topology base;
              inject_notes base;
              Printf.printf "PATCH_SCENARIO_CREATED: mode=full\n"
          | Corrupt ->
              inject_corrupt base;
              Printf.printf "PATCH_SCENARIO_CREATED: mode=corrupt\n");
          Ok ()))

  let assert_preserved bdir mode =
    Io.with_base bdir (fun base ->
        let np = Gwdb.nb_of_persons base in
        if np = 0 then
          Error "Cannot assert preserved on empty database (0 persons)"
        else
          let res =
            match mode with
            | Light -> assert_light base
            | Heavy -> assert_heavy base
            | Vital_events -> assert_vital_events base
            | Identity -> assert_identity base
            | Topology -> assert_topology base
            | Notes -> assert_notes base
            | Corrupt -> assert_corrupt base
            | Full -> (
                match assert_vital_events base with
                | Error _ as err -> err
                | Ok () -> (
                    match assert_identity base with
                    | Error _ as err -> err
                    | Ok () -> (
                        match assert_topology base with
                        | Error _ as err -> err
                        | Ok () -> assert_notes base)))
          in
          match res with
          | Ok () ->
              Printf.printf "ASSERT_PRESERVED_OK: mode=%s\n"
                (string_of_scenario_mode mode);
              Ok ()
          | Error _ as err -> err)
end

module Cli : sig
  val run : string array -> unit
end = struct
  type command =
    | Create_scenario of { path : string; mode : scenario_mode }
    | Assert_preserved of { path : string; mode : scenario_mode }
    | Patch_occupation of { path : string; iper : int; occ : string }
    | Patch_name of {
        path : string;
        iper : int;
        first_name : string;
        surname : string;
      }

  let opt_arg argv idx default =
    if Array.length argv > idx then argv.(idx) else default

  let opt_int_arg argv idx default =
    if Array.length argv > idx then
      try int_of_string argv.(idx) with Failure _ -> default
    else default

  let print_usage prog =
    Printf.eprintf
      "Usage: %s <command> <path> [options]\n\n\
       Commands:\n\
      \  create_scenario <path> [mode]             Generate test patch scenario\n\
      \    Modes: light, heavy, vital_events, identity, topology, notes, full, \
       corrupt (default: light)\n\
      \  assert_preserved <path> [mode]            Assert patched entities \
       were preserved\n\
      \    Modes: light, heavy, vital_events, identity, topology, notes, full, \
       corrupt (default: light)\n\
      \  patch_occupation <path> [iper] [occ]      Patch occupation for a \
       person (default iper=0)\n\
      \  patch_name <path> [iper] [fn] [sn]        Patch first name and \
       surname (default iper=0)\n"
      prog

  let parse argv =
    if Array.length argv < 2 then Error "missing_args"
    else
      let cmd = argv.(1) in
      if cmd = "--help" || cmd = "-h" || cmd = "help" then Error "help"
      else if Array.length argv < 3 then Error "missing_path"
      else
        let path = argv.(2) in
        match cmd with
        | "create_scenario" | "create_patches" -> (
            let mode_str = opt_arg argv 3 "light" in
            match scenario_mode_of_string mode_str with
            | Ok mode -> Ok (Create_scenario { path; mode })
            | Error err -> Error err)
        | "assert_preserved" -> (
            let mode_str = opt_arg argv 3 "light" in
            match scenario_mode_of_string mode_str with
            | Ok mode -> Ok (Assert_preserved { path; mode })
            | Error err -> Error err)
        | "patch_occupation" | "patch" ->
            let iper = opt_int_arg argv 3 0 in
            let occ = opt_arg argv 4 "Patched" in
            Ok (Patch_occupation { path; iper; occ })
        | "patch_name" ->
            let iper = opt_int_arg argv 3 0 in
            let first_name = opt_arg argv 4 "NewFirst" in
            let surname = opt_arg argv 5 "NewSurname" in
            Ok (Patch_name { path; iper; first_name; surname })
        | other -> Error ("unknown_cmd:" ^ other)

  let dispatch = function
    | Create_scenario { path; mode } -> (
        match Patch.create_scenario path mode with
        | Ok () -> ()
        | Error err ->
            Printf.eprintf "Create scenario failed: %s\n" err;
            exit 1)
    | Assert_preserved { path; mode } -> (
        match Patch.assert_preserved path mode with
        | Ok () -> ()
        | Error err ->
            Printf.eprintf "Assert preserved failed: %s\n" err;
            exit 1)
    | Patch_occupation { path; iper; occ } ->
        Patch.apply_occupation path iper occ
    | Patch_name { path; iper; first_name; surname } ->
        Patch.apply_name path iper first_name surname

  let run argv =
    match parse argv with
    | Error "help" ->
        print_usage argv.(0);
        exit 0
    | Error "missing_args" ->
        print_usage argv.(0);
        exit 1
    | Error "missing_path" ->
        Printf.eprintf "Error: Missing required database path.\n\n";
        print_usage argv.(0);
        exit 1
    | Error err when String.starts_with ~prefix:"unknown_cmd:" err ->
        let cmd = String.sub err 12 (String.length err - 12) in
        Printf.eprintf "Unknown command: %s\n\n" cmd;
        print_usage argv.(0);
        exit 1
    | Error err ->
        Printf.eprintf "Error: %s\n" err;
        exit 1
    | Ok cmd -> dispatch cmd
end
