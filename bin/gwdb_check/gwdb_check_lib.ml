(** Low-level database comparison, structural diffing, and equivalence checking. *)

module Io : sig
  val with_secure_in_bin : string -> (in_channel -> 'a) -> 'a
  val with_base : string -> (Gwdb.base -> 'a) -> 'a
end = struct
  let with_secure_in_bin path f =
    let ic = Secure.open_in_bin path in
    Fun.protect ~finally:(fun () -> close_in ic) (fun () -> f ic)

  let with_base bdir f =
    let base_parent = Filename.dirname bdir in
    Secure.set_base_dir base_parent;
    Secure.add_assets base_parent;
    let base = Gwdb.open_base bdir in
    Gwdb.set_fpoi_cache base false;
    Fun.protect ~finally:(fun () -> Gwdb.close_base base) (fun () -> f base)
end

module Diff : sig
  type diff_result =
    | Equivalent
    | Count_mismatch of {
        persons1 : int;
        persons2 : int;
        families1 : int;
        families2 : int;
      }
    | Content_mismatch of { person_diffs : int; family_diffs : int }

  val is_equivalent : diff_result -> bool
  val compare_bases : string -> string -> diff_result
  val compare_nldb : string -> string -> (unit, string) result
  val verify_access_diff : string -> string -> (unit, string) result
end = struct
  type diff_result =
    | Equivalent
    | Count_mismatch of {
        persons1 : int;
        persons2 : int;
        families1 : int;
        families2 : int;
      }
    | Content_mismatch of { person_diffs : int; family_diffs : int }

  let is_equivalent = function
    | Equivalent -> true
    | Count_mismatch _ | Content_mismatch _ -> false

  let string_of_access = function
    | Def.Public -> "public"
    | Def.Private -> "private"
    | Def.IfTitles -> "iftitles"

  let string_of_nldb_page = function
    | Def.NLDB.PgInd ip -> Printf.sprintf "PgInd(%d)" (Gwdb.int_of_iper ip)
    | Def.NLDB.PgFam ifam -> Printf.sprintf "PgFam(%d)" (Gwdb.int_of_ifam ifam)
    | Def.NLDB.PgNotes -> "PgNotes"
    | Def.NLDB.PgMisc s -> Printf.sprintf "PgMisc(%s)" s
    | Def.NLDB.PgWizard s -> Printf.sprintf "PgWizard(%s)" s

  let equal_arrays eq arr1 arr2 =
    Array.length arr1 = Array.length arr2 && Array.for_all2 eq arr1 arr2

  let equal_ipers arr1 arr2 = equal_arrays ( = ) arr1 arr2
  let equal_ifams arr1 arr2 = equal_arrays ( = ) arr1 arr2

  let equal_title_names base1 base2 tn1 tn2 =
    match (tn1, tn2) with
    | Def.Tmain, Def.Tmain | Def.Tnone, Def.Tnone -> true
    | Def.Tname s1, Def.Tname s2 -> Gwdb.sou base1 s1 = Gwdb.sou base2 s2
    | _ -> false

  let equal_titles base1 base2 t1 t2 =
    equal_title_names base1 base2 t1.Def.t_name t2.Def.t_name
    && Gwdb.sou base1 t1.Def.t_ident = Gwdb.sou base2 t2.Def.t_ident
    && Gwdb.sou base1 t1.Def.t_place = Gwdb.sou base2 t2.Def.t_place
    && t1.Def.t_date_start = t2.Def.t_date_start
    && t1.Def.t_date_end = t2.Def.t_date_end
    && t1.Def.t_nth = t2.Def.t_nth

  let equal_title_lists base1 base2 l1 l2 =
    List.equal (equal_titles base1 base2) l1 l2

  let equal_pevents base1 base2 pe1 pe2 =
    Gwdb.get_pevent_name pe1 = Gwdb.get_pevent_name pe2
    && Gwdb.get_pevent_date pe1 = Gwdb.get_pevent_date pe2
    && Gwdb.sou base1 (Gwdb.get_pevent_place pe1)
       = Gwdb.sou base2 (Gwdb.get_pevent_place pe2)
    && Gwdb.sou base1 (Gwdb.get_pevent_note pe1)
       = Gwdb.sou base2 (Gwdb.get_pevent_note pe2)
    && Gwdb.sou base1 (Gwdb.get_pevent_src pe1)
       = Gwdb.sou base2 (Gwdb.get_pevent_src pe2)
    && Gwdb.get_pevent_witnesses pe1 = Gwdb.get_pevent_witnesses pe2

  let equal_pevent_lists base1 base2 l1 l2 =
    List.equal (equal_pevents base1 base2) l1 l2

  let equal_fevents base1 base2 fe1 fe2 =
    Gwdb.get_fevent_name fe1 = Gwdb.get_fevent_name fe2
    && Gwdb.get_fevent_date fe1 = Gwdb.get_fevent_date fe2
    && Gwdb.sou base1 (Gwdb.get_fevent_place fe1)
       = Gwdb.sou base2 (Gwdb.get_fevent_place fe2)
    && Gwdb.sou base1 (Gwdb.get_fevent_note fe1)
       = Gwdb.sou base2 (Gwdb.get_fevent_note fe2)
    && Gwdb.sou base1 (Gwdb.get_fevent_src fe1)
       = Gwdb.sou base2 (Gwdb.get_fevent_src fe2)
    && Gwdb.get_fevent_witnesses fe1 = Gwdb.get_fevent_witnesses fe2

  let equal_fevent_lists base1 base2 l1 l2 =
    List.equal (equal_fevents base1 base2) l1 l2

  let equal_string_lists base1 base2 l1 l2 =
    List.equal (fun s1 s2 -> Gwdb.sou base1 s1 = Gwdb.sou base2 s2) l1 l2

  let compare_single_person base1 base2 i person_diffs =
    let ip = Gwdb.iper_of_int i in
    let p1 = Gwdb.poi base1 ip in
    let p2 = Gwdb.poi base2 ip in
    let fn1 = Gwdb.p_first_name base1 p1 in
    let fn2 = Gwdb.p_first_name base2 p2 in
    let sn1 = Gwdb.p_surname base1 p1 in
    let sn2 = Gwdb.p_surname base2 p2 in
    let occ1 = Gwdb.get_occ p1 in
    let occ2 = Gwdb.get_occ p2 in
    let sex1 = Gwdb.get_sex p1 in
    let sex2 = Gwdb.get_sex p2 in
    let occupation1 = Gwdb.sou base1 (Gwdb.get_occupation p1) in
    let occupation2 = Gwdb.sou base2 (Gwdb.get_occupation p2) in
    if
      fn1 <> fn2 || sn1 <> sn2 || occ1 <> occ2 || sex1 <> sex2
      || occupation1 <> occupation2
    then (
      incr person_diffs;
      if !person_diffs <= 10 then
        Printf.eprintf
          "  Mismatch person %d: '%s %s' (occ=%d, occ='%s') vs '%s %s' \
           (occ=%d, occ='%s')\n"
          i fn1 sn1 occ1 occupation1 fn2 sn2 occ2 occupation2)
    else
      let birth1 = Gwdb.get_birth p1 in
      let birth2 = Gwdb.get_birth p2 in
      let bplace1 = Gwdb.sou base1 (Gwdb.get_birth_place p1) in
      let bplace2 = Gwdb.sou base2 (Gwdb.get_birth_place p2) in
      let death1 = Gwdb.get_death p1 in
      let death2 = Gwdb.get_death p2 in
      let dplace1 = Gwdb.sou base1 (Gwdb.get_death_place p1) in
      let dplace2 = Gwdb.sou base2 (Gwdb.get_death_place p2) in
      if
        birth1 <> birth2 || bplace1 <> bplace2 || death1 <> death2
        || dplace1 <> dplace2
      then (
        incr person_diffs;
        if !person_diffs <= 10 then
          Printf.eprintf "  Mismatch dates/places person %d (%s %s)\n" i fn1 sn1)
      else
        let par1 = Gwdb.get_parents p1 in
        let par2 = Gwdb.get_parents p2 in
        let fams1 = Gwdb.get_family p1 in
        let fams2 = Gwdb.get_family p2 in
        if par1 <> par2 || not (equal_ifams fams1 fams2) then (
          incr person_diffs;
          if !person_diffs <= 10 then
            Printf.eprintf "  Mismatch lineage/unions person %d (%s %s)\n" i fn1
              sn1)
        else
          let consang1 = Gwdb.get_consang p1 in
          let consang2 = Gwdb.get_consang p2 in
          if consang1 <> consang2 then (
            incr person_diffs;
            if !person_diffs <= 10 then
              Printf.eprintf "  Mismatch consang person %d (%s %s): %s vs %s\n"
                i fn1 sn1
                (string_of_float (Adef.float_of_fix consang1))
                (string_of_float (Adef.float_of_fix consang2)))
          else
            let notes1 = Gwdb.sou base1 (Gwdb.get_notes p1) in
            let notes2 = Gwdb.sou base2 (Gwdb.get_notes p2) in
            if notes1 <> notes2 then (
              incr person_diffs;
              if !person_diffs <= 10 then
                Printf.eprintf "  Mismatch notes person %d (%s %s)\n" i fn1 sn1)
            else
              let titles1 = Gwdb.get_titles p1 in
              let titles2 = Gwdb.get_titles p2 in
              let fna1 = Gwdb.get_first_names_aliases p1 in
              let fna2 = Gwdb.get_first_names_aliases p2 in
              let sna1 = Gwdb.get_surnames_aliases p1 in
              let sna2 = Gwdb.get_surnames_aliases p2 in
              if
                (not (equal_title_lists base1 base2 titles1 titles2))
                || (not (equal_string_lists base1 base2 fna1 fna2))
                || not (equal_string_lists base1 base2 sna1 sna2)
              then (
                incr person_diffs;
                if !person_diffs <= 10 then
                  Printf.eprintf "  Mismatch titles/aliases person %d (%s %s)\n"
                    i fn1 sn1)
              else
                let pevents1 = Gwdb.get_pevents p1 in
                let pevents2 = Gwdb.get_pevents p2 in
                if not (equal_pevent_lists base1 base2 pevents1 pevents2) then (
                  incr person_diffs;
                  if !person_diffs <= 10 then
                    Printf.eprintf "  Mismatch pevents person %d (%s %s)\n" i
                      fn1 sn1)
                else
                  let acc1 = Gwdb.get_access p1 in
                  let acc2 = Gwdb.get_access p2 in
                  if acc1 <> acc2 then (
                    incr person_diffs;
                    if !person_diffs <= 10 then
                      Printf.eprintf
                        "  Mismatch access person %d (%s %s): %s vs %s\n" i fn1
                        sn1 (string_of_access acc1) (string_of_access acc2))

  let compare_persons base1 base2 np =
    let person_diffs = ref 0 in
    Gwdb.load_persons_array base1;
    Gwdb.load_persons_array base2;
    Gwdb.load_strings_array base1;
    Gwdb.load_strings_array base2;
    Gwdb.load_ascends_array base1;
    Gwdb.load_ascends_array base2;
    Gwdb.load_unions_array base1;
    Gwdb.load_unions_array base2;
    Fun.protect
      ~finally:(fun () ->
        Gwdb.clear_persons_array base1;
        Gwdb.clear_persons_array base2;
        Gwdb.clear_strings_array base1;
        Gwdb.clear_strings_array base2;
        Gwdb.clear_ascends_array base1;
        Gwdb.clear_ascends_array base2;
        Gwdb.clear_unions_array base1;
        Gwdb.clear_unions_array base2)
      (fun () ->
        for i = 0 to np - 1 do
          compare_single_person base1 base2 i person_diffs
        done);
    !person_diffs

  let compare_single_family base1 base2 i family_diffs =
    let ifam = Gwdb.ifam_of_int i in
    let f1 = Gwdb.foi base1 ifam in
    let f2 = Gwdb.foi base2 ifam in
    let fath1 = Gwdb.get_father f1 in
    let fath2 = Gwdb.get_father f2 in
    let moth1 = Gwdb.get_mother f1 in
    let moth2 = Gwdb.get_mother f2 in
    if fath1 <> fath2 || moth1 <> moth2 then (
      incr family_diffs;
      if !family_diffs <= 10 then
        Printf.eprintf "  Mismatch parents family %d\n" i)
    else
      let ch1 = Gwdb.get_children f1 in
      let ch2 = Gwdb.get_children f2 in
      if not (equal_ipers ch1 ch2) then (
        incr family_diffs;
        if !family_diffs <= 10 then
          Printf.eprintf "  Mismatch children family %d: count %d vs %d\n" i
            (Array.length ch1) (Array.length ch2))
      else
        let mar1 = Gwdb.get_marriage f1 in
        let mar2 = Gwdb.get_marriage f2 in
        let mar_place1 = Gwdb.sou base1 (Gwdb.get_marriage_place f1) in
        let mar_place2 = Gwdb.sou base2 (Gwdb.get_marriage_place f2) in
        let rel1 = Gwdb.get_relation f1 in
        let rel2 = Gwdb.get_relation f2 in
        let div1 = Gwdb.get_divorce f1 in
        let div2 = Gwdb.get_divorce f2 in
        if
          mar1 <> mar2 || mar_place1 <> mar_place2 || rel1 <> rel2
          || div1 <> div2
        then (
          incr family_diffs;
          if !family_diffs <= 10 then
            Printf.eprintf "  Mismatch marriage/relation family %d\n" i)
        else
          let comment1 = Gwdb.sou base1 (Gwdb.get_comment f1) in
          let comment2 = Gwdb.sou base2 (Gwdb.get_comment f2) in
          if comment1 <> comment2 then (
            incr family_diffs;
            if !family_diffs <= 10 then
              Printf.eprintf "  Mismatch comment family %d\n" i)
          else
            let fevents1 = Gwdb.get_fevents f1 in
            let fevents2 = Gwdb.get_fevents f2 in
            if not (equal_fevent_lists base1 base2 fevents1 fevents2) then (
              incr family_diffs;
              if !family_diffs <= 10 then
                Printf.eprintf "  Mismatch fevents family %d\n" i)

  let compare_families base1 base2 nf =
    let family_diffs = ref 0 in
    Gwdb.load_families_array base1;
    Gwdb.load_families_array base2;
    Gwdb.load_couples_array base1;
    Gwdb.load_couples_array base2;
    Gwdb.load_descends_array base1;
    Gwdb.load_descends_array base2;
    Gwdb.load_strings_array base1;
    Gwdb.load_strings_array base2;
    Fun.protect
      ~finally:(fun () ->
        Gwdb.clear_families_array base1;
        Gwdb.clear_families_array base2;
        Gwdb.clear_couples_array base1;
        Gwdb.clear_couples_array base2;
        Gwdb.clear_descends_array base1;
        Gwdb.clear_descends_array base2;
        Gwdb.clear_strings_array base1;
        Gwdb.clear_strings_array base2)
      (fun () ->
        for i = 0 to nf - 1 do
          compare_single_family base1 base2 i family_diffs
        done);
    !family_diffs

  let compare_bases bdir1 bdir2 =
    Io.with_base bdir1 (fun base1 ->
        Io.with_base bdir2 (fun base2 ->
            Gwdb.set_fpoi_cache base1 false;
            Gwdb.set_fpoi_cache base2 false;
            let np1 = Gwdb.nb_of_persons base1 in
            let np2 = Gwdb.nb_of_persons base2 in
            let nf1 = Gwdb.nb_of_families base1 in
            let nf2 = Gwdb.nb_of_families base2 in
            if np1 <> np2 || nf1 <> nf2 then (
              if np1 <> np2 then
                Printf.eprintf "Person count mismatch: base1=%d, base2=%d\n" np1
                  np2;
              if nf1 <> nf2 then
                Printf.eprintf "Family count mismatch: base1=%d, base2=%d\n" nf1
                  nf2;
              Count_mismatch
                {
                  persons1 = np1;
                  persons2 = np2;
                  families1 = nf1;
                  families2 = nf2;
                })
            else
              let person_diffs = compare_persons base1 base2 np1 in
              let family_diffs = compare_families base1 base2 nf1 in
              let total_diffs = person_diffs + family_diffs in
              if total_diffs = 0 then (
                Printf.printf "Structural diff: databases are equivalent.\n";
                Equivalent)
              else (
                Printf.eprintf
                  "Structural diff failed: %d person differences, %d family \
                   differences found.\n"
                  person_diffs family_diffs;
                Content_mismatch { person_diffs; family_diffs })))

  let compare_nldb bdir1 bdir2 =
    Io.with_base bdir1 (fun base1 ->
        Io.with_base bdir2 (fun base2 ->
            let nldb1 = Gwdb.read_nldb base1 in
            let nldb2 = Gwdb.read_nldb base2 in
            let normalize db =
              List.sort
                (fun (p1, _) (p2, _) ->
                  compare (string_of_nldb_page p1) (string_of_nldb_page p2))
                db
            in
            let norm1 = normalize nldb1 in
            let norm2 = normalize nldb2 in
            if norm1 = norm2 then Ok ()
            else
              let len1 = List.length norm1 in
              let len2 = List.length norm2 in
              Error
                (Printf.sprintf
                   "NLDB logical mismatch: base1 has %d entries, base2 has %d \
                    entries"
                   len1 len2)))

  let verify_access_diff bdir1 bdir2 =
    Io.with_base bdir1 (fun base_gnt ->
        Io.with_base bdir2 (fun base_new ->
            Gwdb.set_fpoi_cache base_gnt false;
            Gwdb.set_fpoi_cache base_new false;
            Gwdb.load_persons_array base_gnt;
            Gwdb.load_persons_array base_new;
            Gwdb.load_strings_array base_gnt;
            Gwdb.load_strings_array base_new;
            Fun.protect
              ~finally:(fun () ->
                Gwdb.clear_persons_array base_gnt;
                Gwdb.clear_persons_array base_new;
                Gwdb.clear_strings_array base_gnt;
                Gwdb.clear_strings_array base_new)
              (fun () ->
                let np = Gwdb.nb_of_persons base_gnt in
                let np_new = Gwdb.nb_of_persons base_new in
                if np <> np_new then
                  Error
                    (Printf.sprintf "Person count mismatch: gnt=%d, new=%d" np
                       np_new)
                else
                  let diffs = ref 0 in
                  for i = 0 to np - 1 do
                    let ip = Gwdb.iper_of_int i in
                    let p_gnt = Gwdb.poi base_gnt ip in
                    let p_new = Gwdb.poi base_new ip in
                    let acc_gnt = Gwdb.get_access p_gnt in
                    let acc_new = Gwdb.get_access p_new in
                    if acc_gnt <> acc_new then (
                      incr diffs;
                      if !diffs <= 10 then
                        Printf.eprintf
                          "  [ACCESS DIFF] P[%d] %s %s: gnt=%s, new=%s\n" i
                          (Gwdb.p_first_name base_gnt p_gnt)
                          (Gwdb.p_surname base_gnt p_gnt)
                          (string_of_access acc_gnt) (string_of_access acc_new))
                  done;
                  if !diffs > 0 then
                    Error
                      (Printf.sprintf "Found %d access rights differences!"
                         !diffs)
                  else Ok ())))
end
