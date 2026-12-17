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

  val compare_bases :
    ?ignore_origin_file:bool -> string -> string -> diff_result

  val compare_nldb : string -> string -> (unit, string) result
  val verify_access_diff : string -> string -> (unit, string) result
  val compare_search_indexes : string -> string -> (unit, string) result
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

  let check_first_diff diffs checks =
    let rec loop = function
      | [] -> ()
      | check :: rest -> (
          match check () with
          | None -> loop rest
          | Some msg ->
              incr diffs;
              if !diffs <= 10 then Printf.eprintf "  Mismatch %s\n" msg)
    in
    loop checks

  let compare_single_person base1 base2 i person_diffs =
    let ip = Gwdb.iper_of_int i in
    let p1 = Gwdb.poi base1 ip in
    let p2 = Gwdb.poi base2 ip in
    let fn1 = Gwdb.p_first_name base1 p1 in
    let fn2 = Gwdb.p_first_name base2 p2 in
    let sn1 = Gwdb.p_surname base1 p1 in
    let sn2 = Gwdb.p_surname base2 p2 in
    check_first_diff person_diffs
      [
        (fun () ->
          let occ1 = Gwdb.get_occ p1 in
          let occ2 = Gwdb.get_occ p2 in
          let sex1 = Gwdb.get_sex p1 in
          let sex2 = Gwdb.get_sex p2 in
          let occupation1 = Gwdb.sou base1 (Gwdb.get_occupation p1) in
          let occupation2 = Gwdb.sou base2 (Gwdb.get_occupation p2) in
          if
            fn1 <> fn2 || sn1 <> sn2 || occ1 <> occ2 || sex1 <> sex2
            || occupation1 <> occupation2
          then
            Some
              (Printf.sprintf
                 "person %d: '%s %s' (occ=%d, occ='%s') vs '%s %s' (occ=%d, \
                  occ='%s')"
                 i fn1 sn1 occ1 occupation1 fn2 sn2 occ2 occupation2)
          else None);
        (fun () ->
          let pub1 = Gwdb.sou base1 (Gwdb.get_public_name p1) in
          let pub2 = Gwdb.sou base2 (Gwdb.get_public_name p2) in
          if pub1 <> pub2 then
            Some
              (Printf.sprintf "public name person %d (%s %s): '%s' vs '%s'" i
                 fn1 sn1 pub1 pub2)
          else None);
        (fun () ->
          let qual1 = Gwdb.get_qualifiers p1 in
          let qual2 = Gwdb.get_qualifiers p2 in
          if not (equal_string_lists base1 base2 qual1 qual2) then
            Some (Printf.sprintf "qualifiers person %d (%s %s)" i fn1 sn1)
          else None);
        (fun () ->
          let alias1 = Gwdb.get_aliases p1 in
          let alias2 = Gwdb.get_aliases p2 in
          if not (equal_string_lists base1 base2 alias1 alias2) then
            Some (Printf.sprintf "aliases person %d (%s %s)" i fn1 sn1)
          else None);
        (fun () ->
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
          then Some (Printf.sprintf "dates/places person %d (%s %s)" i fn1 sn1)
          else None);
        (fun () ->
          let bap1 = Gwdb.get_baptism p1 in
          let bap2 = Gwdb.get_baptism p2 in
          let bapplace1 = Gwdb.sou base1 (Gwdb.get_baptism_place p1) in
          let bapplace2 = Gwdb.sou base2 (Gwdb.get_baptism_place p2) in
          if bap1 <> bap2 || bapplace1 <> bapplace2 then
            Some (Printf.sprintf "baptism person %d (%s %s)" i fn1 sn1)
          else None);
        (fun () ->
          let bur1 = Gwdb.get_burial p1 in
          let bur2 = Gwdb.get_burial p2 in
          let burplace1 = Gwdb.sou base1 (Gwdb.get_burial_place p1) in
          let burplace2 = Gwdb.sou base2 (Gwdb.get_burial_place p2) in
          if bur1 <> bur2 || burplace1 <> burplace2 then
            Some (Printf.sprintf "burial person %d (%s %s)" i fn1 sn1)
          else None);
        (fun () ->
          let bnote1 = Gwdb.sou base1 (Gwdb.get_birth_note p1) in
          let bnote2 = Gwdb.sou base2 (Gwdb.get_birth_note p2) in
          let bsrc1 = Gwdb.sou base1 (Gwdb.get_birth_src p1) in
          let bsrc2 = Gwdb.sou base2 (Gwdb.get_birth_src p2) in
          if bnote1 <> bnote2 || bsrc1 <> bsrc2 then
            Some
              (Printf.sprintf "birth notes/sources person %d (%s %s)" i fn1 sn1)
          else None);
        (fun () ->
          let dnote1 = Gwdb.sou base1 (Gwdb.get_death_note p1) in
          let dnote2 = Gwdb.sou base2 (Gwdb.get_death_note p2) in
          let dsrc1 = Gwdb.sou base1 (Gwdb.get_death_src p1) in
          let dsrc2 = Gwdb.sou base2 (Gwdb.get_death_src p2) in
          if dnote1 <> dnote2 || dsrc1 <> dsrc2 then
            Some
              (Printf.sprintf "death notes/sources person %d (%s %s)" i fn1 sn1)
          else None);
        (fun () ->
          let bapnote1 = Gwdb.sou base1 (Gwdb.get_baptism_note p1) in
          let bapnote2 = Gwdb.sou base2 (Gwdb.get_baptism_note p2) in
          let bapsrc1 = Gwdb.sou base1 (Gwdb.get_baptism_src p1) in
          let bapsrc2 = Gwdb.sou base2 (Gwdb.get_baptism_src p2) in
          if bapnote1 <> bapnote2 || bapsrc1 <> bapsrc2 then
            Some
              (Printf.sprintf "baptism notes/sources person %d (%s %s)" i fn1
                 sn1)
          else None);
        (fun () ->
          let burnote1 = Gwdb.sou base1 (Gwdb.get_burial_note p1) in
          let burnote2 = Gwdb.sou base2 (Gwdb.get_burial_note p2) in
          let bursrc1 = Gwdb.sou base1 (Gwdb.get_burial_src p1) in
          let bursrc2 = Gwdb.sou base2 (Gwdb.get_burial_src p2) in
          if burnote1 <> burnote2 || bursrc1 <> bursrc2 then
            Some
              (Printf.sprintf "burial notes/sources person %d (%s %s)" i fn1 sn1)
          else None);
        (fun () ->
          let par1 = Gwdb.get_parents p1 in
          let par2 = Gwdb.get_parents p2 in
          let fams1 = Gwdb.get_family p1 in
          let fams2 = Gwdb.get_family p2 in
          if par1 <> par2 || not (equal_ifams fams1 fams2) then
            Some (Printf.sprintf "lineage/unions person %d (%s %s)" i fn1 sn1)
          else None);
        (fun () ->
          let consang1 = Gwdb.get_consang p1 in
          let consang2 = Gwdb.get_consang p2 in
          if consang1 <> consang2 then
            Some
              (Printf.sprintf "consang person %d (%s %s): %s vs %s" i fn1 sn1
                 (string_of_float (Adef.float_of_fix consang1))
                 (string_of_float (Adef.float_of_fix consang2)))
          else None);
        (fun () ->
          let notes1 = Gwdb.sou base1 (Gwdb.get_notes p1) in
          let notes2 = Gwdb.sou base2 (Gwdb.get_notes p2) in
          if notes1 <> notes2 then
            Some (Printf.sprintf "notes person %d (%s %s)" i fn1 sn1)
          else None);
        (fun () ->
          let psources1 = Gwdb.sou base1 (Gwdb.get_psources p1) in
          let psources2 = Gwdb.sou base2 (Gwdb.get_psources p2) in
          if psources1 <> psources2 then
            Some (Printf.sprintf "psources person %d (%s %s)" i fn1 sn1)
          else None);
        (fun () ->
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
          then
            Some (Printf.sprintf "titles/aliases person %d (%s %s)" i fn1 sn1)
          else None);
        (fun () ->
          let pevents1 = Gwdb.get_pevents p1 in
          let pevents2 = Gwdb.get_pevents p2 in
          if not (equal_pevent_lists base1 base2 pevents1 pevents2) then
            Some (Printf.sprintf "pevents person %d (%s %s)" i fn1 sn1)
          else None);
        (fun () ->
          let acc1 = Gwdb.get_access p1 in
          let acc2 = Gwdb.get_access p2 in
          if acc1 <> acc2 then
            Some
              (Printf.sprintf "access person %d (%s %s): %s vs %s" i fn1 sn1
                 (string_of_access acc1) (string_of_access acc2))
          else None);
      ]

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

  let compare_single_family ?(ignore_origin_file = false) base1 base2 i
      family_diffs =
    let ifam = Gwdb.ifam_of_int i in
    let f1 = Gwdb.foi base1 ifam in
    let f2 = Gwdb.foi base2 ifam in
    check_first_diff family_diffs
      [
        (fun () ->
          let fath1 = Gwdb.get_father f1 in
          let fath2 = Gwdb.get_father f2 in
          let moth1 = Gwdb.get_mother f1 in
          let moth2 = Gwdb.get_mother f2 in
          if fath1 <> fath2 || moth1 <> moth2 then
            Some (Printf.sprintf "parents family %d" i)
          else None);
        (fun () ->
          let ch1 = Gwdb.get_children f1 in
          let ch2 = Gwdb.get_children f2 in
          if not (equal_ipers ch1 ch2) then
            Some
              (Printf.sprintf "children family %d: count %d vs %d" i
                 (Array.length ch1) (Array.length ch2))
          else None);
        (fun () ->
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
          then Some (Printf.sprintf "marriage/relation family %d" i)
          else None);
        (fun () ->
          let mnote1 = Gwdb.sou base1 (Gwdb.get_marriage_note f1) in
          let mnote2 = Gwdb.sou base2 (Gwdb.get_marriage_note f2) in
          let msrc1 = Gwdb.sou base1 (Gwdb.get_marriage_src f1) in
          let msrc2 = Gwdb.sou base2 (Gwdb.get_marriage_src f2) in
          if mnote1 <> mnote2 || msrc1 <> msrc2 then
            Some (Printf.sprintf "marriage notes/sources family %d" i)
          else None);
        (fun () ->
          let w1 = Gwdb.get_witnesses f1 in
          let w2 = Gwdb.get_witnesses f2 in
          if not (equal_ipers w1 w2) then
            Some (Printf.sprintf "witnesses family %d" i)
          else None);
        (fun () ->
          let comment1 = Gwdb.sou base1 (Gwdb.get_comment f1) in
          let comment2 = Gwdb.sou base2 (Gwdb.get_comment f2) in
          if comment1 <> comment2 then
            Some (Printf.sprintf "comment family %d" i)
          else None);
        (fun () ->
          if ignore_origin_file then None
          else
            let orig1 = Gwdb.sou base1 (Gwdb.get_origin_file f1) in
            let orig2 = Gwdb.sou base2 (Gwdb.get_origin_file f2) in
            if orig1 <> orig2 then
              Some (Printf.sprintf "origin_file family %d" i)
            else None);
        (fun () ->
          let fsrc1 = Gwdb.sou base1 (Gwdb.get_fsources f1) in
          let fsrc2 = Gwdb.sou base2 (Gwdb.get_fsources f2) in
          if fsrc1 <> fsrc2 then Some (Printf.sprintf "fsources family %d" i)
          else None);
        (fun () ->
          let fevents1 = Gwdb.get_fevents f1 in
          let fevents2 = Gwdb.get_fevents f2 in
          if not (equal_fevent_lists base1 base2 fevents1 fevents2) then
            Some (Printf.sprintf "fevents family %d" i)
          else None);
      ]

  let compare_families ?(ignore_origin_file = false) base1 base2 nf =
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
          compare_single_family ~ignore_origin_file base1 base2 i family_diffs
        done);
    !family_diffs

  let compare_bases ?(ignore_origin_file = false) bdir1 bdir2 =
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
              let family_diffs =
                compare_families ~ignore_origin_file base1 base2 nf1
              in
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

  let raw_index_files =
    [
      ("snames.inx", "snames.dat");
      ("snames_lower.inx", "snames_lower.dat");
      ("fnames.inx", "fnames.dat");
      ("fnames_lower.inx", "fnames_lower.dat");
      ("snames_marital.inx", "snames_marital.dat");
      ("snames_marital_lower.inx", "snames_marital_lower.dat");
    ]

  let bdir_with_gwb bdir =
    if Filename.check_suffix bdir ".gwb" then bdir else bdir ^ ".gwb"

  let read_raw_index base bdir (inx_name, dat_name) =
    let bdir = bdir_with_gwb bdir in
    let inx_path = Filename.concat bdir inx_name in
    let dat_path = Filename.concat bdir dat_name in
    let ix : (int * int) array =
      Io.with_secure_in_bin inx_path (fun ic -> input_value ic)
    in
    let ht = Hashtbl.create (Array.length ix) in
    Io.with_secure_in_bin dat_path (fun ic ->
        Array.iter
          (fun (k, off) ->
            seek_in ic off;
            let len = input_binary_int ic in
            let rec loop acc n =
              if n = 0 then List.rev acc
              else loop (input_binary_int ic :: acc) (n - 1)
            in
            let ipl = loop [] len in
            let s = Gwdb.sou base (Gwdb.istr_of_string (string_of_int k)) in
            match Hashtbl.find_opt ht s with
            | Some prev -> Hashtbl.replace ht s (ipl @ prev)
            | None -> Hashtbl.add ht s ipl)
          ix);
    ht

  let compare_raw_index base1 base2 bdir1 bdir2 (inx_name, dat_name) =
    let dir1 = bdir_with_gwb bdir1 in
    let dir2 = bdir_with_gwb bdir2 in
    let inx1 = Filename.concat dir1 inx_name in
    let dat1 = Filename.concat dir1 dat_name in
    let inx2 = Filename.concat dir2 inx_name in
    let dat2 = Filename.concat dir2 dat_name in
    let exists1 = Sys.file_exists inx1 && Sys.file_exists dat1 in
    let exists2 = Sys.file_exists inx2 && Sys.file_exists dat2 in
    match (exists1, exists2) with
    | false, false -> Ok ()
    | true, false ->
        Error
          (Printf.sprintf "Index %s exists in base1 but not in base2" inx_name)
    | false, true ->
        Error
          (Printf.sprintf "Index %s exists in base2 but not in base1" inx_name)
    | true, true -> (
        try
          let ht1 = read_raw_index base1 bdir1 (inx_name, dat_name) in
          let ht2 = read_raw_index base2 bdir2 (inx_name, dat_name) in
          let diffs = ref 0 in
          let msgs = Buffer.create 256 in
          Hashtbl.iter
            (fun s l1 ->
              let l1_sorted = List.sort_uniq Int.compare l1 in
              match Hashtbl.find_opt ht2 s with
              | None ->
                  incr diffs;
                  if !diffs <= 10 then
                    Buffer.add_string msgs
                      (Printf.sprintf
                         "  [%s] key %S present in base1 but missing in base2\n"
                         inx_name s)
              | Some l2 ->
                  let l2_sorted = List.sort_uniq Int.compare l2 in
                  if l1_sorted <> l2_sorted then (
                    incr diffs;
                    if !diffs <= 10 then
                      Buffer.add_string msgs
                        (Printf.sprintf
                           "  [%s] key %S iper list mismatch: count %d vs %d\n"
                           inx_name s (List.length l1_sorted)
                           (List.length l2_sorted))))
            ht1;
          Hashtbl.iter
            (fun s _ ->
              if not (Hashtbl.mem ht1 s) then (
                incr diffs;
                if !diffs <= 10 then
                  Buffer.add_string msgs
                    (Printf.sprintf
                       "  [%s] key %S present in base2 but missing in base1\n"
                       inx_name s)))
            ht2;
          if !diffs = 0 then Ok ()
          else
            Error
              (Printf.sprintf "Found %d differences in %s:\n%s" !diffs inx_name
                 (Buffer.contents msgs))
        with e ->
          Error
            (Printf.sprintf "Error reading index %s: %s" inx_name
               (Printexc.to_string e)))

  let compare_search_lookups base1 base2 =
    let bdir1 = Gwdb.bname base1 in
    let bdir2 = Gwdb.bname base2 in
    let diffs = ref 0 in
    let msgs = Buffer.create 256 in
    let record_mismatch fmt =
      Printf.ksprintf
        (fun s ->
          incr diffs;
          if !diffs <= 10 then (
            Buffer.add_string msgs s;
            Buffer.add_char msgs '\n'))
        fmt
    in
    let surname_prefixes = Hashtbl.create 512 in
    let firstname_prefixes = Hashtbl.create 512 in
    let name_queries = Hashtbl.create 512 in
    let add_pfx ht s =
      let len = Utf8.length s in
      for i = 1 to min 3 len do
        let pfx = Utf8.sub s 0 i in
        Hashtbl.replace ht pfx ()
      done;
      Hashtbl.replace ht s ()
    in
    let collect_person base ip p =
      let fn = Gwdb.p_first_name base p in
      let sn = Gwdb.p_surname base p in
      let occ = Gwdb.get_occ p in
      if sn <> "" && sn <> "?" then add_pfx surname_prefixes sn;
      if fn <> "" && fn <> "?" then add_pfx firstname_prefixes fn;
      List.iter
        (fun sna ->
          let s = Gwdb.sou base sna in
          if s <> "" && s <> "?" then add_pfx surname_prefixes s)
        (Gwdb.get_surnames_aliases p);
      List.iter
        (fun fna ->
          let s = Gwdb.sou base fna in
          if s <> "" && s <> "?" then add_pfx firstname_prefixes s)
        (Gwdb.get_first_names_aliases p);
      if fn <> "" && sn <> "" && fn <> "?" && sn <> "?" then (
        Hashtbl.replace name_queries (fn ^ " " ^ sn) ();
        Hashtbl.replace name_queries (Printf.sprintf "%s.%d %s" fn occ sn) ());
      Array.iter
        (fun ifam ->
          let fam = Gwdb.foi base ifam in
          let sp_iper = Gutil.spouse ip fam in
          if sp_iper <> Gwdb.dummy_iper then
            let sp = Gwdb.poi base sp_iper in
            let sp_sn = Gwdb.p_surname base sp in
            if sp_sn <> "" && sp_sn <> "?" then add_pfx surname_prefixes sp_sn)
        (Gwdb.get_family p)
    in
    let np1 = Gwdb.nb_of_persons base1 in
    let np2 = Gwdb.nb_of_persons base2 in
    for i = 0 to np1 - 1 do
      let ip = Gwdb.iper_of_int i in
      let p = Gwdb.poi base1 ip in
      collect_person base1 ip p
    done;
    for i = 0 to np2 - 1 do
      let ip = Gwdb.iper_of_int i in
      let p = Gwdb.poi base2 ip in
      collect_person base2 ip p
    done;

    let ipers_of_seq seq =
      Seq.fold_left (fun acc ip -> Gwdb.int_of_iper ip :: acc) [] seq
      |> List.sort_uniq Int.compare
    in

    Hashtbl.iter
      (fun pfx () ->
        let res1 =
          Gwdb.persons_stream_of_surname_prefix base1 pfx |> ipers_of_seq
        in
        let res2 =
          Gwdb.persons_stream_of_surname_prefix base2 pfx |> ipers_of_seq
        in
        if res1 <> res2 then
          record_mismatch "  Surname prefix %S mismatch: base1=%d vs base2=%d"
            pfx (List.length res1) (List.length res2))
      surname_prefixes;

    Hashtbl.iter
      (fun pfx () ->
        let res1 =
          Gwdb.persons_stream_of_first_name_prefix base1 pfx |> ipers_of_seq
        in
        let res2 =
          Gwdb.persons_stream_of_first_name_prefix base2 pfx |> ipers_of_seq
        in
        if res1 <> res2 then
          record_mismatch
            "  First name prefix %S mismatch: base1=%d vs base2=%d" pfx
            (List.length res1) (List.length res2))
      firstname_prefixes;

    let has_names_inx1 = Sys.file_exists (Filename.concat bdir1 "names.inx") in
    let has_names_inx2 = Sys.file_exists (Filename.concat bdir2 "names.inx") in
    (match (has_names_inx1, has_names_inx2) with
    | true, true ->
        Hashtbl.iter
          (fun query () ->
            let res1 =
              Gutil.person_ht_find_all base1 query
              |> List.rev_map Gwdb.int_of_iper
              |> List.sort_uniq Int.compare
            in
            let res2 =
              Gutil.person_ht_find_all base2 query
              |> List.rev_map Gwdb.int_of_iper
              |> List.sort_uniq Int.compare
            in
            if res1 <> res2 then
              record_mismatch
                "  person_ht_find_all %S mismatch: base1=%d vs base2=%d" query
                (List.length res1) (List.length res2))
          name_queries
    | false, false -> ()
    | true, false ->
        record_mismatch "  names.inx exists in base1 but missing in base2"
    | false, true ->
        record_mismatch "  names.inx exists in base2 but missing in base1");

    if !diffs = 0 then Ok ()
    else
      Error
        (Printf.sprintf "Found %d search lookup differences:\n%s" !diffs
           (Buffer.contents msgs))

  let compare_search_indexes bdir1 bdir2 =
    Io.with_base bdir1 (fun base1 ->
        Io.with_base bdir2 (fun base2 ->
            Gwdb.set_fpoi_cache base1 false;
            Gwdb.set_fpoi_cache base2 false;
            let np1 = Gwdb.nb_of_persons base1 in
            let np2 = Gwdb.nb_of_persons base2 in
            if np1 <> np2 then
              Error
                (Printf.sprintf "Person count mismatch: base1=%d, base2=%d" np1
                   np2)
            else (
              Gwdb.load_persons_array base1;
              Gwdb.load_persons_array base2;
              Gwdb.load_strings_array base1;
              Gwdb.load_strings_array base2;
              Gwdb.load_unions_array base1;
              Gwdb.load_unions_array base2;
              Gwdb.load_families_array base1;
              Gwdb.load_families_array base2;
              Gwdb.load_couples_array base1;
              Gwdb.load_couples_array base2;
              Fun.protect
                ~finally:(fun () ->
                  Gwdb.clear_persons_array base1;
                  Gwdb.clear_persons_array base2;
                  Gwdb.clear_strings_array base1;
                  Gwdb.clear_strings_array base2;
                  Gwdb.clear_unions_array base1;
                  Gwdb.clear_unions_array base2;
                  Gwdb.clear_families_array base1;
                  Gwdb.clear_families_array base2;
                  Gwdb.clear_couples_array base1;
                  Gwdb.clear_couples_array base2)
                (fun () ->
                  let raw_errors =
                    List.filter_map
                      (fun pair ->
                        match
                          compare_raw_index base1 base2 bdir1 bdir2 pair
                        with
                        | Ok () -> None
                        | Error msg -> Some msg)
                      raw_index_files
                  in
                  let lookup_error =
                    match compare_search_lookups base1 base2 with
                    | Ok () -> None
                    | Error msg -> Some msg
                  in
                  let all_errors = raw_errors @ Option.to_list lookup_error in
                  if all_errors = [] then Ok ()
                  else Error (String.concat "\n" all_errors)))))
end
