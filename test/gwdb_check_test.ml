(** Unit tests for Gwdb_check_lib *)

let temp_dir prefix =
  let tmp = Filename.temp_file prefix "" in
  Sys.remove tmp;
  Unix.mkdir tmp 0o755;
  tmp

let with_test_base ?(ged_file = "abc.ged") f =
  let tmp = temp_dir "gwdb_dump_test_" in
  let bdir = Filename.concat tmp "test.gwb" in
  let ged = Filename.concat "assets" ged_file in
  Ged2gwb_lib.State.in_file := ged;
  Ged2gwb_lib.State.out_file := bdir;
  let state = Ged2gwb_lib.State.make () in
  let _ = Ged2gwb_lib.make_base state in
  Fun.protect ~finally:(fun () -> Files.rm_rf tmp) (fun () -> f bdir)

let with_two_test_bases ?ged_file f =
  with_test_base ?ged_file (fun bdir1 ->
      with_test_base ?ged_file (fun bdir2 -> f bdir1 bdir2))

let patch_p0 base f =
  let ip = Gwdb.iper_of_int 0 in
  let p = Gwdb.poi base ip in
  let gen_p = f p (Gwdb.gen_person_of_person p) in
  Gwdb.patch_person base ip gen_p;
  Gwdb.commit_patches base

let patch_f0 base f =
  let ifam = Gwdb.ifam_of_int 0 in
  let fam = Gwdb.foi base ifam in
  let gen_f = f fam (Gwdb.gen_family_of_family fam) in
  Gwdb.patch_family base ifam gen_f;
  Gwdb.commit_patches base

let check_content_mismatch ~pos ~msg ~expected_person_diffs
    ~expected_family_diffs res =
  Geneweb_test_utils.Check.bool ~pos ~msg:(msg ^ ": not equivalent") false
    (Gwdb_check_lib.Diff.is_equivalent res);
  match res with
  | Gwdb_check_lib.Diff.Content_mismatch { person_diffs; family_diffs } ->
      Geneweb_test_utils.Check.int ~pos ~msg:(msg ^ ": person diffs")
        expected_person_diffs person_diffs;
      Geneweb_test_utils.Check.int ~pos ~msg:(msg ^ ": family diffs")
        expected_family_diffs family_diffs
  | _ -> Alcotest.fail (msg ^ ": expected Content_mismatch")

let test_diff_equivalent () =
  with_two_test_bases (fun bdir1 bdir2 ->
      let res = Gwdb_check_lib.Diff.compare_bases bdir1 bdir2 in
      Geneweb_test_utils.Check.bool ~pos:__POS__
        ~msg:"identical databases are equivalent" true
        (Gwdb_check_lib.Diff.is_equivalent res))

let test_diff_is_equivalent_variants () =
  Geneweb_test_utils.Check.bool ~pos:__POS__ ~msg:"Equivalent is true" true
    (Gwdb_check_lib.Diff.is_equivalent Gwdb_check_lib.Diff.Equivalent);
  Geneweb_test_utils.Check.bool ~pos:__POS__ ~msg:"Count_mismatch is false"
    false
    (Gwdb_check_lib.Diff.is_equivalent
       (Gwdb_check_lib.Diff.Count_mismatch
          { persons1 = 1; persons2 = 2; families1 = 1; families2 = 1 }));
  Geneweb_test_utils.Check.bool ~pos:__POS__ ~msg:"Content_mismatch is false"
    false
    (Gwdb_check_lib.Diff.is_equivalent
       (Gwdb_check_lib.Diff.Content_mismatch
          { person_diffs = 1; family_diffs = 0 }))

let test_diff_person_first_name () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_check_lib.Io.with_base bdir2 (fun base2 ->
          patch_p0 base2 (fun _ gen_p ->
              {
                gen_p with
                first_name = Gwdb.insert_string base2 "DifferentFirstName";
              }));
      let res = Gwdb_check_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"first name diff"
        ~expected_person_diffs:1 ~expected_family_diffs:0 res)

let test_diff_person_surname () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_check_lib.Io.with_base bdir2 (fun base2 ->
          patch_p0 base2 (fun _ gen_p ->
              {
                gen_p with
                surname = Gwdb.insert_string base2 "DifferentSurname";
              }));
      let res = Gwdb_check_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"surname diff"
        ~expected_person_diffs:1 ~expected_family_diffs:0 res)

let test_diff_person_sex () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_check_lib.Io.with_base bdir2 (fun base2 ->
          patch_p0 base2 (fun _ gen_p ->
              let new_sex =
                if gen_p.sex = Def.Male then Def.Female else Def.Male
              in
              { gen_p with sex = new_sex }));
      let res = Gwdb_check_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"sex diff"
        ~expected_person_diffs:1 ~expected_family_diffs:0 res)

let test_diff_person_occupation () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_check_lib.Io.with_base bdir2 (fun base2 ->
          patch_p0 base2 (fun _ gen_p ->
              { gen_p with occupation = Gwdb.insert_string base2 "Astronomer" }));
      let res = Gwdb_check_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"occupation diff"
        ~expected_person_diffs:1 ~expected_family_diffs:0 res)

let test_diff_person_birth () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_check_lib.Io.with_base bdir2 (fun base2 ->
          patch_p0 base2 (fun _ gen_p ->
              let new_birth =
                Adef.Cdate
                  (Adef.Dgreg
                     ( {
                         Adef.day = 15;
                         month = 8;
                         year = 1990;
                         prec = Adef.Sure;
                         delta = 0;
                       },
                       Adef.Dgregorian ))
              in
              { gen_p with birth = new_birth }));
      let res = Gwdb_check_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"birth date diff"
        ~expected_person_diffs:1 ~expected_family_diffs:0 res)

let test_diff_person_birth_place () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_check_lib.Io.with_base bdir2 (fun base2 ->
          patch_p0 base2 (fun _ gen_p ->
              {
                gen_p with
                birth_place = Gwdb.insert_string base2 "NewBirthPlace";
              }));
      let res = Gwdb_check_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"birth place diff"
        ~expected_person_diffs:1 ~expected_family_diffs:0 res)

let test_diff_person_death () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_check_lib.Io.with_base bdir2 (fun base2 ->
          patch_p0 base2 (fun _ gen_p ->
              { gen_p with death = Def.DontKnowIfDead }));
      let res = Gwdb_check_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"death diff"
        ~expected_person_diffs:1 ~expected_family_diffs:0 res)

let test_diff_person_death_place () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_check_lib.Io.with_base bdir2 (fun base2 ->
          patch_p0 base2 (fun _ gen_p ->
              {
                gen_p with
                death_place = Gwdb.insert_string base2 "NewDeathPlace";
              }));
      let res = Gwdb_check_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"death place diff"
        ~expected_person_diffs:1 ~expected_family_diffs:0 res)

let test_diff_person_notes () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_check_lib.Io.with_base bdir2 (fun base2 ->
          patch_p0 base2 (fun _ gen_p ->
              {
                gen_p with
                notes = Gwdb.insert_string base2 "Modified biographical note";
              }));
      let res = Gwdb_check_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"notes diff"
        ~expected_person_diffs:1 ~expected_family_diffs:0 res)

let test_diff_person_titles () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_check_lib.Io.with_base bdir2 (fun base2 ->
          patch_p0 base2 (fun _ gen_p ->
              let title =
                {
                  Def.t_name = Def.Tname (Gwdb.insert_string base2 "Duke");
                  t_ident = Gwdb.insert_string base2 "duke";
                  t_place = Gwdb.insert_string base2 "Normandy";
                  t_date_start = Adef.Cnone;
                  t_date_end = Adef.Cnone;
                  t_nth = 1;
                }
              in
              { gen_p with titles = [ title ] }));
      let res = Gwdb_check_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"titles diff"
        ~expected_person_diffs:1 ~expected_family_diffs:0 res)

let test_diff_person_aliases () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_check_lib.Io.with_base bdir2 (fun base2 ->
          patch_p0 base2 (fun _ gen_p ->
              let alias = Gwdb.insert_string base2 "FirstAlias" in
              { gen_p with first_names_aliases = [ alias ] }));
      let res = Gwdb_check_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"aliases diff"
        ~expected_person_diffs:1 ~expected_family_diffs:0 res)

let test_diff_person_pevents () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_check_lib.Io.with_base bdir2 (fun base2 ->
          patch_p0 base2 (fun _ gen_p ->
              let ev =
                {
                  Def.epers_name = Def.Epers_Decoration;
                  epers_date = Adef.Cnone;
                  epers_place = Gwdb.insert_string base2 "Paris";
                  epers_reason = Gwdb.insert_string base2 "";
                  epers_note = Gwdb.insert_string base2 "Awarded medal";
                  epers_src = Gwdb.insert_string base2 "";
                  epers_witnesses = [||];
                }
              in
              { gen_p with pevents = [ ev ] }));
      let res = Gwdb_check_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"pevents diff"
        ~expected_person_diffs:1 ~expected_family_diffs:0 res)

let test_diff_person_ascends () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_check_lib.Io.with_base bdir2 (fun base2 ->
          let ip = Gwdb.iper_of_int 0 in
          let asc = Gwdb.gen_ascend_of_person (Gwdb.poi base2 ip) in
          let new_parents =
            match asc.Def.parents with
            | None -> Some (Gwdb.ifam_of_int 0)
            | Some _ -> None
          in
          Gwdb.patch_ascend base2 ip { asc with Def.parents = new_parents };
          Gwdb.commit_patches base2);
      let res = Gwdb_check_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"ascends diff"
        ~expected_person_diffs:1 ~expected_family_diffs:0 res)

let test_diff_person_consang () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_check_lib.Io.with_base bdir2 (fun base2 ->
          let ip = Gwdb.iper_of_int 0 in
          let asc = Gwdb.gen_ascend_of_person (Gwdb.poi base2 ip) in
          let new_asc = { asc with Def.consang = Adef.fix_of_float 0.25 } in
          Gwdb.patch_ascend base2 ip new_asc;
          Gwdb.commit_patches base2);
      let res = Gwdb_check_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"consanguinity diff"
        ~expected_person_diffs:1 ~expected_family_diffs:0 res)

let test_diff_person_unions () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_check_lib.Io.with_base bdir2 (fun base2 ->
          let ip = Gwdb.iper_of_int 0 in
          let u = Gwdb.gen_union_of_person (Gwdb.poi base2 ip) in
          let new_fams =
            if Array.length u.Def.family > 0 then [||]
            else [| Gwdb.ifam_of_int 0 |]
          in
          Gwdb.patch_union base2 ip { Def.family = new_fams };
          Gwdb.commit_patches base2);
      let res = Gwdb_check_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"unions diff"
        ~expected_person_diffs:1 ~expected_family_diffs:0 res)

let test_diff_family_parents () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_check_lib.Io.with_base bdir2 (fun base2 ->
          let ifam = Gwdb.ifam_of_int 0 in
          let f = Gwdb.foi base2 ifam in
          let c = Gwdb.gen_couple_of_family f in
          let new_c = Adef.couple (Adef.mother c) (Adef.father c) in
          Gwdb.patch_couple base2 ifam new_c;
          Gwdb.commit_patches base2);
      let res = Gwdb_check_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"family parents diff"
        ~expected_person_diffs:0 ~expected_family_diffs:1 res)

let test_diff_family_children () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_check_lib.Io.with_base bdir2 (fun base2 ->
          let ifam = Gwdb.ifam_of_int 0 in
          let f = Gwdb.foi base2 ifam in
          let d = Gwdb.gen_descend_of_family f in
          let new_ch =
            if Array.length d.Def.children > 0 then [||]
            else [| Gwdb.iper_of_int 0 |]
          in
          Gwdb.patch_descend base2 ifam { Def.children = new_ch };
          Gwdb.commit_patches base2);
      let res = Gwdb_check_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"family children diff"
        ~expected_person_diffs:0 ~expected_family_diffs:1 res)

let test_diff_family_marriage () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_check_lib.Io.with_base bdir2 (fun base2 ->
          patch_f0 base2 (fun _ gen_f ->
              let new_m =
                Adef.Cdate
                  (Adef.Dgreg
                     ( {
                         Adef.day = 10;
                         month = 5;
                         year = 1985;
                         prec = Adef.Sure;
                         delta = 0;
                       },
                       Adef.Dgregorian ))
              in
              { gen_f with marriage = new_m }));
      let res = Gwdb_check_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"marriage date diff"
        ~expected_person_diffs:0 ~expected_family_diffs:1 res)

let test_diff_family_marriage_place () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_check_lib.Io.with_base bdir2 (fun base2 ->
          patch_f0 base2 (fun _ gen_f ->
              {
                gen_f with
                marriage_place = Gwdb.insert_string base2 "NewMarriagePlace";
              }));
      let res = Gwdb_check_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"marriage place diff"
        ~expected_person_diffs:0 ~expected_family_diffs:1 res)

let test_diff_family_relation () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_check_lib.Io.with_base bdir2 (fun base2 ->
          patch_f0 base2 (fun _ gen_f ->
              let new_rel =
                if gen_f.relation = Def.Married then Def.NoSexesCheckNotMarried
                else Def.Married
              in
              { gen_f with relation = new_rel }));
      let res = Gwdb_check_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"relation kind diff"
        ~expected_person_diffs:0 ~expected_family_diffs:1 res)

let test_diff_family_divorce () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_check_lib.Io.with_base bdir2 (fun base2 ->
          patch_f0 base2 (fun _ gen_f ->
              let new_div =
                match gen_f.divorce with
                | Def.Divorced _ -> Def.NotDivorced
                | _ -> Def.Separated
              in
              { gen_f with divorce = new_div }));
      let res = Gwdb_check_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"divorce diff"
        ~expected_person_diffs:0 ~expected_family_diffs:1 res)

let test_diff_family_comment () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_check_lib.Io.with_base bdir2 (fun base2 ->
          patch_f0 base2 (fun _ gen_f ->
              {
                gen_f with
                comment = Gwdb.insert_string base2 "Modified family comment";
              }));
      let res = Gwdb_check_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"family comment diff"
        ~expected_person_diffs:0 ~expected_family_diffs:1 res)

let test_diff_family_fevents () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_check_lib.Io.with_base bdir2 (fun base2 ->
          patch_f0 base2 (fun _ gen_f ->
              let fev =
                {
                  Def.efam_name = Def.Efam_MarriageContract;
                  efam_date = Adef.Cnone;
                  efam_place = Gwdb.insert_string base2 "Edinburgh";
                  efam_reason = Gwdb.insert_string base2 "";
                  efam_note = Gwdb.insert_string base2 "Marriage settlement";
                  efam_src = Gwdb.insert_string base2 "";
                  efam_witnesses = [||];
                }
              in
              { gen_f with fevents = [ fev ] }));
      let res = Gwdb_check_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"family fevents diff"
        ~expected_person_diffs:0 ~expected_family_diffs:1 res)

let test_diff_multiple_differences () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_check_lib.Io.with_base bdir2 (fun base2 ->
          let ip0 = Gwdb.iper_of_int 0 in
          let ip1 = Gwdb.iper_of_int 1 in
          let p0 = Gwdb.poi base2 ip0 in
          let p1 = Gwdb.poi base2 ip1 in
          let gen_p0 =
            {
              (Gwdb.gen_person_of_person p0) with
              first_name = Gwdb.insert_string base2 "Modified0";
            }
          in
          let gen_p1 =
            {
              (Gwdb.gen_person_of_person p1) with
              surname = Gwdb.insert_string base2 "Modified1";
            }
          in
          Gwdb.patch_person base2 ip0 gen_p0;
          Gwdb.patch_person base2 ip1 gen_p1;
          patch_f0 base2 (fun _ gen_f ->
              {
                gen_f with
                comment = Gwdb.insert_string base2 "Modified family comment";
              });
          Gwdb.commit_patches base2);
      let res = Gwdb_check_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__
        ~msg:"multiple diffs counted correctly" ~expected_person_diffs:2
        ~expected_family_diffs:1 res)

let test_diff_count_mismatch () =
  let tmp = temp_dir "gwdb_dump_cnt_" in
  let bdir1 = Filename.concat tmp "base1.gwb" in
  let bdir2 = Filename.concat tmp "base2.gwb" in
  let ged1 = Filename.concat "assets" "abc.ged" in
  let ged2 = Filename.concat "assets" "royal92.ged" in
  Ged2gwb_lib.State.in_file := ged1;
  Ged2gwb_lib.State.out_file := bdir1;
  let state1 = Ged2gwb_lib.State.make () in
  let _ = Ged2gwb_lib.make_base state1 in
  Ged2gwb_lib.State.in_file := ged2;
  Ged2gwb_lib.State.out_file := bdir2;
  let state2 = Ged2gwb_lib.State.make () in
  let _ = Ged2gwb_lib.make_base state2 in
  Fun.protect
    ~finally:(fun () -> Files.rm_rf tmp)
    (fun () ->
      let res = Gwdb_check_lib.Diff.compare_bases bdir1 bdir2 in
      Geneweb_test_utils.Check.bool ~pos:__POS__
        ~msg:"different counts is not equivalent" false
        (Gwdb_check_lib.Diff.is_equivalent res);
      match res with
      | Gwdb_check_lib.Diff.Count_mismatch
          { persons1; persons2; families1; families2 } ->
          Geneweb_test_utils.Check.bool ~pos:__POS__ ~msg:"persons mismatch"
            true (persons1 <> persons2);
          Geneweb_test_utils.Check.bool ~pos:__POS__ ~msg:"families mismatch"
            true (families1 <> families2)
      | _ -> Alcotest.fail "Expected Count_mismatch")

let test_diff_person_access () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_check_lib.Io.with_base bdir1 (fun base1 ->
          patch_p0 base1 (fun _ gen_p -> { gen_p with access = Def.IfTitles }));
      Gwdb_check_lib.Io.with_base bdir2 (fun base2 ->
          patch_p0 base2 (fun _ gen_p -> { gen_p with access = Def.Public }));
      let res = Gwdb_check_lib.Diff.compare_bases bdir1 bdir2 in
      Geneweb_test_utils.Check.bool ~pos:__POS__
        ~msg:"diff flags access difference" false
        (Gwdb_check_lib.Diff.is_equivalent res);
      check_content_mismatch ~pos:__POS__ ~msg:"access diff"
        ~expected_person_diffs:1 ~expected_family_diffs:0 res)

let test_diff_nldb () =
  with_two_test_bases (fun bdir1 bdir2 ->
      let res_same = Gwdb_check_lib.Diff.compare_nldb bdir1 bdir2 in
      Geneweb_test_utils.Check.bool ~pos:__POS__ ~msg:"identical nldb is ok"
        true (Result.is_ok res_same);
      Gwdb_check_lib.Io.with_base bdir2 (fun base2 ->
          let nldb = Gwdb.read_nldb base2 in
          let extra = (Def.NLDB.PgNotes, ([ "extra_page" ], [])) in
          Gwdb.write_nldb base2 (extra :: nldb));
      let res_diff = Gwdb_check_lib.Diff.compare_nldb bdir1 bdir2 in
      Geneweb_test_utils.Check.bool ~pos:__POS__
        ~msg:"different nldb returns error" true (Result.is_error res_diff))

let test_verify_access_diff () =
  with_two_test_bases (fun bdir1 bdir2 ->
      let res_same = Gwdb_check_lib.Diff.verify_access_diff bdir1 bdir2 in
      Geneweb_test_utils.Check.bool ~pos:__POS__
        ~msg:"identical bases verified access diff" true (Result.is_ok res_same);

      (* IfTitles vs Public is flagged as an access difference *)
      Gwdb_check_lib.Io.with_base bdir1 (fun base1 ->
          patch_p0 base1 (fun _ gen_p -> { gen_p with access = Def.IfTitles }));
      Gwdb_check_lib.Io.with_base bdir2 (fun base2 ->
          patch_p0 base2 (fun _ gen_p -> { gen_p with access = Def.Public }));
      let res_promo = Gwdb_check_lib.Diff.verify_access_diff bdir1 bdir2 in
      Geneweb_test_utils.Check.bool ~pos:__POS__
        ~msg:"IfTitles vs Public is flagged as difference" true
        (Result.is_error res_promo);

      (* Unexpected Public -> Private change *)
      Gwdb_check_lib.Io.with_base bdir1 (fun base1 ->
          patch_p0 base1 (fun _ gen_p -> { gen_p with access = Def.Public }));
      Gwdb_check_lib.Io.with_base bdir2 (fun base2 ->
          patch_p0 base2 (fun _ gen_p -> { gen_p with access = Def.Private }));
      let res_bad = Gwdb_check_lib.Diff.verify_access_diff bdir1 bdir2 in
      Geneweb_test_utils.Check.bool ~pos:__POS__
        ~msg:"unexpected access change fails verification" true
        (Result.is_error res_bad))

let test_search_indexes_identical () =
  with_two_test_bases (fun bdir1 bdir2 ->
      let res = Gwdb_check_lib.Diff.compare_search_indexes bdir1 bdir2 in
      Geneweb_test_utils.Check.bool ~pos:__POS__
        ~msg:"search indexes are identical" true (Result.is_ok res))

let test_search_indexes_diverged () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_check_lib.Io.with_base bdir2 (fun base2 ->
          patch_p0 base2 (fun _ gen_p ->
              {
                gen_p with
                surname = Gwdb.insert_string base2 "CompletelyNewSurname";
              }));
      let res = Gwdb_check_lib.Diff.compare_search_indexes bdir1 bdir2 in
      Geneweb_test_utils.Check.bool ~pos:__POS__
        ~msg:"search indexes are diverged since index files are missing patches"
        true (Result.is_error res))

let test_search_indexes_file_missing () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Sys.remove (Filename.concat bdir2 "snames.inx");
      let res = Gwdb_check_lib.Diff.compare_search_indexes bdir1 bdir2 in
      Geneweb_test_utils.Check.bool ~pos:__POS__
        ~msg:"missing index file is caught" true (Result.is_error res))

let test_diff_person_public_name () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_check_lib.Io.with_base bdir2 (fun base2 ->
          patch_p0 base2 (fun _ gen_p ->
              {
                gen_p with
                public_name = Gwdb.insert_string base2 "NewPublicName";
              }));
      let res = Gwdb_check_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"public name diff"
        ~expected_person_diffs:1 ~expected_family_diffs:0 res)

let test_diff_person_qualifiers () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_check_lib.Io.with_base bdir2 (fun base2 ->
          patch_p0 base2 (fun _ gen_p ->
              {
                gen_p with
                qualifiers = [ Gwdb.insert_string base2 "TheGreat" ];
              }));
      let res = Gwdb_check_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"qualifiers diff"
        ~expected_person_diffs:1 ~expected_family_diffs:0 res)

let test_diff_person_aliases_field () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_check_lib.Io.with_base bdir2 (fun base2 ->
          patch_p0 base2 (fun _ gen_p ->
              {
                gen_p with
                aliases = [ Gwdb.insert_string base2 "CustomAlias" ];
              }));
      let res = Gwdb_check_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"aliases field diff"
        ~expected_person_diffs:1 ~expected_family_diffs:0 res)

let test_diff_person_baptism () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_check_lib.Io.with_base bdir2 (fun base2 ->
          patch_p0 base2 (fun _ gen_p ->
              let new_bap =
                Adef.Cdate
                  (Adef.Dgreg
                     ( {
                         Adef.day = 20;
                         month = 3;
                         year = 1991;
                         prec = Adef.Sure;
                         delta = 0;
                       },
                       Adef.Dgregorian ))
              in
              { gen_p with baptism = new_bap }));
      let res = Gwdb_check_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"baptism date diff"
        ~expected_person_diffs:1 ~expected_family_diffs:0 res)

let test_diff_person_baptism_place () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_check_lib.Io.with_base bdir2 (fun base2 ->
          patch_p0 base2 (fun _ gen_p ->
              {
                gen_p with
                baptism_place = Gwdb.insert_string base2 "NewBaptismPlace";
              }));
      let res = Gwdb_check_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"baptism place diff"
        ~expected_person_diffs:1 ~expected_family_diffs:0 res)

let test_diff_person_burial () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_check_lib.Io.with_base bdir2 (fun base2 ->
          patch_p0 base2 (fun _ gen_p ->
              { gen_p with burial = Def.Buried (Adef.Ctext "2050-01-05") }));
      let res = Gwdb_check_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"burial diff"
        ~expected_person_diffs:1 ~expected_family_diffs:0 res)

let test_diff_person_burial_place () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_check_lib.Io.with_base bdir2 (fun base2 ->
          patch_p0 base2 (fun _ gen_p ->
              {
                gen_p with
                burial_place = Gwdb.insert_string base2 "NewBurialPlace";
              }));
      let res = Gwdb_check_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"burial place diff"
        ~expected_person_diffs:1 ~expected_family_diffs:0 res)

let test_diff_person_birth_note_and_src () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_check_lib.Io.with_base bdir2 (fun base2 ->
          patch_p0 base2 (fun _ gen_p ->
              {
                gen_p with
                birth_note = Gwdb.insert_string base2 "NewBirthNote";
                birth_src = Gwdb.insert_string base2 "NewBirthSrc";
              }));
      let res = Gwdb_check_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"birth notes/sources diff"
        ~expected_person_diffs:1 ~expected_family_diffs:0 res)

let test_diff_person_death_note_and_src () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_check_lib.Io.with_base bdir2 (fun base2 ->
          patch_p0 base2 (fun _ gen_p ->
              {
                gen_p with
                death_note = Gwdb.insert_string base2 "NewDeathNote";
                death_src = Gwdb.insert_string base2 "NewDeathSrc";
              }));
      let res = Gwdb_check_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"death notes/sources diff"
        ~expected_person_diffs:1 ~expected_family_diffs:0 res)

let test_diff_person_baptism_note_and_src () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_check_lib.Io.with_base bdir2 (fun base2 ->
          patch_p0 base2 (fun _ gen_p ->
              {
                gen_p with
                baptism_note = Gwdb.insert_string base2 "NewBaptismNote";
                baptism_src = Gwdb.insert_string base2 "NewBaptismSrc";
              }));
      let res = Gwdb_check_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"baptism notes/sources diff"
        ~expected_person_diffs:1 ~expected_family_diffs:0 res)

let test_diff_person_burial_note_and_src () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_check_lib.Io.with_base bdir2 (fun base2 ->
          patch_p0 base2 (fun _ gen_p ->
              {
                gen_p with
                burial_note = Gwdb.insert_string base2 "NewBurialNote";
                burial_src = Gwdb.insert_string base2 "NewBurialSrc";
              }));
      let res = Gwdb_check_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"burial notes/sources diff"
        ~expected_person_diffs:1 ~expected_family_diffs:0 res)

let test_diff_person_psources () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_check_lib.Io.with_base bdir2 (fun base2 ->
          patch_p0 base2 (fun _ gen_p ->
              { gen_p with psources = Gwdb.insert_string base2 "NewPSources" }));
      let res = Gwdb_check_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"psources diff"
        ~expected_person_diffs:1 ~expected_family_diffs:0 res)

let test_diff_family_marriage_note_and_src () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_check_lib.Io.with_base bdir2 (fun base2 ->
          patch_f0 base2 (fun _ gen_f ->
              {
                gen_f with
                marriage_note = Gwdb.insert_string base2 "NewMNote";
                marriage_src = Gwdb.insert_string base2 "NewMSrc";
              }));
      let res = Gwdb_check_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"marriage notes/sources diff"
        ~expected_person_diffs:0 ~expected_family_diffs:1 res)

let test_diff_family_witnesses () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_check_lib.Io.with_base bdir2 (fun base2 ->
          patch_f0 base2 (fun _ gen_f ->
              { gen_f with witnesses = [| Gwdb.iper_of_int 0 |] }));
      let res = Gwdb_check_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"witnesses diff"
        ~expected_person_diffs:0 ~expected_family_diffs:1 res)

let test_diff_family_origin_file () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_check_lib.Io.with_base bdir2 (fun base2 ->
          patch_f0 base2 (fun _ gen_f ->
              {
                gen_f with
                origin_file = Gwdb.insert_string base2 "different.gw";
              }));
      let res = Gwdb_check_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"origin_file diff"
        ~expected_person_diffs:0 ~expected_family_diffs:1 res;
      let res_ignored =
        Gwdb_check_lib.Diff.compare_bases ~ignore_origin_file:true bdir1 bdir2
      in
      Alcotest.(check bool)
        "ignored origin_file equivalence" true
        (Gwdb_check_lib.Diff.is_equivalent res_ignored))

let test_diff_family_fsources () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_check_lib.Io.with_base bdir2 (fun base2 ->
          patch_f0 base2 (fun _ gen_f ->
              { gen_f with fsources = Gwdb.insert_string base2 "NewFSources" }));
      let res = Gwdb_check_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"fsources diff"
        ~expected_person_diffs:0 ~expected_family_diffs:1 res)

let v =
  [
    ( "gwdb-check",
      [
        Alcotest.test_case "diff_equivalent" `Quick test_diff_equivalent;
        Alcotest.test_case "diff_is_equivalent_variants" `Quick
          test_diff_is_equivalent_variants;
        Alcotest.test_case "diff_person_first_name" `Quick
          test_diff_person_first_name;
        Alcotest.test_case "diff_person_surname" `Quick test_diff_person_surname;
        Alcotest.test_case "diff_person_sex" `Quick test_diff_person_sex;
        Alcotest.test_case "diff_person_occupation" `Quick
          test_diff_person_occupation;
        Alcotest.test_case "diff_person_birth" `Quick test_diff_person_birth;
        Alcotest.test_case "diff_person_birth_place" `Quick
          test_diff_person_birth_place;
        Alcotest.test_case "diff_person_death" `Quick test_diff_person_death;
        Alcotest.test_case "diff_person_death_place" `Quick
          test_diff_person_death_place;
        Alcotest.test_case "diff_person_notes" `Quick test_diff_person_notes;
        Alcotest.test_case "diff_person_titles" `Quick test_diff_person_titles;
        Alcotest.test_case "diff_person_aliases" `Quick test_diff_person_aliases;
        Alcotest.test_case "diff_person_pevents" `Quick test_diff_person_pevents;
        Alcotest.test_case "diff_person_ascends" `Quick test_diff_person_ascends;
        Alcotest.test_case "diff_person_consang" `Quick test_diff_person_consang;
        Alcotest.test_case "diff_person_unions" `Quick test_diff_person_unions;
        Alcotest.test_case "diff_family_parents" `Quick test_diff_family_parents;
        Alcotest.test_case "diff_family_children" `Quick
          test_diff_family_children;
        Alcotest.test_case "diff_family_marriage" `Quick
          test_diff_family_marriage;
        Alcotest.test_case "diff_family_marriage_place" `Quick
          test_diff_family_marriage_place;
        Alcotest.test_case "diff_family_relation" `Quick
          test_diff_family_relation;
        Alcotest.test_case "diff_family_divorce" `Quick test_diff_family_divorce;
        Alcotest.test_case "diff_family_comment" `Quick test_diff_family_comment;
        Alcotest.test_case "diff_family_fevents" `Quick test_diff_family_fevents;
        Alcotest.test_case "diff_multiple_differences" `Quick
          test_diff_multiple_differences;
        Alcotest.test_case "diff_count_mismatch" `Quick test_diff_count_mismatch;
        Alcotest.test_case "diff_person_access" `Quick test_diff_person_access;
        Alcotest.test_case "diff_nldb" `Quick test_diff_nldb;
        Alcotest.test_case "verify_access_diff" `Quick test_verify_access_diff;
        Alcotest.test_case "search_indexes_identical" `Quick
          test_search_indexes_identical;
        Alcotest.test_case "search_indexes_diverged" `Quick
          test_search_indexes_diverged;
        Alcotest.test_case "search_indexes_file_missing" `Quick
          test_search_indexes_file_missing;
        Alcotest.test_case "diff_person_public_name" `Quick
          test_diff_person_public_name;
        Alcotest.test_case "diff_person_qualifiers" `Quick
          test_diff_person_qualifiers;
        Alcotest.test_case "diff_person_aliases_field" `Quick
          test_diff_person_aliases_field;
        Alcotest.test_case "diff_person_baptism" `Quick test_diff_person_baptism;
        Alcotest.test_case "diff_person_baptism_place" `Quick
          test_diff_person_baptism_place;
        Alcotest.test_case "diff_person_burial" `Quick test_diff_person_burial;
        Alcotest.test_case "diff_person_burial_place" `Quick
          test_diff_person_burial_place;
        Alcotest.test_case "diff_person_birth_note_and_src" `Quick
          test_diff_person_birth_note_and_src;
        Alcotest.test_case "diff_person_death_note_and_src" `Quick
          test_diff_person_death_note_and_src;
        Alcotest.test_case "diff_person_baptism_note_and_src" `Quick
          test_diff_person_baptism_note_and_src;
        Alcotest.test_case "diff_person_burial_note_and_src" `Quick
          test_diff_person_burial_note_and_src;
        Alcotest.test_case "diff_person_psources" `Quick
          test_diff_person_psources;
        Alcotest.test_case "diff_family_marriage_note_and_src" `Quick
          test_diff_family_marriage_note_and_src;
        Alcotest.test_case "diff_family_witnesses" `Quick
          test_diff_family_witnesses;
        Alcotest.test_case "diff_family_origin_file" `Quick
          test_diff_family_origin_file;
        Alcotest.test_case "diff_family_fsources" `Quick
          test_diff_family_fsources;
      ] );
  ]
