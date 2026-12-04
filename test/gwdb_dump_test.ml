(** Unit tests for Gwdb_dump_lib *)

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
    (Gwdb_dump_lib.Diff.is_equivalent res);
  match res with
  | Gwdb_dump_lib.Diff.Content_mismatch { person_diffs; family_diffs } ->
      Geneweb_test_utils.Check.int ~pos ~msg:(msg ^ ": person diffs")
        expected_person_diffs person_diffs;
      Geneweb_test_utils.Check.int ~pos ~msg:(msg ^ ": family diffs")
        expected_family_diffs family_diffs
  | _ -> Alcotest.fail (msg ^ ": expected Content_mismatch")

let test_access_strings () =
  Geneweb_test_utils.Check.string ~pos:__POS__ ~msg:"public access" "public"
    (Gwdb_dump_lib.Base_dump.string_of_access Def.Public);
  Geneweb_test_utils.Check.string ~pos:__POS__ ~msg:"private access" "private"
    (Gwdb_dump_lib.Base_dump.string_of_access Def.Private);
  Geneweb_test_utils.Check.string ~pos:__POS__ ~msg:"iftitles access" "iftitles"
    (Gwdb_dump_lib.Base_dump.string_of_access Def.IfTitles)

let test_diff_equivalent () =
  with_two_test_bases (fun bdir1 bdir2 ->
      let res = Gwdb_dump_lib.Diff.compare_bases bdir1 bdir2 in
      Geneweb_test_utils.Check.bool ~pos:__POS__
        ~msg:"identical databases are equivalent" true
        (Gwdb_dump_lib.Diff.is_equivalent res))

let test_diff_is_equivalent_variants () =
  Geneweb_test_utils.Check.bool ~pos:__POS__ ~msg:"Equivalent is true" true
    (Gwdb_dump_lib.Diff.is_equivalent Gwdb_dump_lib.Diff.Equivalent);
  Geneweb_test_utils.Check.bool ~pos:__POS__ ~msg:"Count_mismatch is false"
    false
    (Gwdb_dump_lib.Diff.is_equivalent
       (Gwdb_dump_lib.Diff.Count_mismatch
          { persons1 = 1; persons2 = 2; families1 = 1; families2 = 1 }));
  Geneweb_test_utils.Check.bool ~pos:__POS__ ~msg:"Content_mismatch is false"
    false
    (Gwdb_dump_lib.Diff.is_equivalent
       (Gwdb_dump_lib.Diff.Content_mismatch
          { person_diffs = 1; family_diffs = 0 }))

let test_diff_person_first_name () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_dump_lib.Io.with_base bdir2 (fun base2 ->
          patch_p0 base2 (fun _ gen_p ->
              {
                gen_p with
                first_name = Gwdb.insert_string base2 "DifferentFirstName";
              }));
      let res = Gwdb_dump_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"first name diff"
        ~expected_person_diffs:1 ~expected_family_diffs:0 res)

let test_diff_person_surname () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_dump_lib.Io.with_base bdir2 (fun base2 ->
          patch_p0 base2 (fun _ gen_p ->
              {
                gen_p with
                surname = Gwdb.insert_string base2 "DifferentSurname";
              }));
      let res = Gwdb_dump_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"surname diff"
        ~expected_person_diffs:1 ~expected_family_diffs:0 res)

let test_diff_person_sex () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_dump_lib.Io.with_base bdir2 (fun base2 ->
          patch_p0 base2 (fun _ gen_p ->
              let new_sex =
                if gen_p.sex = Def.Male then Def.Female else Def.Male
              in
              { gen_p with sex = new_sex }));
      let res = Gwdb_dump_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"sex diff"
        ~expected_person_diffs:1 ~expected_family_diffs:0 res)

let test_diff_person_occupation () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_dump_lib.Io.with_base bdir2 (fun base2 ->
          patch_p0 base2 (fun _ gen_p ->
              { gen_p with occupation = Gwdb.insert_string base2 "Astronomer" }));
      let res = Gwdb_dump_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"occupation diff"
        ~expected_person_diffs:1 ~expected_family_diffs:0 res)

let test_diff_person_birth () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_dump_lib.Io.with_base bdir2 (fun base2 ->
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
      let res = Gwdb_dump_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"birth date diff"
        ~expected_person_diffs:1 ~expected_family_diffs:0 res)

let test_diff_person_birth_place () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_dump_lib.Io.with_base bdir2 (fun base2 ->
          patch_p0 base2 (fun _ gen_p ->
              {
                gen_p with
                birth_place = Gwdb.insert_string base2 "NewBirthPlace";
              }));
      let res = Gwdb_dump_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"birth place diff"
        ~expected_person_diffs:1 ~expected_family_diffs:0 res)

let test_diff_person_death () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_dump_lib.Io.with_base bdir2 (fun base2 ->
          patch_p0 base2 (fun _ gen_p ->
              { gen_p with death = Def.DontKnowIfDead }));
      let res = Gwdb_dump_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"death diff"
        ~expected_person_diffs:1 ~expected_family_diffs:0 res)

let test_diff_person_death_place () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_dump_lib.Io.with_base bdir2 (fun base2 ->
          patch_p0 base2 (fun _ gen_p ->
              {
                gen_p with
                death_place = Gwdb.insert_string base2 "NewDeathPlace";
              }));
      let res = Gwdb_dump_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"death place diff"
        ~expected_person_diffs:1 ~expected_family_diffs:0 res)

let test_diff_person_notes () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_dump_lib.Io.with_base bdir2 (fun base2 ->
          patch_p0 base2 (fun _ gen_p ->
              {
                gen_p with
                notes = Gwdb.insert_string base2 "Modified biographical note";
              }));
      let res = Gwdb_dump_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"notes diff"
        ~expected_person_diffs:1 ~expected_family_diffs:0 res)

let test_diff_person_titles () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_dump_lib.Io.with_base bdir2 (fun base2 ->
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
      let res = Gwdb_dump_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"titles diff"
        ~expected_person_diffs:1 ~expected_family_diffs:0 res)

let test_diff_person_aliases () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_dump_lib.Io.with_base bdir2 (fun base2 ->
          patch_p0 base2 (fun _ gen_p ->
              let alias = Gwdb.insert_string base2 "FirstAlias" in
              { gen_p with first_names_aliases = [ alias ] }));
      let res = Gwdb_dump_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"aliases diff"
        ~expected_person_diffs:1 ~expected_family_diffs:0 res)

let test_diff_person_pevents () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_dump_lib.Io.with_base bdir2 (fun base2 ->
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
      let res = Gwdb_dump_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"pevents diff"
        ~expected_person_diffs:1 ~expected_family_diffs:0 res)

let test_diff_person_ascends () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_dump_lib.Io.with_base bdir2 (fun base2 ->
          let ip = Gwdb.iper_of_int 0 in
          let asc = Gwdb.gen_ascend_of_person (Gwdb.poi base2 ip) in
          let new_parents =
            match asc.Def.parents with
            | None -> Some (Gwdb.ifam_of_int 0)
            | Some _ -> None
          in
          Gwdb.patch_ascend base2 ip { asc with Def.parents = new_parents };
          Gwdb.commit_patches base2);
      let res = Gwdb_dump_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"ascends diff"
        ~expected_person_diffs:1 ~expected_family_diffs:0 res)

let test_diff_person_consang () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_dump_lib.Io.with_base bdir2 (fun base2 ->
          let ip = Gwdb.iper_of_int 0 in
          let asc = Gwdb.gen_ascend_of_person (Gwdb.poi base2 ip) in
          let new_asc = { asc with Def.consang = Adef.fix_of_float 0.25 } in
          Gwdb.patch_ascend base2 ip new_asc;
          Gwdb.commit_patches base2);
      let res = Gwdb_dump_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"consanguinity diff"
        ~expected_person_diffs:1 ~expected_family_diffs:0 res)

let test_diff_person_unions () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_dump_lib.Io.with_base bdir2 (fun base2 ->
          let ip = Gwdb.iper_of_int 0 in
          let u = Gwdb.gen_union_of_person (Gwdb.poi base2 ip) in
          let new_fams =
            if Array.length u.Def.family > 0 then [||]
            else [| Gwdb.ifam_of_int 0 |]
          in
          Gwdb.patch_union base2 ip { Def.family = new_fams };
          Gwdb.commit_patches base2);
      let res = Gwdb_dump_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"unions diff"
        ~expected_person_diffs:1 ~expected_family_diffs:0 res)

let test_diff_family_parents () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_dump_lib.Io.with_base bdir2 (fun base2 ->
          let ifam = Gwdb.ifam_of_int 0 in
          let f = Gwdb.foi base2 ifam in
          let c = Gwdb.gen_couple_of_family f in
          let new_c = Adef.couple (Adef.mother c) (Adef.father c) in
          Gwdb.patch_couple base2 ifam new_c;
          Gwdb.commit_patches base2);
      let res = Gwdb_dump_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"family parents diff"
        ~expected_person_diffs:0 ~expected_family_diffs:1 res)

let test_diff_family_children () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_dump_lib.Io.with_base bdir2 (fun base2 ->
          let ifam = Gwdb.ifam_of_int 0 in
          let f = Gwdb.foi base2 ifam in
          let d = Gwdb.gen_descend_of_family f in
          let new_ch =
            if Array.length d.Def.children > 0 then [||]
            else [| Gwdb.iper_of_int 0 |]
          in
          Gwdb.patch_descend base2 ifam { Def.children = new_ch };
          Gwdb.commit_patches base2);
      let res = Gwdb_dump_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"family children diff"
        ~expected_person_diffs:0 ~expected_family_diffs:1 res)

let test_diff_family_marriage () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_dump_lib.Io.with_base bdir2 (fun base2 ->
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
      let res = Gwdb_dump_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"marriage date diff"
        ~expected_person_diffs:0 ~expected_family_diffs:1 res)

let test_diff_family_marriage_place () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_dump_lib.Io.with_base bdir2 (fun base2 ->
          patch_f0 base2 (fun _ gen_f ->
              {
                gen_f with
                marriage_place = Gwdb.insert_string base2 "NewMarriagePlace";
              }));
      let res = Gwdb_dump_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"marriage place diff"
        ~expected_person_diffs:0 ~expected_family_diffs:1 res)

let test_diff_family_relation () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_dump_lib.Io.with_base bdir2 (fun base2 ->
          patch_f0 base2 (fun _ gen_f ->
              let new_rel =
                if gen_f.relation = Def.Married then Def.NoSexesCheckNotMarried
                else Def.Married
              in
              { gen_f with relation = new_rel }));
      let res = Gwdb_dump_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"relation kind diff"
        ~expected_person_diffs:0 ~expected_family_diffs:1 res)

let test_diff_family_divorce () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_dump_lib.Io.with_base bdir2 (fun base2 ->
          patch_f0 base2 (fun _ gen_f ->
              let new_div =
                match gen_f.divorce with
                | Def.Divorced _ -> Def.NotDivorced
                | _ -> Def.Separated
              in
              { gen_f with divorce = new_div }));
      let res = Gwdb_dump_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"divorce diff"
        ~expected_person_diffs:0 ~expected_family_diffs:1 res)

let test_diff_family_comment () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_dump_lib.Io.with_base bdir2 (fun base2 ->
          patch_f0 base2 (fun _ gen_f ->
              {
                gen_f with
                comment = Gwdb.insert_string base2 "Modified family comment";
              }));
      let res = Gwdb_dump_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"family comment diff"
        ~expected_person_diffs:0 ~expected_family_diffs:1 res)

let test_diff_family_fevents () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_dump_lib.Io.with_base bdir2 (fun base2 ->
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
      let res = Gwdb_dump_lib.Diff.compare_bases bdir1 bdir2 in
      check_content_mismatch ~pos:__POS__ ~msg:"family fevents diff"
        ~expected_person_diffs:0 ~expected_family_diffs:1 res)

let test_diff_multiple_differences () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_dump_lib.Io.with_base bdir2 (fun base2 ->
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
      let res = Gwdb_dump_lib.Diff.compare_bases bdir1 bdir2 in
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
      let res = Gwdb_dump_lib.Diff.compare_bases bdir1 bdir2 in
      Geneweb_test_utils.Check.bool ~pos:__POS__
        ~msg:"different counts is not equivalent" false
        (Gwdb_dump_lib.Diff.is_equivalent res);
      match res with
      | Gwdb_dump_lib.Diff.Count_mismatch
          { persons1; persons2; families1; families2 } ->
          Geneweb_test_utils.Check.bool ~pos:__POS__ ~msg:"persons mismatch"
            true (persons1 <> persons2);
          Geneweb_test_utils.Check.bool ~pos:__POS__ ~msg:"families mismatch"
            true (families1 <> families2)
      | _ -> Alcotest.fail "Expected Count_mismatch")

let test_diff_access_promotion () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_dump_lib.Io.with_base bdir1 (fun base1 ->
          patch_p0 base1 (fun _ gen_p -> { gen_p with access = Def.IfTitles }));
      Gwdb_dump_lib.Io.with_base bdir2 (fun base2 ->
          patch_p0 base2 (fun _ gen_p -> { gen_p with access = Def.Public }));
      let strict_res =
        Gwdb_dump_lib.Diff.compare_bases ~allow_access_promotions:false bdir1
          bdir2
      in
      Geneweb_test_utils.Check.bool ~pos:__POS__
        ~msg:"strict diff flags access difference" false
        (Gwdb_dump_lib.Diff.is_equivalent strict_res);
      let promo_res =
        Gwdb_dump_lib.Diff.compare_bases ~allow_access_promotions:true bdir1
          bdir2
      in
      Geneweb_test_utils.Check.bool ~pos:__POS__
        ~msg:"whitelisted promotion is equivalent" true
        (Gwdb_dump_lib.Diff.is_equivalent promo_res))

let test_diff_nldb () =
  with_two_test_bases (fun bdir1 bdir2 ->
      let res_same = Gwdb_dump_lib.Diff.compare_nldb bdir1 bdir2 in
      Geneweb_test_utils.Check.bool ~pos:__POS__ ~msg:"identical nldb is ok"
        true (Result.is_ok res_same);
      Gwdb_dump_lib.Io.with_base bdir2 (fun base2 ->
          let nldb = Gwdb.read_nldb base2 in
          let extra = (Def.NLDB.PgNotes, ([ "extra_page" ], [])) in
          Gwdb.write_nldb base2 (extra :: nldb));
      let res_diff = Gwdb_dump_lib.Diff.compare_nldb bdir1 bdir2 in
      Geneweb_test_utils.Check.bool ~pos:__POS__
        ~msg:"different nldb returns error" true (Result.is_error res_diff))

let test_verify_access_diff () =
  with_two_test_bases (fun bdir1 bdir2 ->
      let res_same = Gwdb_dump_lib.Base_dump.verify_access_diff bdir1 bdir2 in
      Geneweb_test_utils.Check.bool ~pos:__POS__
        ~msg:"identical bases verified access diff" true (Result.is_ok res_same);

      (* Whitelisted IfTitles -> Public promotion *)
      Gwdb_dump_lib.Io.with_base bdir1 (fun base1 ->
          patch_p0 base1 (fun _ gen_p -> { gen_p with access = Def.IfTitles }));
      Gwdb_dump_lib.Io.with_base bdir2 (fun base2 ->
          patch_p0 base2 (fun _ gen_p -> { gen_p with access = Def.Public }));
      let res_promo = Gwdb_dump_lib.Base_dump.verify_access_diff bdir1 bdir2 in
      Geneweb_test_utils.Check.bool ~pos:__POS__
        ~msg:"whitelisted promotion passes verification" true
        (Result.is_ok res_promo);

      (* Unexpected Public -> Private change *)
      Gwdb_dump_lib.Io.with_base bdir1 (fun base1 ->
          patch_p0 base1 (fun _ gen_p -> { gen_p with access = Def.Public }));
      Gwdb_dump_lib.Io.with_base bdir2 (fun base2 ->
          patch_p0 base2 (fun _ gen_p -> { gen_p with access = Def.Private }));
      let res_bad = Gwdb_dump_lib.Base_dump.verify_access_diff bdir1 bdir2 in
      Geneweb_test_utils.Check.bool ~pos:__POS__
        ~msg:"unexpected access change fails verification" true
        (Result.is_error res_bad))

let test_nldb_page_strings () =
  let ip = Gwdb.iper_of_int 42 in
  let ifam = Gwdb.ifam_of_int 7 in
  Geneweb_test_utils.Check.string ~pos:__POS__ ~msg:"PgInd" "PgInd(42)"
    (Gwdb_dump_lib.Base_dump.string_of_nldb_page (Def.NLDB.PgInd ip));
  Geneweb_test_utils.Check.string ~pos:__POS__ ~msg:"PgFam" "PgFam(7)"
    (Gwdb_dump_lib.Base_dump.string_of_nldb_page (Def.NLDB.PgFam ifam));
  Geneweb_test_utils.Check.string ~pos:__POS__ ~msg:"PgNotes" "PgNotes"
    (Gwdb_dump_lib.Base_dump.string_of_nldb_page Def.NLDB.PgNotes);
  Geneweb_test_utils.Check.string ~pos:__POS__ ~msg:"PgMisc" "PgMisc(foo)"
    (Gwdb_dump_lib.Base_dump.string_of_nldb_page (Def.NLDB.PgMisc "foo"));
  Geneweb_test_utils.Check.string ~pos:__POS__ ~msg:"PgWizard" "PgWizard(bar)"
    (Gwdb_dump_lib.Base_dump.string_of_nldb_page (Def.NLDB.PgWizard "bar"))

let test_dump_all_execution () =
  with_test_base (fun bdir ->
      Gwdb_dump_lib.Base_dump.dump_all bdir;
      Geneweb_test_utils.Check.bool ~pos:__POS__
        ~msg:"dump_all completed without error" true true)

let test_dump_keys_and_indexes () =
  with_test_base (fun bdir ->
      Gwdb_dump_lib.Base_dump.dump_keys bdir;
      Gwdb_dump_lib.Base_dump.dump_keys ~max:2 bdir;
      Gwdb_dump_lib.Search_index.dump_all bdir;
      Gwdb_dump_lib.Io.with_base bdir (fun base ->
          let np = Gwdb.nb_of_persons base in
          Gwdb_dump_lib.Name_index.verify base np;
          Geneweb_test_utils.Check.bool ~pos:__POS__ ~msg:"name index verified"
            true true);
      let base_file = Filename.concat bdir "base" in
      Gwdb_dump_lib.Io.with_secure_in_bin base_file (fun ic ->
          let len = in_channel_length ic in
          Geneweb_test_utils.Check.bool ~pos:__POS__
            ~msg:"secure read succeeded" true (len > 0)))

let test_selective_dump () =
  with_test_base (fun bdir ->
      Gwdb_dump_lib.Base_dump.dump_stats bdir;
      Gwdb_dump_lib.Base_dump.dump_patches bdir;
      Gwdb_dump_lib.Base_dump.dump_notes_links bdir;
      Gwdb_dump_lib.Base_dump.dump_search_index bdir;
      let res_p_ok = Gwdb_dump_lib.Base_dump.dump_person bdir 0 in
      Geneweb_test_utils.Check.bool ~pos:__POS__
        ~msg:"dump valid person succeeds" true (Result.is_ok res_p_ok);
      let res_p_bad = Gwdb_dump_lib.Base_dump.dump_person bdir 999999 in
      Geneweb_test_utils.Check.bool ~pos:__POS__
        ~msg:"dump invalid person fails gracefully" true
        (Result.is_error res_p_bad);
      let res_f_ok = Gwdb_dump_lib.Base_dump.dump_family bdir 0 in
      Geneweb_test_utils.Check.bool ~pos:__POS__
        ~msg:"dump valid family succeeds" true (Result.is_ok res_f_ok);
      let res_f_bad = Gwdb_dump_lib.Base_dump.dump_family bdir 999999 in
      Geneweb_test_utils.Check.bool ~pos:__POS__
        ~msg:"dump invalid family fails gracefully" true
        (Result.is_error res_f_bad))

let v =
  [
    ( "gwdb-dump",
      [
        Alcotest.test_case "access_strings" `Quick test_access_strings;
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
        Alcotest.test_case "diff_access_promotion" `Quick
          test_diff_access_promotion;
        Alcotest.test_case "diff_nldb" `Quick test_diff_nldb;
        Alcotest.test_case "verify_access_diff" `Quick test_verify_access_diff;
        Alcotest.test_case "nldb_page_strings" `Quick test_nldb_page_strings;
        Alcotest.test_case "dump_all_execution" `Quick test_dump_all_execution;
        Alcotest.test_case "dump_keys_and_indexes" `Quick
          test_dump_keys_and_indexes;
        Alcotest.test_case "selective_dump" `Quick test_selective_dump;
      ] );
  ]
