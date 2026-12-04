(** Unit tests for Gwdb_dump_lib *)

let temp_dir prefix =
  let tmp = Filename.temp_file prefix "" in
  Sys.remove tmp;
  Unix.mkdir tmp 0o755;
  tmp

let with_test_base f =
  let tmp = temp_dir "gwdb_dump_test_" in
  let bdir = Filename.concat tmp "test.gwb" in
  let ged = Filename.concat "assets" "abc.ged" in
  Ged2gwb_lib.State.in_file := ged;
  Ged2gwb_lib.State.out_file := bdir;
  let state = Ged2gwb_lib.State.make () in
  let _ = Ged2gwb_lib.make_base state in
  Fun.protect ~finally:(fun () -> Files.rm_rf tmp) (fun () -> f bdir)

let with_two_test_bases f =
  with_test_base (fun bdir1 -> with_test_base (fun bdir2 -> f bdir1 bdir2))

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

let test_diff_content_mismatch () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_dump_lib.Io.with_base bdir2 (fun base2 ->
          let ip = Gwdb.iper_of_int 0 in
          let p = Gwdb.poi base2 ip in
          let istr = Gwdb.insert_string base2 "Astronomer" in
          let gen_p =
            { (Gwdb.gen_person_of_person p) with occupation = istr }
          in
          Gwdb.patch_person base2 ip gen_p;
          Gwdb.commit_patches base2);
      let res = Gwdb_dump_lib.Diff.compare_bases bdir1 bdir2 in
      Geneweb_test_utils.Check.bool ~pos:__POS__
        ~msg:"different occupations cause mismatch" false
        (Gwdb_dump_lib.Diff.is_equivalent res))

let test_diff_access_promotion () =
  with_two_test_bases (fun bdir1 bdir2 ->
      Gwdb_dump_lib.Io.with_base bdir1 (fun base1 ->
          let ip = Gwdb.iper_of_int 0 in
          let p = Gwdb.poi base1 ip in
          let gen_p =
            { (Gwdb.gen_person_of_person p) with access = Def.IfTitles }
          in
          Gwdb.patch_person base1 ip gen_p;
          Gwdb.commit_patches base1);
      Gwdb_dump_lib.Io.with_base bdir2 (fun base2 ->
          let ip = Gwdb.iper_of_int 0 in
          let p = Gwdb.poi base2 ip in
          let gen_p =
            { (Gwdb.gen_person_of_person p) with access = Def.Public }
          in
          Gwdb.patch_person base2 ip gen_p;
          Gwdb.commit_patches base2);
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

let test_dump_all_execution () =
  with_test_base (fun bdir ->
      Gwdb_dump_lib.Base_dump.dump_all bdir;
      Geneweb_test_utils.Check.bool ~pos:__POS__
        ~msg:"dump_all completed without error" true true)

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
        Alcotest.test_case "diff_content_mismatch" `Quick
          test_diff_content_mismatch;
        Alcotest.test_case "diff_access_promotion" `Quick
          test_diff_access_promotion;
        Alcotest.test_case "dump_all_execution" `Quick test_dump_all_execution;
        Alcotest.test_case "selective_dump" `Quick test_selective_dump;
      ] );
  ]
