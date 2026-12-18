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

let test_access_strings () =
  Geneweb_test_utils.Check.string ~pos:__POS__ ~msg:"public access" "public"
    (Gwdb_dump_lib.Base_dump.string_of_access Def.Public);
  Geneweb_test_utils.Check.string ~pos:__POS__ ~msg:"private access" "private"
    (Gwdb_dump_lib.Base_dump.string_of_access Def.Private);
  Geneweb_test_utils.Check.string ~pos:__POS__ ~msg:"iftitles access" "iftitles"
    (Gwdb_dump_lib.Base_dump.string_of_access Def.IfTitles)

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
        Alcotest.test_case "nldb_page_strings" `Quick test_nldb_page_strings;
        Alcotest.test_case "dump_all_execution" `Quick test_dump_all_execution;
        Alcotest.test_case "dump_keys_and_indexes" `Quick
          test_dump_keys_and_indexes;
        Alcotest.test_case "selective_dump" `Quick test_selective_dump;
      ] );
  ]
