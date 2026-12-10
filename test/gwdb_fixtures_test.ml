(** Unit tests for Gwdb_fixtures_lib *)

let temp_dir prefix =
  let tmp = Filename.temp_file prefix "" in
  Sys.remove tmp;
  Unix.mkdir tmp 0o755;
  tmp

let with_test_base f =
  let tmp = temp_dir "gwdb_fixtures_test_" in
  let bdir = Filename.concat tmp "test.gwb" in
  let ged = Filename.concat "assets" "abc.ged" in
  Ged2gwb_lib.State.in_file := ged;
  Ged2gwb_lib.State.out_file := bdir;
  let state = Ged2gwb_lib.State.make () in
  let _ = Ged2gwb_lib.make_base state in
  Fun.protect ~finally:(fun () -> Files.rm_rf tmp) (fun () -> f bdir)

let with_empty_test_base f =
  let tmp = temp_dir "gwdb_fixtures_empty_" in
  let bdir = Filename.concat tmp "empty.gwb" in
  let ged = Filename.concat tmp "empty.ged" in
  let oc = open_out ged in
  output_string oc
    "0 HEAD\n\
     1 GEDC\n\
     2 VERS 5.5.1\n\
     2 FORM LINEAGE-LINKED\n\
     1 CHAR UTF-8\n\
     0 TRLR\n";
  close_out oc;
  Ged2gwb_lib.State.in_file := ged;
  Ged2gwb_lib.State.out_file := bdir;
  let state = Ged2gwb_lib.State.make () in
  let _ = Ged2gwb_lib.make_base state in
  Fun.protect ~finally:(fun () -> Files.rm_rf tmp) (fun () -> f bdir)

let test_scenario_mode_parsing () =
  let modes =
    [
      ("light", Gwdb_fixtures_lib.Light);
      ("heavy", Gwdb_fixtures_lib.Heavy);
      ("vital_events", Gwdb_fixtures_lib.Vital_events);
      ("vitals", Gwdb_fixtures_lib.Vital_events);
      ("identity", Gwdb_fixtures_lib.Identity);
      ("topology", Gwdb_fixtures_lib.Topology);
      ("graph", Gwdb_fixtures_lib.Topology);
      ("notes", Gwdb_fixtures_lib.Notes);
      ("full", Gwdb_fixtures_lib.Full);
      ("comprehensive", Gwdb_fixtures_lib.Full);
      ("corrupt", Gwdb_fixtures_lib.Corrupt);
      ("integrity", Gwdb_fixtures_lib.Corrupt);
    ]
  in
  List.iter
    (fun (str, exp_mode) ->
      match Gwdb_fixtures_lib.scenario_mode_of_string str with
      | Ok mode ->
          Geneweb_test_utils.Check.bool ~pos:__POS__
            ~msg:(Printf.sprintf "mode %s parsed correctly" str)
            true (mode = exp_mode)
      | Error err ->
          Alcotest.fail (Printf.sprintf "Failed to parse mode '%s': %s" str err))
    modes;
  let err_res = Gwdb_fixtures_lib.scenario_mode_of_string "invalid_mode" in
  Geneweb_test_utils.Check.bool ~pos:__POS__
    ~msg:"invalid mode string fails gracefully" true (Result.is_error err_res)

let test_vital_events_scenario () =
  with_test_base (fun bdir ->
      let res_create =
        Gwdb_fixtures_lib.Patch.create_scenario bdir
          Gwdb_fixtures_lib.Vital_events
      in
      Geneweb_test_utils.Check.bool ~pos:__POS__
        ~msg:"create vital_events succeeds" true (Result.is_ok res_create);
      let res_assert =
        Gwdb_fixtures_lib.Patch.assert_preserved bdir
          Gwdb_fixtures_lib.Vital_events
      in
      Geneweb_test_utils.Check.bool ~pos:__POS__
        ~msg:"assert preserved vital_events succeeds" true
        (Result.is_ok res_assert))

let test_identity_scenario () =
  with_test_base (fun bdir ->
      let res_create =
        Gwdb_fixtures_lib.Patch.create_scenario bdir Gwdb_fixtures_lib.Identity
      in
      Geneweb_test_utils.Check.bool ~pos:__POS__ ~msg:"create identity succeeds"
        true (Result.is_ok res_create);
      let res_assert =
        Gwdb_fixtures_lib.Patch.assert_preserved bdir Gwdb_fixtures_lib.Identity
      in
      Geneweb_test_utils.Check.bool ~pos:__POS__
        ~msg:"assert preserved identity succeeds" true (Result.is_ok res_assert))

let test_topology_scenario () =
  with_test_base (fun bdir ->
      let res_create =
        Gwdb_fixtures_lib.Patch.create_scenario bdir Gwdb_fixtures_lib.Topology
      in
      Geneweb_test_utils.Check.bool ~pos:__POS__ ~msg:"create topology succeeds"
        true (Result.is_ok res_create);
      let res_assert =
        Gwdb_fixtures_lib.Patch.assert_preserved bdir Gwdb_fixtures_lib.Topology
      in
      Geneweb_test_utils.Check.bool ~pos:__POS__
        ~msg:"assert preserved topology succeeds" true (Result.is_ok res_assert))

let test_notes_scenario () =
  with_test_base (fun bdir ->
      let res_create =
        Gwdb_fixtures_lib.Patch.create_scenario bdir Gwdb_fixtures_lib.Notes
      in
      Geneweb_test_utils.Check.bool ~pos:__POS__ ~msg:"create notes succeeds"
        true (Result.is_ok res_create);
      let res_assert =
        Gwdb_fixtures_lib.Patch.assert_preserved bdir Gwdb_fixtures_lib.Notes
      in
      Geneweb_test_utils.Check.bool ~pos:__POS__
        ~msg:"assert preserved notes succeeds" true (Result.is_ok res_assert))

let test_light_and_heavy_scenarios () =
  with_test_base (fun bdir ->
      let res_light =
        Gwdb_fixtures_lib.Patch.create_scenario bdir Gwdb_fixtures_lib.Light
      in
      Geneweb_test_utils.Check.bool ~pos:__POS__
        ~msg:"create light scenario succeeds" true (Result.is_ok res_light);
      let res_assert_light =
        Gwdb_fixtures_lib.Patch.assert_preserved bdir Gwdb_fixtures_lib.Light
      in
      Geneweb_test_utils.Check.bool ~pos:__POS__
        ~msg:"assert preserved light succeeds" true
        (Result.is_ok res_assert_light));
  with_test_base (fun bdir ->
      let res_heavy =
        Gwdb_fixtures_lib.Patch.create_scenario bdir Gwdb_fixtures_lib.Heavy
      in
      Geneweb_test_utils.Check.bool ~pos:__POS__
        ~msg:"create heavy scenario succeeds" true (Result.is_ok res_heavy);
      let res_assert_heavy =
        Gwdb_fixtures_lib.Patch.assert_preserved bdir Gwdb_fixtures_lib.Heavy
      in
      Geneweb_test_utils.Check.bool ~pos:__POS__
        ~msg:"assert preserved heavy succeeds" true
        (Result.is_ok res_assert_heavy))

let test_full_scenario () =
  with_test_base (fun bdir ->
      let res_full =
        Gwdb_fixtures_lib.Patch.create_scenario bdir Gwdb_fixtures_lib.Full
      in
      Geneweb_test_utils.Check.bool ~pos:__POS__ ~msg:"create full succeeds"
        true (Result.is_ok res_full);
      let res_assert =
        Gwdb_fixtures_lib.Patch.assert_preserved bdir Gwdb_fixtures_lib.Full
      in
      Geneweb_test_utils.Check.bool ~pos:__POS__
        ~msg:"assert preserved full succeeds" true (Result.is_ok res_assert))

let test_empty_database_handling () =
  with_empty_test_base (fun bdir ->
      let res_create =
        Gwdb_fixtures_lib.Patch.create_scenario bdir Gwdb_fixtures_lib.Light
      in
      Geneweb_test_utils.Check.bool ~pos:__POS__
        ~msg:"create on empty fails gracefully" true
        (Result.is_error res_create);
      let res_assert =
        Gwdb_fixtures_lib.Patch.assert_preserved bdir Gwdb_fixtures_lib.Light
      in
      Geneweb_test_utils.Check.bool ~pos:__POS__
        ~msg:"assert on empty fails gracefully" true
        (Result.is_error res_assert))

let test_individual_patches () =
  with_test_base (fun bdir ->
      Gwdb_fixtures_lib.Patch.apply_occupation bdir 0 "Botanist";
      Gwdb_fixtures_lib.Patch.apply_name bdir 0 "Gregor" "Mendel";
      Gwdb_fixtures_lib.Io.with_base bdir (fun base ->
          let ip = Gwdb.iper_of_int 0 in
          let p = Gwdb.poi base ip in
          let occ = Gwdb.sou base (Gwdb.get_occupation p) in
          let fn = Gwdb.p_first_name base p in
          let sn = Gwdb.p_surname base p in
          Geneweb_test_utils.Check.string ~pos:__POS__
            ~msg:"occupation was patched" "Botanist" occ;
          Geneweb_test_utils.Check.string ~pos:__POS__
            ~msg:"first name was patched" "Gregor" fn;
          Geneweb_test_utils.Check.string ~pos:__POS__
            ~msg:"surname was patched" "Mendel" sn))

let test_corrupt_scenario () =
  with_test_base (fun bdir ->
      let res_create =
        Gwdb_fixtures_lib.Patch.create_scenario bdir Gwdb_fixtures_lib.Corrupt
      in
      Geneweb_test_utils.Check.bool ~pos:__POS__ ~msg:"create corrupt succeeds"
        true (Result.is_ok res_create);
      let res_before =
        Gwdb_fixtures_lib.Patch.assert_preserved bdir Gwdb_fixtures_lib.Corrupt
      in
      Geneweb_test_utils.Check.bool ~pos:__POS__
        ~msg:"assert preserved fails on corrupt state before fix" true
        (Result.is_error res_before);
      Gwdb_fixtures_lib.Io.with_base bdir (fun base ->
          let person_fixes =
            [ Geneweb.Fixbase.fix_invalid_occurrence_number ]
          in
          let family_fixes = [ Geneweb.Fixbase.fix_family_divorce ] in
          let _ =
            Geneweb.Fixbase.perform_fixes ~report:None
              ~progress:(fun _ _ -> ())
              ~base ~person_fixes ~family_fixes
          in
          Gwdb.commit_patches base);
      let res_after =
        Gwdb_fixtures_lib.Patch.assert_preserved bdir Gwdb_fixtures_lib.Corrupt
      in
      Geneweb_test_utils.Check.bool ~pos:__POS__
        ~msg:"assert preserved succeeds after fix" true (Result.is_ok res_after))

let test_scenario_with_gwresync mode () =
  with_test_base (fun bdir ->
      let res_create = Gwdb_fixtures_lib.Patch.create_scenario bdir mode in
      Geneweb_test_utils.Check.bool ~pos:__POS__ ~msg:"create scenario succeeds"
        true (Result.is_ok res_create);
      let opts =
        {
          Gwresync_lib.default_options with
          bname = bdir;
          fast = true;
          no_consang = false;
          verbosity = 0;
        }
      in
      Gwresync_lib.execute opts;
      let res_assert = Gwdb_fixtures_lib.Patch.assert_preserved bdir mode in
      Geneweb_test_utils.Check.bool ~pos:__POS__
        ~msg:"assert preserved after gwresync succeeds" true
        (Result.is_ok res_assert))

let v =
  [
    ( "gwdb-fixtures",
      [
        Alcotest.test_case "scenario_mode_parsing" `Quick
          test_scenario_mode_parsing;
        Alcotest.test_case "vital_events_scenario" `Quick
          test_vital_events_scenario;
        Alcotest.test_case "identity_scenario" `Quick test_identity_scenario;
        Alcotest.test_case "topology_scenario" `Quick test_topology_scenario;
        Alcotest.test_case "notes_scenario" `Quick test_notes_scenario;
        Alcotest.test_case "light_and_heavy_scenarios" `Quick
          test_light_and_heavy_scenarios;
        Alcotest.test_case "full_scenario" `Quick test_full_scenario;
        Alcotest.test_case "corrupt_scenario" `Quick test_corrupt_scenario;
        Alcotest.test_case "empty_database_handling" `Quick
          test_empty_database_handling;
        Alcotest.test_case "individual_patches" `Quick test_individual_patches;
        Alcotest.test_case "scenario_with_gwresync_light" `Quick
          (test_scenario_with_gwresync Gwdb_fixtures_lib.Light);
        Alcotest.test_case "scenario_with_gwresync_full" `Quick
          (test_scenario_with_gwresync Gwdb_fixtures_lib.Full);
      ] );
  ]
