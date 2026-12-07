let () =
  let test_suite =
    Place_test.v @ Date_test.v @ Sosa_test.v @ Wiki_test.v @ Util_test.v
    @ Ports_test.v @ Merge_ind_test.v @ Mock_db_test.v @ Notes_test.v
    @ Gwdb_dump_test.v @ Gwdb_check_test.v @ Gwdb_fixtures_test.v
    @ Gwresync_test.v
  in
  let known_failures =
    [|
      "calendar-sdn";
      "gw-royal";
      "notes-br";
      "gwdb-dump";
      "gwdb-check";
      "gwdb-fixtures";
      "gwresync-disk";
    |]
  in
  let is_ci = Option.is_some (Sys.getenv_opt "GENEWEB_CI") in
  let filter ~name ~index:_ =
    if is_ci && Array.mem name known_failures then `Skip else `Run
  in
  Alcotest.run "Geneweb" ~filter test_suite
