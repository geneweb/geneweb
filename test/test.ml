let () =
  let test_suite =
    Place_test.v @ Date_test.v @ Sosa_test.v @ Wiki_test.v @ Util_test.v
    @ Ports_test.v @ Merge_ind_test.v @ Mock_db_test.v @ Notes_test.v
    @ Gwdb_dump_test.v @ Gwdb_check_test.v @ Gwdb_fixtures_test.v
    @ Gwresync_test.v
  in
  let known_failures = [| "calendar-sdn"; "gw-royal"; "notes-br" |] in
  let disk_dependent_tests =
    [| "gwdb-dump"; "gwdb-check"; "gwdb-fixtures"; "gwresync-disk" |]
  in
  let is_ci = Option.is_some (Sys.getenv_opt "GENEWEB_CI") in
  let skip_known_failures =
    is_ci
    || Option.is_some (Sys.getenv_opt "GENEWEB_SKIP_KNOWN_FAILURES")
    || Option.is_some (Sys.getenv_opt "SKIP_KNOWN_FAILURES")
  in
  let skip_disk_tests =
    (is_ci && not (Option.is_some (Sys.getenv_opt "GENEWEB_RUN_DISK_TESTS")))
    || Option.is_some (Sys.getenv_opt "GENEWEB_SKIP_DISK_TESTS")
    || Option.is_some (Sys.getenv_opt "SKIP_DISK_TESTS")
  in
  let filter ~name ~index:_ =
    if skip_known_failures && Array.mem name known_failures then `Skip
    else if skip_disk_tests && Array.mem name disk_dependent_tests then `Skip
    else `Run
  in
  Alcotest.run "Geneweb" ~filter test_suite
