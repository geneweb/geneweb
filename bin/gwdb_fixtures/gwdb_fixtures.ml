type command =
  | Create_scenario of { path : string; mode : Gwdb_fixtures_lib.scenario_mode }
  | Assert_preserved of {
      path : string;
      mode : Gwdb_fixtures_lib.scenario_mode;
    }
  | Patch_occupation of { path : string; iper : int; occ : string }
  | Patch_name of {
      path : string;
      iper : int;
      first_name : string;
      surname : string;
    }

type cli_error =
  | Help
  | Missing_args
  | Missing_path
  | Unknown_cmd of string
  | Generic_error of string

let opt_arg argv idx default =
  if Array.length argv > idx then argv.(idx) else default

let opt_int_arg argv idx default =
  if Array.length argv > idx then
    Option.value (int_of_string_opt argv.(idx)) ~default
  else default

let print_usage prog =
  Printf.eprintf
    "Usage: %s <command> <path> [options]\n\n\
     Commands:\n\
    \  create_scenario <path> [mode]             Generate test patch scenario\n\
    \    Modes: light, heavy, vital_events, identity, topology, notes, full, \
     corrupt (default: light)\n\
    \  assert_preserved <path> [mode]            Assert patched entities were \
     preserved\n\
    \    Modes: light, heavy, vital_events, identity, topology, notes, full, \
     corrupt (default: light)\n\
    \  patch_occupation <path> [iper] [occ]      Patch occupation for a person \
     (default iper=0)\n\
    \  patch_name <path> [iper] [fn] [sn]        Patch first name and surname \
     (default iper=0)\n"
    prog

let parse argv =
  if Array.length argv < 2 then Error Missing_args
  else
    let cmd = argv.(1) in
    if cmd = "--help" || cmd = "-h" || cmd = "help" then Error Help
    else if Array.length argv < 3 then Error Missing_path
    else
      let path = argv.(2) in
      match cmd with
      | "create_scenario" | "create_patches" -> (
          let mode_str = opt_arg argv 3 "light" in
          match Gwdb_fixtures_lib.scenario_mode_of_string mode_str with
          | Ok mode -> Ok (Create_scenario { path; mode })
          | Error err -> Error (Generic_error err))
      | "assert_preserved" -> (
          let mode_str = opt_arg argv 3 "light" in
          match Gwdb_fixtures_lib.scenario_mode_of_string mode_str with
          | Ok mode -> Ok (Assert_preserved { path; mode })
          | Error err -> Error (Generic_error err))
      | "patch_occupation" | "patch" ->
          let iper = opt_int_arg argv 3 0 in
          let occ = opt_arg argv 4 "Patched" in
          Ok (Patch_occupation { path; iper; occ })
      | "patch_name" ->
          let iper = opt_int_arg argv 3 0 in
          let first_name = opt_arg argv 4 "NewFirst" in
          let surname = opt_arg argv 5 "NewSurname" in
          Ok (Patch_name { path; iper; first_name; surname })
      | other -> Error (Unknown_cmd other)

let dispatch = function
  | Create_scenario { path; mode } -> (
      match Gwdb_fixtures_lib.Patch.create_scenario path mode with
      | Ok () -> ()
      | Error err ->
          Printf.eprintf "Create scenario failed: %s\n" err;
          exit 1)
  | Assert_preserved { path; mode } -> (
      match Gwdb_fixtures_lib.Patch.assert_preserved path mode with
      | Ok () -> ()
      | Error err ->
          Printf.eprintf "Assert preserved failed: %s\n" err;
          exit 1)
  | Patch_occupation { path; iper; occ } ->
      Gwdb_fixtures_lib.Patch.apply_occupation path iper occ
  | Patch_name { path; iper; first_name; surname } ->
      Gwdb_fixtures_lib.Patch.apply_name path iper first_name surname

let run argv =
  match parse argv with
  | Error Help ->
      print_usage argv.(0);
      exit 0
  | Error Missing_args ->
      print_usage argv.(0);
      exit 1
  | Error Missing_path ->
      Printf.eprintf "Error: Missing required database path.\n\n";
      print_usage argv.(0);
      exit 1
  | Error (Unknown_cmd cmd) ->
      Printf.eprintf "Unknown command: %s\n\n" cmd;
      print_usage argv.(0);
      exit 1
  | Error (Generic_error err) ->
      Printf.eprintf "Error: %s\n" err;
      exit 1
  | Ok cmd -> dispatch cmd

let () = run Sys.argv
