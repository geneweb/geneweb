type command =
  | Dump of { path : string }
  | Dump_stats of { path : string }
  | Dump_person of { path : string; iper : int }
  | Dump_family of { path : string; ifam : int }
  | Dump_patches of { path : string }
  | Dump_notes_links of { path : string }
  | Dump_keys of { path : string; max : int option }
  | Dump_search_index of { path : string }

type cli_error =
  | Help
  | Missing_args
  | Missing_path
  | Unknown_cmd of string
  | Generic_error of string

let opt_int_arg argv idx default =
  if Array.length argv > idx then
    Option.value (int_of_string_opt argv.(idx)) ~default
  else default

let print_usage prog =
  Printf.eprintf
    "Usage: %s <command> [options]\n\n\
     Commands:\n\
    \  dump <path>               Dump complete database structures and indexes\n\
    \  dump_stats <path>         Dump database summary statistics\n\
    \  dump_person <path> [iper] Dump single person via random-access seek \
     (default iper=0)\n\
    \  dump_family <path> [ifam] Dump single family via random-access seek \
     (default ifam=0)\n\
    \  dump_patches <path>       Dump synchro and regular patch files\n\
    \  dump_notes_links <path>   Dump note links (NLDB)\n\
    \  dump_keys <path>          Dump person dot-keys for all named persons\n\
    \  dump_search_index <path>  Dump search index files\n"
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
      | "dump" -> Ok (Dump { path })
      | "dump_stats" -> Ok (Dump_stats { path })
      | "dump_person" ->
          let iper = opt_int_arg argv 3 0 in
          Ok (Dump_person { path; iper })
      | "dump_family" ->
          let ifam = opt_int_arg argv 3 0 in
          Ok (Dump_family { path; ifam })
      | "dump_patches" -> Ok (Dump_patches { path })
      | "dump_notes_links" -> Ok (Dump_notes_links { path })
      | "dump_keys" ->
          let max =
            if Array.length argv > 3 then int_of_string_opt argv.(3) else None
          in
          Ok (Dump_keys { path; max })
      | "dump_search_index" -> Ok (Dump_search_index { path })
      | other -> Error (Unknown_cmd other)

let dispatch = function
  | Dump { path } -> Gwdb_dump_lib.Base_dump.dump_all path
  | Dump_stats { path } -> Gwdb_dump_lib.Base_dump.dump_stats path
  | Dump_person { path; iper } -> (
      match Gwdb_dump_lib.Base_dump.dump_person path iper with
      | Ok () -> ()
      | Error err ->
          Printf.eprintf "Error: %s\n" err;
          exit 1)
  | Dump_family { path; ifam } -> (
      match Gwdb_dump_lib.Base_dump.dump_family path ifam with
      | Ok () -> ()
      | Error err ->
          Printf.eprintf "Error: %s\n" err;
          exit 1)
  | Dump_patches { path } -> Gwdb_dump_lib.Base_dump.dump_patches path
  | Dump_notes_links { path } -> Gwdb_dump_lib.Base_dump.dump_notes_links path
  | Dump_keys { path; max } -> Gwdb_dump_lib.Base_dump.dump_keys ?max path
  | Dump_search_index { path } -> Gwdb_dump_lib.Base_dump.dump_search_index path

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
