type command =
  | Diff of { path1 : string; path2 : string; ignore_origin_file : bool }
  | Nldb_diff of { path1 : string; path2 : string }
  | Verify_access_diff of { path_gnt : string; path_new : string }
  | Search_diff of { path1 : string; path2 : string }

type cli_error =
  | Help
  | Missing_args
  | Missing_path
  | Missing_second_path of { cmd : string }
  | Unknown_cmd of string

let print_usage prog =
  Printf.eprintf
    "Usage: %s <command> [options]\n\n\
     Commands:\n\
    \  diff [--ignore-origin-file] <path1> <path2> Structurally compare two \
     databases\n\
    \  nldb_diff <path1> <path2>                Logically compare note links \
     in NLDB\n\
    \  search_diff <path1> <path2>              Logically compare search \
     indexes (snames, fnames, marital)\n\
    \  verify_access_diff <path_gnt> <path_new> Verify access rights differences\n"
    prog

let parse argv =
  if Array.length argv < 2 then Error Missing_args
  else
    let cmd = argv.(1) in
    if cmd = "--help" || cmd = "-h" || cmd = "help" then Error Help
    else
      match cmd with
      | "diff" -> (
          let rec loop ignore_origin_file paths = function
            | [] -> (ignore_origin_file, List.rev paths)
            | "--ignore-origin-file" :: rest -> loop true paths rest
            | p :: rest -> loop ignore_origin_file (p :: paths) rest
          in
          let args = Array.to_list (Array.sub argv 2 (Array.length argv - 2)) in
          let ignore_origin_file, paths = loop false [] args in
          match paths with
          | [] -> Error Missing_path
          | [ _ ] -> Error (Missing_second_path { cmd })
          | [ path1; path2 ] -> Ok (Diff { path1; path2; ignore_origin_file })
          | _ -> Error (Unknown_cmd "Too many arguments for diff"))
      | "nldb_diff" ->
          if Array.length argv < 3 then Error Missing_path
          else if Array.length argv < 4 then Error (Missing_second_path { cmd })
          else Ok (Nldb_diff { path1 = argv.(2); path2 = argv.(3) })
      | "search_diff" ->
          if Array.length argv < 3 then Error Missing_path
          else if Array.length argv < 4 then Error (Missing_second_path { cmd })
          else Ok (Search_diff { path1 = argv.(2); path2 = argv.(3) })
      | "verify_access_diff" ->
          if Array.length argv < 3 then Error Missing_path
          else if Array.length argv < 4 then Error (Missing_second_path { cmd })
          else
            Ok (Verify_access_diff { path_gnt = argv.(2); path_new = argv.(3) })
      | other -> Error (Unknown_cmd other)

let dispatch = function
  | Diff { path1; path2; ignore_origin_file } ->
      let res =
        Gwdb_check_lib.Diff.compare_bases ~ignore_origin_file path1 path2
      in
      if not (Gwdb_check_lib.Diff.is_equivalent res) then exit 1
  | Nldb_diff { path1; path2 } -> (
      match Gwdb_check_lib.Diff.compare_nldb path1 path2 with
      | Ok () ->
          Printf.printf "NLDB diff: note links are logically identical.\n"
      | Error err ->
          Printf.eprintf "NLDB diff failed: %s\n" err;
          exit 1)
  | Verify_access_diff { path_gnt; path_new } -> (
      match Gwdb_check_lib.Diff.verify_access_diff path_gnt path_new with
      | Ok () -> ()
      | Error err ->
          Printf.eprintf "Verification failed: %s\n" err;
          exit 1)
  | Search_diff { path1; path2 } -> (
      match Gwdb_check_lib.Diff.compare_search_indexes path1 path2 with
      | Ok () ->
          Printf.printf
            "Search diff: search indexes and lookups are logically identical.\n"
      | Error err ->
          Printf.eprintf "Search diff failed: %s\n" err;
          exit 1)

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
  | Error (Missing_second_path { cmd }) ->
      Printf.eprintf
        "Error: Missing second database path for diff/verification.\n\
         Usage: %s %s <path1> <path2>\n"
        argv.(0) cmd;
      exit 1
  | Error (Unknown_cmd cmd) ->
      Printf.eprintf "Unknown command: %s\n\n" cmd;
      print_usage argv.(0);
      exit 1
  | Ok cmd -> dispatch cmd

let () = run Sys.argv
