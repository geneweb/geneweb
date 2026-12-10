(* Round trip of a database through gwu and gwc, on a copy: checks that a
   second pass gives the same file and that no data is lost. *)

open Geneweb
module Dirs = Geneweb_dirs

(* The work directory holds:
   - original.gwb: the copy of the database;
   - export1.gw, rebuild1.gwb, export2.gw, rebuild2.gwb, export3.gw: the
     passes of gwu (with the options of -gwu) and gwc;
   - with -ref_gwu, reference.gw: the export of the original by gwu with the
     options of -ref_gwu, reference.gwb: the database rebuilt from it, and
     reference.ref.gw, rebuild2.ref.gw: the exports compared, with the same
     options;
   - <database>.ged: the GEDCOM exports compared;
   - <check>.lost, <check>.added, <check>.tolerated: the differences found;
   - a .log file for each run of gwu, gwc and gwb2ged.

   Checks: stability (the second and third exports are the same), gedcom (no
   line of the GEDCOM export of the reference database is lost) and, with
   -ref_gwu, reference: no line of its export with the options of -ref_gwu is
   lost.

   Differences tolerated by a check: the reports gwc adds to the notes of the
   database at each run ("== gwc, <date> ==", sections "=== ... ===" listing
   [[keys]], possibly as "* " items, blank lines), and those given with -x. *)
type tolerance = { check : string; re : Str.regexp }

let checks = [ "stability"; "gedcom"; "reference" ]

let gwc_report =
  Str.regexp "^[ \t]*\\(== gwc, .* ==\\|=== .* ===\\|\\(\\* \\)?\\[\\[.*\\)?$"

let default_tolerances =
  List.map (fun check -> { check; re = gwc_report }) checks

(* A file of tolerated differences: one per line, "<check> <regexp>", the check
   being stability, gedcom, reference or all; "#" starts a comment. *)
let read_tolerances file =
  In_channel.with_open_text file @@ fun ic ->
  let rec loop n acc =
    match In_channel.input_line ic with
    | None -> acc
    | Some l -> (
        let l = String.trim l in
        if l = "" || l.[0] = '#' then loop (n + 1) acc
        else
          match String.index_opt l ' ' with
          | None -> failwith (Printf.sprintf "%s, line %d: no regexp" file n)
          | Some i ->
              let check = String.sub l 0 i in
              let re =
                Str.regexp
                  (String.trim (String.sub l (i + 1) (String.length l - i - 1)))
              in
              if check = "all" then
                loop (n + 1)
                  (List.fold_left
                     (fun acc check -> { check; re } :: acc)
                     acc checks)
              else if List.mem check checks then
                loop (n + 1) ({ check; re } :: acc)
              else
                failwith
                  (Printf.sprintf "%s, line %d: unknown check %S" file n check))
  in
  loop 1 []

let tolerated tolerances check l =
  List.exists (fun t -> t.check = check && Str.string_match t.re l 0) tolerances

(* GEDCOM lines compared without their cross-references, which depend on the
   order of the persons, nor the header of the export. *)
let gedcom_xref = Str.regexp "@[^@]*@"
let gedcom_header = Str.regexp "^\\(1 DATE \\|2 TIME \\|1 FILE \\|2 DATA \\)"

let normalise_gedcom l =
  if Str.string_match gedcom_header l 0 then None
  else Some (Str.global_replace gedcom_xref "@@" l)

(* The executable [name] in [bin] if given; otherwise next to gwroundtrip (as
   in a distribution or the install directory), then in the PATH (as in a dune
   test, where each executable has its own build directory). *)
let find_exe bin name =
  let in_dir d =
    let f = Filename.concat d (if Sys.win32 then name ^ ".exe" else name) in
    if Sys.file_exists f then Some f else None
  in
  match bin with
  | Some d -> in_dir d
  | None ->
      let path =
        match Sys.getenv_opt "PATH" with
        | Some p -> String.split_on_char (if Sys.win32 then ';' else ':') p
        | None -> []
      in
      List.find_map in_dir (Filename.dirname Sys.executable_name :: path)

(* Waits for the process [pid] itself: My_unix.waitpid_noeintr waits for any
   child (pid -1), which Windows takes for the current process. *)
let rec wait pid =
  match Unix.waitpid [] pid with
  | _, status -> status
  | exception Unix.Unix_error (Unix.EINTR, _, _) -> wait pid

(* Runs [prog args], with an empty input and its output in [log]. *)
let run ~log prog args =
  let null =
    Unix.openfile (if Sys.win32 then "NUL" else "/dev/null") [ Unix.O_RDONLY ] 0
  in
  let fd = Unix.openfile log [ Unix.O_WRONLY; O_CREAT; O_TRUNC ] 0o644 in
  let pid =
    Fun.protect ~finally:(fun () ->
        Unix.close fd;
        Unix.close null)
    @@ fun () ->
    Unix.create_process prog (Array.of_list (prog :: args)) null fd fd
  in
  match wait pid with Unix.WEXITED 0 -> true | _ -> false

let relative root path =
  let n = String.length root + 1 in
  String.sub path n (String.length path - n)

let copy_dir src dst =
  Filesystem.create_dir ~parent:true dst;
  Filesystem.walk_folder ~recursive:true
    (fun entry n ->
      match entry with
      | Filesystem.Dir d ->
          Filesystem.create_dir (Filename.concat dst (relative src d));
          n
      | File f ->
          Filesystem.copy_file f (Filename.concat dst (relative src f));
          n + 1
      | Exn { exn; _ } -> raise exn)
    src 0

let remove_dir dir =
  let dirs =
    Filesystem.walk_folder ~recursive:true
      (fun entry dirs ->
        match entry with
        | Filesystem.Dir d -> d :: dirs
        | File f ->
            Sys.remove f;
            dirs
        | Exn _ -> dirs)
      dir []
  in
  (* the deepest directories were found last *)
  List.iter Sys.rmdir dirs;
  Sys.rmdir dir

let size_mb file = (Unix.stat file).Unix.st_size / (1024 * 1024)

let count_lines file =
  In_channel.with_open_bin file @@ fun ic ->
  let rec loop n =
    match In_channel.input_line ic with None -> n | Some _ -> loop (n + 1)
  in
  loop 0

type result = { lost : int; added : int; tolerated : int }

(* Compares the lines of [f1] and [f2] as multisets: the lines of [f1] missing
   from [f2] go to [<name>.lost], those of [f2] missing from [f1] to
   [<name>.added], the tolerated ones to [<name>.tolerated] ("-" or "+"). *)
let compare_files ~wd ~tolerances ~name ~normalise f1 f2 =
  let tmp_dir = Filename.concat wd "sort" in
  Filesystem.create_dir tmp_dir;
  let r1 = ExtSort.sorted ~tmp_dir ~progress:Console.progress ~normalise f1 in
  let r2 = ExtSort.sorted ~tmp_dir ~progress:Console.progress ~normalise f2 in
  let out ext = open_out_bin (Filename.concat wd (name ^ ext)) in
  let lost_oc = out ".lost" and added_oc = out ".added" in
  let tol_oc = out ".tolerated" in
  let lost = ref 0 and added = ref 0 and tol = ref 0 in
  let line oc count sign l =
    if tolerated tolerances name l then (
      incr tol;
      output_string tol_oc sign;
      output_string tol_oc l;
      output_char tol_oc '\n')
    else (
      incr count;
      output_string oc l;
      output_char oc '\n')
  in
  Fun.protect
    ~finally:(fun () ->
      close_out lost_oc;
      close_out added_oc;
      close_out tol_oc)
    (fun () ->
      ExtSort.compare r1 r2 ~lost:(line lost_oc lost "- ")
        ~added:(line added_oc added "+ "));
  { lost = !lost; added = !added; tolerated = !tol }

let report ~wd ~name ~fail r =
  let status = if fail r then Console.Error else Console.Ok in
  Console.finish ~status
    (Console.join
       [
         Console.plural r.lost "line lost" "lines lost";
         Console.plural r.added "line added" "lines added";
         (if r.tolerated = 0 then ""
          else Console.plural r.tolerated "tolerated" "tolerated");
       ]);
  if r.lost > 0 then
    Console.consequence "%s" (Filename.concat wd (name ^ ".lost"));
  if fail r && r.added > 0 then
    Console.consequence "%s" (Filename.concat wd (name ^ ".added"));
  not (fail r)

exception Tool_failed

type options = {
  bname : string;
  bin : string option;
  gwu_opts : string list;
  ref_gwu_opts : string list;
  gwc_opts : string list;
  tolerances : tolerance list;
  wd : string option;
  keep : bool;
  gedcom : bool;
}

let parse_cmd () =
  let bname = ref "" in
  let bases_dir = ref (Dirs.path Secure.default_bases_dir) in
  let bin = ref None in
  let gwu_opts = ref [] in
  let ref_gwu_opts = ref [] in
  let gwc_opts = ref [] in
  let add_opts r s =
    List.iter
      (fun o -> if o <> "" then r := o :: !r)
      (String.split_on_char ' ' s)
  in
  let tolerances = ref default_tolerances in
  let wd = ref None in
  let keep = ref false in
  let gedcom = ref true in
  let speclist =
    [
      ( "-bd",
        Arg.Set_string bases_dir,
        Printf.sprintf "<DIR> Directory of the databases (default %S)."
          (Dirs.name Secure.default_bases_dir) );
      ( "-bin",
        Arg.String (fun s -> bin := Some s),
        "<DIR> Directory of the gwc, gwu and gwb2ged to check (default: the \
         directory of gwroundtrip, then the PATH)." );
      ( "-gwu",
        Arg.String (add_opts gwu_opts),
        "<OPTIONS> Options added to gwu for the passes." );
      ( "-ref_gwu",
        Arg.String (add_opts ref_gwu_opts),
        "<OPTIONS> Options of gwu for a reference export (e.g. \
         \"-old_evt_dup\", the former form): the reference database is then \
         the database rebuilt by gwc from this export, so that the conversions \
         made by gwc itself are not taken for differences, and the databases \
         are also compared through this export." );
      ( "-gwc",
        Arg.String (add_opts gwc_opts),
        "<OPTIONS> Options added to gwc (e.g. \"-roglo_special\")." );
      ( "-x",
        Arg.String
          (fun f ->
            if not (Sys.file_exists f) then
              raise (Arg.Bad (Printf.sprintf "-x: no file %s" f));
            match read_tolerances f with
            | l -> tolerances := List.rev_append l !tolerances
            | exception Failure msg -> raise (Arg.Bad msg)),
        "<FILE> Tolerated differences: one per line, \"<check> <regexp>\", the \
         check being stability, gedcom, reference or all." );
      ( "-wd",
        Arg.String (fun s -> wd := Some s),
        "<DIR> Work directory (default: a new directory in the temporary \
         directory)." );
      ("-keep", Arg.Set keep, " Keep the work directory when the checks pass.");
      ("-noged", Arg.Clear gedcom, " No comparison of the GEDCOM exports.");
      ("-prog", Arg.Set Console.progress_bars, " Show progress bars.");
      ( "-q",
        Arg.Unit (fun () -> Console.verbosity := 0),
        " Quiet: only the errors and the warnings." );
      ("-v", Arg.Unit (fun () -> Console.verbosity := 2), " Verbose.");
    ]
    |> Arg.align
  in
  let anonfun s =
    if !bname = "" then bname := GWPARAM.bname_of_arg ~prog:"gwroundtrip" s
    else raise (Arg.Bad "Cannot treat several databases")
  in
  Arg.parse speclist anonfun
    (Printf.sprintf "usage: %s [options] <database>" Sys.argv.(0));
  Secure.set_bases_dir !bases_dir;
  {
    bname = !bname;
    bin = !bin;
    gwu_opts = List.rev !gwu_opts;
    ref_gwu_opts = List.rev !ref_gwu_opts;
    gwc_opts = List.rev !gwc_opts;
    tolerances = !tolerances;
    wd = !wd;
    keep = !keep;
    gedcom = !gedcom;
  }

let main () =
  let o = parse_cmd () in
  if o.bname = "" then (
    prerr_endline "Missing database name\nUse option -help for usage";
    exit 2);
  let src = Layout.bpath o.bname in
  Console.title "gwroundtrip" o.bname src;
  if not (Sys.file_exists src) then (
    Console.error "No database %s" src;
    exit 2);
  let find name =
    match find_exe o.bin name with
    | Some f -> f
    | None ->
        Console.error "No %s %s" name
          (match o.bin with
          | Some d -> "in " ^ d
          | None -> "next to gwroundtrip nor in the PATH");
        exit 2
  in
  let gwc = find "gwc" and gwu = find "gwu" in
  let gwb2ged = find "gwb2ged" in
  let wd =
    match o.wd with
    | Some d -> d
    | None ->
        Filename.concat
          (Filename.get_temp_dir_name ())
          (Printf.sprintf "gwroundtrip.%s.%d" o.bname (Unix.getpid ()))
  in
  if Sys.file_exists wd && Sys.readdir wd <> [||] then (
    Console.error "Work directory %s is not empty" wd;
    exit 2);
  Filesystem.create_dir ~parent:true wd;
  let path f = Filename.concat wd f in
  let step label f =
    Console.step label;
    if not (f ()) then (
      Console.finish ~status:Console.Error "failed";
      raise Tool_failed)
  in
  (* [as_ref]: with the options of the reference export *)
  let export ?(as_ref = false) b gw =
    let opts = if as_ref then o.ref_gwu_opts else o.gwu_opts in
    step
      (Printf.sprintf "Export %s → %s%s" b gw
         (if as_ref then " (" ^ String.concat " " opts ^ ")" else ""))
      (fun () ->
        run
          ~log:(path (gw ^ ".log"))
          gwu
          (List.rev_append (List.rev opts) [ "-bd"; wd; b; "-o"; path gw ])
        &&
        (Console.finish (Printf.sprintf "%d MB" (size_mb (path gw)));
         true)
        ||
        (Console.error "see %s" (path (gw ^ ".log"));
         false))
  in
  let rebuild gw b =
    step (Printf.sprintf "Rebuild %s → %s" gw b) (fun () ->
        run
          ~log:(path (b ^ ".log"))
          gwc
          ("-bd" :: wd :: "-f"
          :: List.rev_append (List.rev o.gwc_opts) [ "-o"; b; path gw ])
        &&
        (Console.finish "ok";
         true)
        ||
        (Console.error "see %s" (path (b ^ ".log"));
         false))
  in
  let passed, tool_failed =
    try
      Console.step "Copy";
      let n = copy_dir src (path "original.gwb") in
      let layout = Layout.of_bname ~mode:Layout.Detect o.bname in
      if (not (Layout.is_reorg layout)) && Sys.file_exists (Layout.gwf layout)
      then Filesystem.copy_file (Layout.gwf layout) (path "original.gwf");
      Console.finish (Console.plural n "file" "files");
      export "original" "export1.gw";
      rebuild "export1.gw" "rebuild1";
      export "rebuild1" "export2.gw";
      rebuild "export2.gw" "rebuild2";
      export "rebuild2" "export3.gw";
      let reference =
        if o.ref_gwu_opts = [] then "original"
        else (
          export ~as_ref:true "original" "reference.gw";
          rebuild "reference.gw" "reference";
          "reference")
      in
      Console.step "Stability (export2.gw = export3.gw)";
      let stable =
        report ~wd ~name:"stability"
          ~fail:(fun r -> r.lost > 0 || r.added > 0)
          (compare_files ~wd ~tolerances:o.tolerances ~name:"stability"
             ~normalise:Option.some (path "export2.gw") (path "export3.gw"))
      in
      let ged_ok =
        (not o.gedcom)
        ||
        let ged b =
          step ("GEDCOM " ^ b) (fun () ->
              run
                ~log:(path (b ^ ".ged.log"))
                gwb2ged
                [ "-bd"; wd; b; "-o"; path (b ^ ".ged") ]
              &&
              (Console.finish
                 (Printf.sprintf "%d MB" (size_mb (path (b ^ ".ged"))));
               true)
              ||
              (Console.error "see %s" (path (b ^ ".ged.log"));
               false))
        in
        ged reference;
        ged "rebuild2";
        Console.step (Printf.sprintf "GEDCOM %s → rebuild2" reference);
        report ~wd ~name:"gedcom"
          ~fail:(fun r -> r.lost > 0)
          (compare_files ~wd ~tolerances:o.tolerances ~name:"gedcom"
             ~normalise:normalise_gedcom
             (path (reference ^ ".ged"))
             (path "rebuild2.ged"))
      in
      let ref_ok =
        o.ref_gwu_opts = []
        ||
        (export ~as_ref:true "reference" "reference.ref.gw";
         export ~as_ref:true "rebuild2" "rebuild2.ref.gw";
         Console.step "Reference export reference → rebuild2";
         let ok =
           report ~wd ~name:"reference"
             ~fail:(fun r -> r.lost > 0)
             (compare_files ~wd ~tolerances:o.tolerances ~name:"reference"
                ~normalise:Option.some (path "reference.ref.gw")
                (path "rebuild2.ref.gw"))
         in
         if !Console.verbosity > 0 then
           Console.consequence "%s lines with gwu %s, %s with gwu%s"
             (Console.count (count_lines (path "reference.gw")))
             (String.concat " " o.ref_gwu_opts)
             (Console.count (count_lines (path "export1.gw")))
             (String.concat "" (List.map (fun o -> " " ^ o) o.gwu_opts));
         ok)
      in
      (stable && ged_ok && ref_ok, false)
    with Tool_failed -> (false, true)
  in
  if passed && not o.keep then remove_dir wd
  else Console.consequence "work directory: %s" wd;
  if passed then Console.summary Console.Ok "All checks passed" o.bname
  else (
    Console.summary Console.Error "Some checks failed" o.bname;
    exit (if tool_failed then 2 else 1))

let _ = Printexc.print main ()
