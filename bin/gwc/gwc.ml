(* Copyright (c) 1998-2007 INRIA *)
module GWPARAM = Geneweb.GWPARAM
module Config = Geneweb.Config
module Fixbase = Geneweb.Fixbase
module Driver = Geneweb_db.Driver
module Dirs = Geneweb_dirs

let ( // ) = Filename.concat

type kind = Gw | Gwo

type input = {
  fname : string;
  kind : kind;
  separate : bool;
  bnotes : Db1link.bnotes;
  shift : int;
}

let failwith fmt = Format.ksprintf failwith fmt

(* Checks a .gwo header and prints fails if header is absent or not
   compatible. *)
let check_magic ~fname ic =
  let len = String.length Gwcomp.magic_gwo in
  let magic = really_input_string ic len in
  if String.compare magic Gwcomp.magic_gwo <> 0 then
    if String.sub Gwcomp.magic_gwo 0 4 = String.sub magic 0 4 then
      failwith
        "%S is a GeneWeb object file but not compatible with the current \
         GeneWeb version."
        fname
    else
      failwith "%S is not a GeneWeb object file or it is a very old version."
        fname

let open_gwo_file file_info (fname, separate, bnotes, shift, _was_gw) =
  let ic = open_in_bin fname in
  check_magic ~fname ic;
  file_info.Db1link.f_curr_src_file <- input_value ic;
  file_info.Db1link.f_curr_gwo_file <- fname;
  file_info.Db1link.f_separate <- separate;
  file_info.Db1link.f_bnotes <- bnotes;
  file_info.Db1link.f_shift <- shift;
  Hashtbl.clear file_info.Db1link.f_local_names;
  ic

let iterator_gwo_file file_info input =
  let ic = open_gwo_file file_info input in
  let next () =
    match (input_value ic : Gwcomp.gw_syntax) with
    | exception End_of_file -> None
    | v -> Some v
  in
  (ic, next)

let iterator_gwo_files opened inputs file_info =
  let queue = Queue.of_seq @@ List.to_seq inputs in
  if Queue.is_empty queue then fun _ -> None
  else
    let curr = ref (iterator_gwo_file file_info @@ Queue.pop queue) in
    opened := Some (fst !curr);
    let len = Queue.length queue in
    let cnt = ref 0 in
    let rec next () =
      let ic, it = !curr in
      match it () with
      | exception exn ->
          let bt = Printexc.get_raw_backtrace () in
          close_in_noerr ic;
          Printexc.raise_with_backtrace exn bt
      | Some _ as v -> v
      | None -> (
          close_in ic;
          match Queue.pop queue with
          | exception Queue.Empty -> None
          | gwo ->
              incr cnt;
              Console.progress !cnt len;
              curr := iterator_gwo_file file_info gwo;
              opened := Some (fst !curr);
              next ())
    in
    next

let generate_database ~no_warn ~bpath gwo_files =
  let link () =
    let opened = ref None in
    Fun.protect ~finally:(fun () -> Option.iter close_in_noerr !opened)
    @@ fun () ->
    try Db1link.link ~no_warn (iterator_gwo_files opened gwo_files) bpath
    with Db1link.Critical_import_error _ -> false
  in
  match link () with
  | false when !Db1link.folding_collision ->
      Console.consequence
        "keys equal only with the current folding of the names (as WEIẞ and \
         WEISS):\n\
         linking again with the former folding";
      Unidecode.former := true;
      link ()
  | linked -> linked

let compile_gw_files inputs =
  let len = List.length inputs in
  List.mapi
    (fun i { fname; kind; separate; bnotes; shift } ->
      let fname, was_gw =
        match kind with
        | Gw ->
            let output = Format.sprintf "%so" (Filename.basename fname) in
            let () =
              try Gwcomp.compile ~output fname
              with e ->
                let bt = Printexc.get_raw_backtrace () in
                Console.diag "File %S, line %d:\n" fname !Gwcomp.line_cnt;
                Printexc.raise_with_backtrace e bt
            in
            (output, true)
        | Gwo -> (fname, false)
      in
      Console.progress (i + 1) len;
      (fname, separate, bnotes, shift, was_gw))
    inputs

let bases_dir = ref None
let set_bases_dir s = bases_dir := Some s
let just_comp = ref false
let kill_gwo = ref false
let no_warn = ref false
let reindex = ref false
let default_separate = false
let separate = ref default_separate
let default_bnotes = Db1link.Merge
let bnotes = ref default_bnotes
let gw_prefix = ref None
let set_gw_prefix s = gw_prefix := Some s

(* FIXME: duplication of the code of bin/gwd/cmd.ml. *)
let default_gw_prefix =
  match Sites.Sites.hd with
  | s :: _ -> s
  | _ ->
      (* This case occurs if gwd hasn't been installed with dune. *)
      Filename.current_dir_name // "gw"

let raise_bad fmt = Format.ksprintf (fun s -> raise (Arg.Bad s)) fmt

let bnotes_to_string b =
  match b with
  | Db1link.Merge -> "merge"
  | Erase -> "erase"
  | First -> "first"
  | Drop -> "drop"

let parse_bnotes s =
  match s with
  | "merge" -> Db1link.Merge
  | "erase" -> Erase
  | "first" -> First
  | "drop" -> Drop
  | _ -> raise_bad "Unexpected bnote value %S" s

let set_bnotes s = bnotes := parse_bnotes s
let shift = ref 0
let rev_inputs : input list ref = ref []
let add_input i = rev_inputs := i :: !rev_inputs
let output : string option ref = ref None
let set_output s = output := Some s

let set_reindex s =
  reindex := true;
  set_output s

let set_rgpd_dir s =
  Gwcomp.rgpd := true;
  Gwcomp.rgpd_dir := s

let speclist =
  [
    ( "-bd",
      Arg.String set_bases_dir,
      Fmt.str
        "<DIR> Specify where the 'bases' directory is installed (default: the \
         directory of the first input file if its path is absolute, else %S)"
        (Dirs.name Secure.default_bases_dir) );
    ( "-bnotes",
      Arg.String set_bnotes,
      " [drop|erase|first|merge] Behavior for base notes of the next file. \
       [drop]: dropped. [erase]: erase the current content. [first]: dropped \
       if current content is not empty. [merge]: concatenated to the current \
       content. Default: "
      ^ bnotes_to_string default_bnotes );
    ("-c", Arg.Set just_comp, " Only compiling");
    ("-cg", Arg.Set Db1link.do_consang, " Compute consanguinity");
    ( "-ds",
      Arg.Set_string Db1link.default_source,
      "<str> Set the source field for persons and families without source data"
    );
    ( "-f",
      Arg.Set GWPARAM.force,
      " Replace the database if already existing, notes included" );
    ("-gwo", Arg.Set kill_gwo, " Suppress .gwo files after base creation");
    ( "-index-budget",
      Arg.Int (fun n -> Geneweb_db.Outbase.set_index_budget (1024 * max 1 n)),
      "<KiB> Size of the landmarks of each dictionary of the index (default \
       1024)" );
    ("-mem", Arg.Set Geneweb_db.Outbase.save_mem, " Save memory, but slower");
    ("-nc", Arg.Clear Db1link.do_check, " No consistency check");
    ("-nofail", Arg.Set Gwcomp.no_fail, " No failure in case of error");
    ("-nolock", Arg.Set Lock.no_lock_flag, " Do not lock database");
    ( "-nopicture",
      Arg.Set Gwcomp.no_picture,
      " Do not create associative pictures" );
    ("-nowarn", Arg.Set no_warn, " Do not show warnings during import");
    ( "-o",
      Arg.String set_output,
      "<file> Output database (default: <input file name>.gwb, a.gwb if not \
       available). Alphanumerics and -" );
    ( "-particles",
      Arg.Set_string Db1link.particules_file,
      "<file> Particles file (default = predefined particles)" );
    ( "-q",
      Arg.Unit
        (fun () ->
          Gwcomp.verbose := false;
          Console.verbosity := 0),
      " Quiet: only the errors and the warnings" );
    ( "-reindex",
      Arg.String set_reindex,
      "<base> Only rebuild the index of the dictionaries of an existing base" );
    ("-reorg", Arg.Set GWPARAM.reorg, " Mode reorg");
    ("-rgpd", Arg.String set_rgpd_dir, "<dir> Rgpd directory");
    ("-sep", Arg.Set separate, " Separate all persons in next file");
    ("-sh", Arg.Set_int shift, "<int> Shift all persons numbers in next files");
    ("-stats", Arg.Set Db1link.pr_stats, " Print statistics");
    ("-prog", Arg.Set Console.progress_bars, " Show progress bars");
    ( "-v",
      Arg.Unit
        (fun () ->
          Gwcomp.verbose := true;
          Console.verbosity := 2),
      " Verbose" );
    ( "-hd",
      Arg.String set_gw_prefix,
      "<DIR> Specify where \"etc\", \"images\" and \"lang\" directories are \
       installed." );
  ]
  |> List.sort compare |> Arg.align

let errmsg =
  "Usage: gwc [options] [files]\n\
   where [files] are a list of files:\n\
  \  source files end with .gw\n\
  \  object files end with .gwo\n\
   and [options] are:"

let anonfun fname =
  let bn = !bnotes in
  let sep = !separate in
  let kind =
    if Filename.check_suffix fname ".gw" then Gw
    else if Filename.check_suffix fname ".gwo" then Gwo
    else (
      Fmt.epr "gwc: Don’t know what to do with %S.@." fname;
      Fmt.epr "%s" (Arg.usage_string speclist errmsg);
      exit 2)
  in
  separate := default_separate;
  bnotes := default_bnotes;
  add_input { fname; kind; separate = sep; bnotes = bn; shift = !shift }

let parse_output inputs output =
  match (inputs, output) with
  | [], None ->
      raise_bad
        "You must specify at least one input file or a base name for a fresh \
         database."
  | _ :: _ :: _, None ->
      raise_bad
        "In presence of several input files, we cannot infer the output \
         database name. Please specify it with -o option."
  | [ { fname; _ } ], None ->
      (* We infer the name of the database in this case. *)
      Filename.(basename (remove_extension fname))
  | _, Some bname -> bname

let parse_cmd () =
  Arg.parse speclist anonfun errmsg;
  let inputs = List.rev !rev_inputs in
  if !reindex && inputs <> [] then
    raise_bad "-reindex rebuilds an existing base and takes no input file.";
  let bname = GWPARAM.bname_of_arg ~prog:"gwc" (parse_output inputs !output) in
  (* derive only now, once all options (incl. -bd) are known *)
  (if !bases_dir = None then
     match inputs with
     | { fname; _ } :: _ when not (Filename.is_relative fname) ->
         set_bases_dir (Filename.dirname fname)
     | _ -> ());
  let bases_dir =
    Option.value ~default:(Dirs.path Secure.default_bases_dir) !bases_dir
  in
  let gw_prefix = Option.value ~default:default_gw_prefix !gw_prefix in
  (inputs, bname, bases_dir, gw_prefix)

let check_database_exists bases_dir bname =
  let path = bases_dir // Fmt.str "%s.gwb" bname in
  Sys.file_exists path

let cleanup gwo_files =
  List.iter
    (fun (fname, _, _, _, was_gw) -> if was_gw then Mutil.rm fname)
    gwo_files

let finish_base bname bpath =
  Console.step "Keys";
  Driver.with_database bpath @@ fun base ->
  let layout = Layout.of_bname ~mode:Layout.Detect bname in
  let conf =
    {
      Config.empty with
      Config.bname;
      layout;
      base_env = Geneweb.Util.read_base_env layout "" false;
    }
  in
  let entries = ref [] in
  let note patch = entries := patch :: !entries in
  let renumbered = Hashtbl.create 8 in
  List.iter
    (fun (fn, sn, o, n) -> Hashtbl.replace renumbered (fn, sn, n) o)
    !Db1link.duplicates;
  if Hashtbl.length renumbered > 0 then
    Geneweb_db.Collection.iter
      (fun p ->
        let occ = Driver.get_occ p in
        match
          Hashtbl.find_opt renumbered
            (Driver.p_first_name base p, Driver.p_surname base p, occ)
        with
        | Some o -> note (Fixbase.Fix_UpdatedOcc (Driver.get_iper p, o, occ))
        | None -> ())
      (Driver.persons base);
  let former = !Unidecode.former in
  Unidecode.former := false;
  let keys = ref 0 in
  let moved = ref 0 in
  let files = ref 0 in
  let rewritten = ref 0 in
  let report patch =
    (match patch with
    | Fixbase.Fix_UnidecodeKey (_, _, _, kip) ->
        incr keys;
        if Option.is_some kip then incr moved
    | Fix_RenamedFile _ -> incr files
    | Fix_NotesLinks _ -> incr rewritten
    | _ -> ());
    note patch
  in
  let skipped = (not former) && Fixbase.unidecode_migrated conf in
  Fixbase.fix_unidecode_keys ~apply:true ~force:former conf ~report
    (fun _ _ -> ())
    base;
  Console.finish
    (match
       Console.join
         [
           (if !keys > 0 then Console.count !keys ^ " changed" else "");
           (if !moved > 0 then Console.count !moved ^ " renumbered" else "");
           (if !files > 0 then
              Console.plural !files "file renamed" "files renamed"
            else "");
         ]
     with
    | "" -> if skipped then "unchanged (skipped)" else "unchanged"
    | s -> s);
  let half_unknown =
    let n d = List.length (Driver.half_unknown base d) in
    n Geneweb_db.Dict.First_name + n Geneweb_db.Dict.Surname
  in
  if half_unknown > 0 then
    Console.line Console.Warn "Names"
      (Console.plural half_unknown "person" "persons"
      ^ " with one name \"?\", listed in m=UNKNOWN");
  List.iter
    (fun (i, r, r') ->
      let ifam = Driver.Ifam.of_string (string_of_int i) in
      note (Fixbase.Fix_MarriageDivorce (ifam, r, r', [])))
    (List.rev !Db1link.relations);
  if !Db1link.relations <> [] then
    Console.line Console.Warn "Relations"
      (Console.plural
         (List.length !Db1link.relations)
         "couple set to the relation of its events"
         "couples set to the relation of their events");
  Console.step "Godparents";
  let godparents = ref 0 in
  (if !Db1link.godparents then
     let report patch =
       (match patch with
       | Fixbase.Fix_Godparents _ -> incr godparents
       | Unfixed_Godparents (ip, _, why) ->
           Console.warning "godparents of %s not moved to the baptism, %s\n"
             (Geneweb_db.Gutil.designation base (Driver.poi base ip))
             why
       | _ -> ());
       note patch
     in
     Fixbase.fix_godparents ~report Console.progress base);
  let changed = !moved > 0 || !godparents > 0 in
  if changed then Driver.commit_patches base;
  let n = Fixbase.write_note conf base "gwc" (List.rev !entries) in
  (* no index holds the occurrence numbers, but the notes and sources whose
     links were rewritten are new strings, and the godparents moved change
     the events *)
  if changed then Driver.sync ~indexes:(!rewritten > 0 || !godparents > 0) base;
  Console.finish
    (if not !Db1link.godparents then "skipped"
     else if !godparents > 0 then
       Console.plural !godparents "relation moved" "relations moved"
     else "unchanged");
  n

let on_exn exn bt =
  Console.error "%a\n" Lock.pp_exception (exn, bt);
  exit 2

let reindex_database bname =
  let bpath = GWPARAM.bpath bname in
  if not (Sys.file_exists bpath) then (
    Console.error "Database %S not found.\n" bname;
    exit 2);
  Lock.control ~on_exn ~wait:false ~lock_file:(Mutil.lock_file bpath)
  @@ fun () ->
  Console.step "Index";
  if not (Geneweb_db.Driver.reindex bpath) then (
    Console.error
      "Database %S is in an earlier format: rebuild it with gwu then gwc.\n"
      bname;
    exit 2);
  Console.finish "names and strings"

let () =
  let inputs, bname, bases_dir, gw_prefix = parse_cmd () in
  Secure.set_bases_dir bases_dir;
  GWPARAM.init ();
  Console.title "gwc" bname (GWPARAM.bpath bname);
  if !reindex then (
    reindex_database bname;
    Console.summary Console.Ok "Done" bname;
    exit 0);
  let dist_etc_d = gw_prefix // "etc" in
  if !Db1link.particules_file = "" then
    Db1link.particules_file := dist_etc_d // "particles.txt";
  if !Gwcomp.rgpd then (
    match Gwcomp.load_rgpd_consents () with
    | 0 ->
        Console.warning "No consent file in the rgpd directory %s\n"
          !Gwcomp.rgpd_dir
    | n ->
        if !Gwcomp.verbose then
          Format.eprintf "Rgpd status: True, %d consents in: %s@." n
            !Gwcomp.rgpd_dir
    | exception Sys_error msg ->
        (* going on would drop the SemiPublic access of every person *)
        Console.error "Cannot read the rgpd directory: %s\n" msg;
        exit 2)
  else if !Gwcomp.verbose then Format.eprintf "Rgpd status: False@.";
  Console.step "Compile";
  let missing =
    List.filter (fun { fname; _ } -> not (Sys.file_exists fname)) inputs
  in
  if missing <> [] then (
    List.iter
      (fun { fname; _ } ->
        Console.error "File %S not found (current directory: %s).\n" fname
          (Sys.getcwd ()))
      missing;
    exit 2);
  let gwo_files = compile_gw_files inputs in
  Console.finish (Console.plural (List.length inputs) "file" "files");
  if !just_comp then Console.summary Console.Ok "Done" bname
  else (
    if (not !GWPARAM.force) && check_database_exists bases_dir bname then (
      if !kill_gwo then cleanup gwo_files;
      Console.error "Database %S already exists. Use -f to overwrite.\n" bname;
      exit 2);
    let bpath = GWPARAM.create_base_and_config bname in
    let lock_file = Mutil.lock_file bpath in
    Lock.control ~on_exn ~wait:false ~lock_file @@ fun () ->
    if not (generate_database ~no_warn:!no_warn ~bpath gwo_files) then (
      Console.summary Console.Error "Failed" (bname ^ " has errors");
      exit 2);
    let entries = finish_base bname bpath in
    if !kill_gwo then cleanup gwo_files;
    Geneweb.NotesCorpus.warn_rebuild bname;
    Console.summary Console.Ok "Done"
      (Console.join
         [
           bname;
           (if entries > 0 then
              Console.plural entries "entry" "entries"
              ^ " in m=NOTES&f=gwfixbase"
            else "");
         ]))
