open Geneweb
module Driver = Geneweb_db.Driver
module Dirs = Geneweb_dirs

let parse_cmd () =
  let bname = ref "" in
  let bases_dir = ref (Dirs.path Secure.default_bases_dir) in
  let errmsg = Format.sprintf "usage: %s [options] <file_name>" Sys.argv.(0) in
  let speclist =
    [
      ( "-bd",
        Arg.Set_string bases_dir,
        Fmt.str
          "<DIR> Specify where the bases directory with databases is installed \
           (default if empty is %S)."
          (Dirs.name Secure.default_bases_dir) );
      ("-nolock", Arg.Set Lock.no_lock_flag, " Do not lock database");
      ("-prog", Arg.Set Console.progress_bars, " Show progress bars");
      ( "-q",
        Arg.Unit (fun () -> Console.verbosity := 0),
        " Quiet: only the errors and the warnings" );
      ( "-v",
        Arg.Unit (fun () -> Console.verbosity := 2),
        " Verbose: the pages scanned and linked" );
    ]
    |> Arg.align
  in
  let anonfun s =
    if !bname = "" then bname := GWPARAM.bname_of_arg ~prog:"update_nldb" s
    else raise (Arg.Bad "Cannot treat several databases")
  in
  Arg.parse speclist anonfun errmsg;
  (!bname, !bases_dir)

let main () =
  let bname, bases_dir = parse_cmd () in
  Secure.set_bases_dir bases_dir;
  if bname = "" then (
    Printf.eprintf "Missing database name\n";
    Printf.eprintf "Use option -help for usage\n";
    flush stderr;
    exit 2);
  let bpath = GWPARAM.bpath bname in
  Console.title "update_nldb" bname bpath;
  let on_exn exn bt =
    Console.error "%a\n" Lock.pp_exception (exn, bt);
    exit 2
  in
  (* gwd updates notes_links and cache_linked_pages under the lock of the
     base: without it, a note saved meanwhile would be lost *)
  Lock.control ~on_exn ~wait:true ~lock_file:(Mutil.lock_file bpath)
  @@ fun () ->
  Driver.with_database bpath @@ fun base ->
  Sys.catch_break true;
  Console.step "Notes";
  match Notes.rebuild_links_db ~progress:Console.progress base bpath with
  | () ->
      Console.finish "links";
      Console.summary Console.Ok "Done" bname
  | exception Sys.Break ->
      Console.finish ~status:Console.Error "interrupted";
      Console.summary Console.Error "Stopped" (bname ^ " unchanged");
      exit 2

let _ = Printexc.print main ()
