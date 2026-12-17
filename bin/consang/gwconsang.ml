(* Copyright (c) 1998-2007 INRIA *)

module Driver = Geneweb_db.Driver
module Dirs = Geneweb_dirs
module Gutil = Geneweb_db.Gutil

let bname = ref None
let scratch = ref false
let fast = ref false
let changed = ref 0
let counts = ref false
let errmsg = "usage: " ^ Sys.argv.(0) ^ " [options] <base>"
let bases_dir = ref (Dirs.path Secure.default_bases_dir)

let speclist =
  [
    ( "-bd",
      Arg.String (fun s -> bases_dir := s),
      Printf.sprintf "<DIR> Bases folder (default %S)"
        (Dirs.name Secure.default_bases_dir) );
    ( "-q",
      Arg.Unit (fun () -> Console.progress_bars := false),
      " quiet mode: no progress bar" );
    ( "-qq",
      Arg.Unit (fun () -> Console.verbosity := 0),
      " very quiet mode: only the errors" );
    ("-fast", Arg.Set fast, " faster, but use more memory");
    ( "-counts",
      Arg.Set counts,
      " count also the distinct ancestors and descendants of every person" );
    ( "-changed",
      Arg.Set_int changed,
      "<N> compute only when the ancestry of N persons at least changed since \
       the last run" );
    ("-scratch", Arg.Set scratch, " from scratch");
    ( "-mem",
      Arg.Set Geneweb_db.Outbase.save_mem,
      " Save memory, but slower when rewritting database" );
    ("-nolock", Arg.Set Lock.no_lock_flag, " do not lock database.");
  ]
  |> List.sort (fun (a, _, _) (b, _, _) -> String.compare a b)
  |> Arg.align

let anonfun s =
  match !bname with
  | None -> bname := Some (Geneweb.GWPARAM.bname_of_arg ~prog:"consang" s)
  | _ -> raise (Arg.Bad "Cannot treat several databases")

let () =
  Logs.set_reporter (Logs_fmt.reporter ());
  Console.progress_bars := true;
  Arg.parse speclist anonfun errmsg;
  match !bname with
  | None ->
      Printf.eprintf "Missing file name\n";
      Printf.eprintf "Use option -help for usage\n";
      exit 2
  | Some bname ->
      if !Console.verbosity = 0 then Mutil.verbose := false;
      Secure.set_bases_dir !bases_dir;
      let bpath = Geneweb.GWPARAM.bpath bname in
      Console.title "consang" bname bpath;
      let lock_file = Mutil.lock_file bpath in
      let on_exn exn bt =
        Console.error "%a\n" Lock.pp_exception (exn, bt);
        exit 2
      in
      Lock.control ~on_exn ~wait:true ~lock_file @@ fun () ->
      Driver.with_database bpath (fun base ->
          let pending = Driver.consang_pending base in
          if (not !scratch) && pending < !changed then
            Console.summary Console.Ok "Unchanged"
              (Printf.sprintf "%s: %d changes, fewer than %d" bname pending
                 !changed)
          else (
            if !fast then (
              Driver.load_persons_array base;
              Driver.load_families_array base;
              Driver.load_ascends_array base;
              Driver.load_unions_array base;
              Driver.load_couples_array base;
              Driver.load_descends_array base;
              Driver.load_strings_array base);
            Sys.catch_break true;
            Console.step "Consanguinity";
            match
              ConsangAll.compute ~verbosity:0 ~progress:Console.progress base
                !scratch
            with
            | most ->
                Console.finish
                  (match most with
                  | Some (c, ip) ->
                      Printf.sprintf "max %g (%s)" c
                        (Gutil.designation base (Driver.poi base ip))
                  | None -> "none");
                if !counts then (
                  Console.step "Counts";
                  let r = Lineage.compute ~progress:Console.progress base in
                  let name ip = Gutil.designation base (Driver.poi base ip) in
                  let show kind (ip, n, g) =
                    Console.diag "%s %s over %s: %s\n" (Console.count n) kind
                      (Console.plural g "generation" "generations")
                      (name ip)
                  in
                  List.iter (show "ancestors") r.Lineage.ancestors;
                  List.iter (show "descendants") r.descendants;
                  let a, b, g = r.line in
                  Console.diag "longest line over %s: %s to %s\n"
                    (Console.plural g "generation" "generations")
                    (name a) (name b);
                  let sizes kind t =
                    let total = ref 0 in
                    for k = Array.length t - 1 downto 0 do
                      total := !total + t.(k);
                      if t.(k) > 0 then
                        Console.diag "%s persons with %s or more\n"
                          (Console.count !total)
                          (Console.plural
                             (int_of_float (10. ** float k))
                             (String.sub kind 0 (String.length kind - 1))
                             kind)
                    done
                  in
                  sizes "ancestors" r.ancestor_sizes;
                  sizes "descendants" r.descendant_sizes;
                  Console.finish "ancestors and descendants");
                Console.summary Console.Ok "Done" bname
            | exception Sys.Break ->
                Console.finish ~status:Console.Error "interrupted";
                Console.summary Console.Error "Stopped"
                  (bname ^ ": run consang again to go on");
                exit 1
            | exception Consang.TopologicalSortError p ->
                Console.error "Loop in database, %s is his/her own ancestor."
                  (Gutil.designation base p);
                Console.finish "";
                Console.summary Console.Error "Failed" bname;
                exit 2))
