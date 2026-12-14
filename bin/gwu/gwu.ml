open GwuLib
module Driver = Geneweb_db.Driver
module Dirs = Geneweb_dirs

let isolated = ref true
let bname = ref None

let parse_cmd () =
  let old_evt_dup = ref false in
  let speclist opts =
    ( "-old_evt_dup",
      Arg.Set old_evt_dup,
      " repeat the main events (birth, baptism, death, burial, main union) in \
       the pevt and fevt blocks, as before: for a gwc older than this version"
    )
    :: ( "-odir",
         Arg.String (fun s -> GwuLib.out_dir := s),
         "<dir> create files from original name in directory (else on -o file)"
       )
    :: ( "-no_isolated",
         Arg.Clear isolated,
         " do not export the isolated persons (no parents, family nor \
          relation); they are exported only when the whole database is." )
    :: ("-isolated", Arg.Set isolated, " (default, kept for compatibility).")
    :: ( "-old_gw",
         Arg.Set GwuLib.old_gw,
         " do not export additional fields (for backward compatibility: < 7.00)"
       )
    :: ( "-raw",
         Arg.Set GwuLib.raw_output,
         " raw output (without possible utf-8 conversion)" )
    :: ( "-sep",
         Arg.String
           (fun s -> GwuLib.separate_list := s :: !GwuLib.separate_list),
         " <1st_name.num surname> To use together with the option \"-odir\": \
          separate this person and all his ancestors and descendants sharing \
          the same surname. All the concerned families are displayed on \
          standard output instead of their associated files. This option can \
          be used several times." )
    :: ( "-sep_only_file",
         Arg.String (fun s -> GwuLib.only_file := s),
         "<file> with option \"-sep\", tells to separate only groups of that \
          file." )
    :: ( "-sep_limit",
         Arg.Int (fun i -> GwuLib.sep_limit := i),
         "<num> When using the option \"-sep\", groups of families can become \
          isolated in the files. Gwu reconnects them to the separated families \
          (i.e. displays them to standard output) if the size of these groups \
          is less than "
         ^ string_of_int !GwuLib.sep_limit
         ^ ". The present option changes this limit." )
    :: Gwexport.speclist opts
    |> List.sort (fun (a, _, _) (b, _, _) -> String.compare a b)
    |> Arg.align
  in
  let anonfun s =
    if !bname = None then
      bname := Some (Geneweb.GWPARAM.bname_of_arg ~prog:"gwu" s)
    else raise (Arg.Bad "Cannot treat several databases")
  in
  let opts = ref Gwexport.default_opts in
  Arg.parse (speclist opts) anonfun Gwexport.errmsg;
  match !bname with
  | None ->
      Arg.usage (speclist opts) Gwexport.errmsg;
      exit 2
  | Some bname -> (opts, bname, !old_evt_dup)

let ( // ) = Filename.concat

let () =
  let opts, bname, old_evt_dup = parse_cmd () in
  Secure.set_bases_dir !opts.bases_dir;
  let name =
    if !Gwexport.out_file = "" then !opts.bases_dir // (bname ^ ".gw")
    else Gwexport.resolve_out_file !opts
  in
  let oc = open_out name in
  opts :=
    {
      !opts with
      Gwexport.oc = (name, output_string oc, fun () -> close_out oc);
    };
  let opts = !opts in
  let bpath = Geneweb.GWPARAM.bpath bname in
  Driver.with_database bpath @@ fun base ->
  let select = Gwexport.select base opts [] in
  let src_oc_ht = Hashtbl.create 1009 in
  Driver.load_ascends_array base;
  Driver.load_strings_array base;
  if not opts.Gwexport.mem then (
    Driver.load_couples_array base;
    Driver.load_unions_array base;
    Driver.load_descends_array base;
    ());
  (if opts.Gwexport.test then
     let iper_filter, ifam_filter = select in
     let nb_persons =
       Geneweb_db.Collection.fold
         (fun count i ->
           if iper_filter i then (
             Printf.eprintf "P: %s\n"
               (Geneweb_db.Gutil.designation base (Driver.poi base i));
             count + 1)
           else count)
         0 (Driver.ipers base)
     in
     let nb_families =
       Geneweb_db.Collection.fold
         (fun count i ->
           if ifam_filter i then (
             let father = Driver.get_father (Driver.foi base i) in
             let mother = Driver.get_mother (Driver.foi base i) in
             Printf.eprintf "F: %s & %s\n"
               (Geneweb_db.Gutil.designation base (Driver.poi base father))
               (Geneweb_db.Gutil.designation base (Driver.poi base mother));
             count + 1)
           else count)
         0 (Driver.ifams base)
     in
     Printf.eprintf "Exporting %d persons and %d families\n" nb_persons
       nb_families);
  let _ofile, oc, close = opts.Gwexport.oc in
  if not !GwuLib.raw_output then oc "encoding: utf-8\n";
  if !GwuLib.old_gw then oc "\n" else oc (GwuLib.gwplus_header old_evt_dup);
  GwuLib.prepare_free_occ base;
  GwuLib.gwu ~old_evt_dup opts !isolated base bpath !out_dir src_oc_ht select;
  Hashtbl.iter (fun _ (_, _, close) -> close ()) src_oc_ht;
  close ()
