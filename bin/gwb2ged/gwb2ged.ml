module Driver = Geneweb_db.Driver
module Dirs = Geneweb_dirs

let with_indexes = ref false

let speclist opts =
  ("-indexes", Arg.Set with_indexes, " export indexes in gedcom")
  :: Gwexport.speclist opts
  |> List.sort (fun (a, _, _) (b, _, _) -> String.compare a b)
  |> Arg.align

let bname = ref None

let anonfun s =
  match !bname with
  | None -> bname := Some (Geneweb.GWPARAM.bname_of_arg ~prog:"gwb2ged" s)
  | Some _ -> raise (Arg.Bad "Cannot treat several databases")

let usage = "Usage: " ^ Filename.basename Sys.argv.(0) ^ " [options] base"

let ansel_warning =
  "Warning: ANSEL charset was administratively withdrawn in 2013. UTF-8 is \
   recommended for new GEDCOM files."

let () =
  let opts = ref Gwexport.default_opts in
  Arg.parse (speclist opts) anonfun usage;
  Secure.set_bases_dir !opts.bases_dir;
  if !opts.Gwexport.charset = Gwexport.Ansel then
    Printf.eprintf "%s\n%!" ansel_warning;
  match !bname with
  | None ->
      Arg.usage (speclist opts) usage;
      exit 2
  | Some bname ->
      Driver.with_database (Geneweb.GWPARAM.bpath bname) @@ fun base ->
      let opts = Gwexport.open_out_file !opts in
      let select = Gwexport.select base opts [] in
      Gwb2gedLib.gwb2ged base !with_indexes opts select
