let main () =
  let bname = ref "" in
  let fast = ref false in
  let cutoff_year = ref (None : int option) in
  let whitelist_file = ref "" in
  let blacklist_file = ref "" in
  let no_consang = ref false in
  let verbosity = ref 2 in
  let speclist =
    [
      ( "-y",
        Arg.Int (fun y -> cutoff_year := Some y),
        "<year> Cutoff year for public/private date estimation." );
      ( "--whitelist",
        Arg.String (fun s -> whitelist_file := s),
        "<file> File containing whitelist person keys." );
      ( "--blacklist",
        Arg.String (fun s -> blacklist_file := s),
        "<file> File containing blacklist person keys." );
      ("--no-consang", Arg.Set no_consang, " Skip consanguinity calculation.");
      ("-fast", Arg.Set fast, " Fast mode (load arrays in memory).");
      ("-q", Arg.Unit (fun () -> verbosity := 1), " Quiet mode.");
      ("-qq", Arg.Unit (fun () -> verbosity := 0), " Very quiet mode.");
      ("-nolock", Arg.Set Lock.no_lock_flag, " Do not lock database.");
    ]
  in
  let anonfun s =
    if !bname = "" then bname := s
    else raise (Arg.Bad "Cannot process multiple databases.")
  in
  let usage = "Usage: gwresync [options] <base>" in
  Arg.parse (Arg.align speclist) anonfun usage;
  if !bname = "" then (
    Printf.eprintf "Missing database name\n";
    Printf.eprintf "%s\n" (Arg.usage_string speclist usage);
    flush stderr;
    exit 2);
  let opts : Gwresync_lib.options =
    {
      bname = !bname;
      fast = !fast;
      cutoff_year = !cutoff_year;
      whitelist_file = !whitelist_file;
      blacklist_file = !blacklist_file;
      no_consang = !no_consang;
      verbosity = !verbosity;
    }
  in
  Gwresync_lib.execute opts

let () = main ()
