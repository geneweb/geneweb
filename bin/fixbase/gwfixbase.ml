open Geneweb
module Driver = Geneweb_db.Driver
module Dirs = Geneweb_dirs
module Gutil = Geneweb_db.Gutil
module Collection = Geneweb_db.Collection

let nb_ind_init = ref 0
let note_entries = ref []

let dump_persons bpath ofile =
  Driver.with_database bpath @@ fun base ->
  let nb_ind = Driver.nb_of_persons base in
  let nb_fam = Driver.nb_of_families base in
  let undef = ref 0 in
  let result =
    Collection.fold
      (fun acc p ->
        let designation = Gutil.designation base p in
        let head =
          String.sub designation 0 (min 3 (String.length designation))
          |> Name.lower
        in
        if designation <> "?.0 ?" then (head, designation) :: acc
        else (
          incr undef;
          acc))
      [] (Driver.persons base)
    |> List.sort (fun (h1, _) (h2, _) -> String.compare h1 h2)
  in
  let oc = if ofile <> "" then Some (open_out ofile) else None in
  List.iter
    (fun (_, d) ->
      match oc with
      | Some oc -> output_string oc (d ^ "\n")
      | None -> print_endline d)
    result;
  let real_count = List.length result in
  let check = real_count + !undef in
  Printf.eprintf "Base %s\n" bpath;
  Printf.eprintf "Final state: %d persons (initial value %d), %d families\n"
    nb_ind !nb_ind_init nb_fam;
  Printf.eprintf "             %d real persons , %d ?.0 ?, %d+%d=%d (%d)\n"
    real_count !undef real_count !undef check !nb_ind_init

let changed_part s s' =
  let n = String.length s and n' = String.length s' in
  let cont s i = Char.code s.[i] land 0xC0 = 0x80 in
  let rec prefix i =
    if i < n && i < n' && s.[i] = s'.[i] then prefix (i + 1) else i
  in
  let rec back i =
    if i > 0 && ((i < n && cont s i) || (i < n' && cont s' i)) then back (i - 1)
    else i
  in
  let p = back (prefix 0) in
  let rec suffix j =
    if j < n - p && j < n' - p && s.[n - 1 - j] = s'.[n' - 1 - j] then
      suffix (j + 1)
    else j
  in
  let rec forth j = if j > 0 && cont s (n - j) then forth (j - 1) else j in
  let e = n - forth (suffix 0) in
  let rec cut i k =
    if i >= e then String.sub s p (e - p)
    else if k = 0 then String.sub s p (i - p) ^ "…"
    else cut (i + Uchar.utf_decode_length (String.get_utf_8_uchar s i)) (k - 1)
  in
  cut p 40

let aux txt
    (fn :
      ?report:(Fixbase.patch -> unit) ->
      (int -> int -> unit) ->
      Driver.base ->
      unit) ~v1 ~v2 base n cnt =
  let string_of_patch =
    let string_of_p i = Gutil.designation base (Driver.poi base i) in
    let string_of_f i =
      let fam = Driver.foi base i in
      Printf.sprintf "[%s & %s]"
        (string_of_p @@ Driver.get_father fam)
        (string_of_p @@ Driver.get_mother fam)
    in
    function
    | Fixbase.Fix_NBDS (ip, fields) ->
        Printf.sprintf "Synchronized %s of %s"
          (String.concat ", " fields)
          (string_of_p ip)
    | Unfixed_NotDead ip ->
        Printf.sprintf
          "Not fixed, to verify manually: not dead but death event without \
           date, burial or cremation event for %s"
          (string_of_p ip)
    | Unfixed_UnknownBurial ip ->
        Printf.sprintf
          "Not fixed, to verify manually: burial or cremation event without \
           date nor place for %s"
          (string_of_p ip)
    | Fix_AddedUnion ip -> Printf.sprintf "Added union for: %s" (string_of_p ip)
    | Fix_AddedParents ip ->
        Printf.sprintf "Fixed missing parents for: %s" (string_of_p ip)
    | Fix_ParentDeleted ip ->
        Printf.sprintf "Deleted parents for: %s" (string_of_p ip)
    | Fix_AddedChild ifam ->
        Printf.sprintf "Added child in: %s" (string_of_f ifam)
    | Fix_RemovedUnion (ip, ifam) ->
        Printf.sprintf "Removing ifam %s from [%s] unions"
          (Driver.Ifam.to_string ifam)
          (string_of_p ip)
    | Fix_RemovedDuplicateUnion (ip, ifam) ->
        Printf.sprintf "Removing duplicate ifam %s from [%s] unions"
          (Driver.Ifam.to_string ifam)
          (string_of_p ip)
    | Fix_RemovedDuplicateChild (ifam, ip) ->
        Printf.sprintf "Removing duplicate child %s from %s" (string_of_p ip)
          (string_of_f ifam)
    | Fix_AddedRelatedFromPevent (ip, ip2) | Fix_AddedRelatedFromFevent (ip, ip2)
      ->
        Printf.sprintf "Added related %s to %s" (string_of_p ip2)
          (string_of_p ip)
    | Fix_MarriageDivorce (ifam, r, r', fields) ->
        let relation =
          if r = r' then []
          else
            [
              Printf.sprintf "relation %s -> %s" (Def.show_relation_kind r)
                (Def.show_relation_kind r');
            ]
        in
        Printf.sprintf "Fixed %s of %s"
          (String.concat ", " (relation @ fields))
          (string_of_f ifam)
    | Fix_MissingSpouse (ifam, iper) ->
        Printf.sprintf "Fixed missing spouse (%s) in family %s"
          (string_of_p iper) (string_of_f ifam)
    | Fix_WrongUTF8Encoding (ifam_opt, iper_opt, (s, s')) ->
        Printf.sprintf "%s in %s: \"%s\""
          (if String.is_valid_utf_8 s then "NFC normalization"
           else "Invalid UTF-8 replaced")
          (match (ifam_opt, iper_opt) with
          | Some i, _ -> string_of_f i
          | None, Some i -> string_of_p i
          | None, None -> assert false)
          (changed_part s s')
    | Fix_UpdatedOcc (iper, oocc, nocc) ->
        Printf.sprintf "Updated occ for %s: %d -> %d" (string_of_p iper) oocc
          nocc
    | Fix_ChildrenOrder (ifam, before, after) ->
        (* new order given as former ranks, e.g. "1 2 3 -> 3 1 2" *)
        let rank ip =
          let rec loop i =
            if i >= Array.length before then "?"
            else if before.(i) = ip then string_of_int (i + 1)
            else loop (i + 1)
          in
          loop 0
        in
        let ranks a = Array.to_list a |> List.map rank |> String.concat " " in
        Printf.sprintf "Reordered children of %s: %s -> %s" (string_of_f ifam)
          (ranks before) (ranks after)
    | Fix_UnidecodeKey (ip, o, n, kip) ->
        Printf.sprintf "Key of %s: %s -> %s%s" (string_of_p ip) o n
          (match kip with
          | Some kip -> ", renumbered (key of " ^ string_of_p kip ^ ")"
          | None -> "")
    | Fix_RenamedFile (o, n) -> Printf.sprintf "Renamed %s -> %s" o n
    | Unfixed_RenamedFile (o, n, why) ->
        Printf.sprintf "Not fixed, to verify manually: %s not renamed %s (%s)" o
          n why
    | Fix_NotesLinks (ip, n) ->
        Printf.sprintf "Rewrote the links to %s in %d pages" (string_of_p ip) n
    | Unfixed_FoldingCollision (ip, kip) ->
        Printf.sprintf
          "Not fixed: %s has the key of %s with the current folding of the \
           names only, use -unidecode-keys"
          (string_of_p ip) (string_of_p kip)
    | Unfixed_AmbiguousLinks (ip, kip, n) ->
        Printf.sprintf
          "Not fixed, to verify manually: links of %d pages to %s or %s, not \
           rewritten"
          n (string_of_p ip) (string_of_p kip)
  in
  let i' = ref 0 in
  if v1 then (
    print_endline txt;
    flush stdout;
    ProgrBar.start ());
  let progress =
    if v2 then (fun i n ->
      ProgrBar.run i n;
      i' := i)
    else if v1 then ProgrBar.run
    else fun _ _ -> ()
  in
  let count s =
    Option.iter
      (fun e -> note_entries := e :: !note_entries)
      (Fixbase.note_entry base s);
    match s with
    | Fixbase.Unfixed_UnknownBurial _ | Unfixed_NotDead _
    | Unfixed_RenamedFile _ | Unfixed_AmbiguousLinks _
    | Unfixed_FoldingCollision _ ->
        ()
    | _ -> incr cnt
  in
  let report =
    if v2 then
      Some
        (fun s ->
          count s;
          ProgrBar.suspend ();
          print_endline @@ "\t" ^ string_of_patch s;
          flush stdout;
          ProgrBar.restart !i' n)
    else Some count
  in
  fn ?report progress base;
  if v1 then ProgrBar.finish ()

let check_NBDS = aux "Check persons' NBDS" Fixbase.check_NBDS
let check_not_dead = aux "Check persons not dead" Fixbase.check_not_dead

let check_families_parents =
  aux "Check families' parents" Fixbase.check_families_parents

let check_families_children =
  aux "Check families' children" Fixbase.check_families_children

let check_persons_parents =
  aux "Check persons' parents" Fixbase.check_persons_parents

let check_persons_families =
  aux "Check persons' families" Fixbase.check_persons_families

let check_pevents_witnesses =
  aux "Check persons' events witnesses" Fixbase.check_pevents_witnesses

let check_fevents_witnesses =
  aux "Check family events witnesses" Fixbase.check_fevents_witnesses

let fix_marriage_divorce =
  aux "Fix families' marriage and divorce" Fixbase.fix_marriage_divorce

let fix_missing_spouses =
  aux "Fix families' missing spouses" Fixbase.fix_missing_spouses

let fix_utf8_sequence =
  aux "Fix invalid UTF-8 sequence" Fixbase.fix_utf8_sequence

let fix_key =
  aux "Fix duplicate keys and negative occurrence numbers" Fixbase.fix_key

let fix_children_order = aux "Fix children order" Fixbase.fix_children_order

let fix_unidecode_keys ~apply conf ~v1 ~v2 base n cnt =
  let keys = ref 0 in
  let moved = ref 0 in
  let files = ref 0 in
  let fix ?report progress base =
    let report patch =
      (match patch with
      | Fixbase.Fix_UnidecodeKey (_, _, _, kip) ->
          incr keys;
          if Option.is_some kip then incr moved
      | Fix_RenamedFile _ -> incr files
      | _ -> ());
      Option.iter (fun fn -> fn patch) report
    in
    Fixbase.fix_unidecode_keys ~apply conf ~report progress base
  in
  aux "Fix the keys changed by the current folding of the names" fix ~v1 ~v2
    base n cnt;
  if v1 then
    Printf.printf "Keys changed: %d, renumbered: %d, files renamed: %d\n%!"
      !keys !moved !files

let check base conf ~apply ~verbosity ~fast ~unidecode_keys ~f_spouses
    ~f_parents ~f_children ~p_parents ~p_families ~p_NBDS ~p_not_dead
    ~pevents_witnesses ~fevents_witnesses ~marriage_divorce ~invalid_utf8 ~key
    ~children_order =
  let v1 = !verbosity >= 1 in
  let v2 = !verbosity >= 2 in
  if not v1 then Mutil.verbose := false;
  let fast = !fast in
  let fix = ref 0 in
  let nb_fam = Driver.nb_of_families base in
  let nb_ind = Driver.nb_of_persons base in
  if fast then (
    Driver.load_strings_array base;
    Driver.load_persons_array base;
    Driver.load_families_array base);
  if !unidecode_keys then
    fix_unidecode_keys ~apply:!apply conf ~v1 ~v2 base (2 * nb_ind) fix;
  if !f_spouses then fix_missing_spouses ~v1 ~v2 base nb_fam fix;
  if !f_parents then check_families_parents ~v1 ~v2 base nb_fam fix;
  if !f_children then check_families_children ~v1 ~v2 base nb_fam fix;
  if !p_parents then check_persons_parents ~v1 ~v2 base nb_ind fix;
  if !p_NBDS then check_NBDS base ~v1 ~v2 nb_ind fix;
  if !p_not_dead then check_not_dead ~v1 ~v2 base nb_ind fix;
  if !p_families then check_persons_families ~v1 ~v2 base nb_ind fix;
  if !pevents_witnesses then check_pevents_witnesses ~v1 ~v2 base nb_ind fix;
  if !fevents_witnesses then check_fevents_witnesses ~v1 ~v2 base nb_fam fix;
  if !marriage_divorce then fix_marriage_divorce ~v1 ~v2 base nb_fam fix;
  if !invalid_utf8 then fix_utf8_sequence ~v1 ~v2 base (nb_fam + nb_ind) fix;
  if !key then fix_key ~v1 ~v2 base nb_ind fix;
  if !children_order then fix_children_order ~v1 ~v2 base nb_fam fix;
  if not !apply then (
    if v1 then
      Printf.printf "%d changes found, not committed (use -apply)\n%!" !fix)
  else (
    if !fix <> 0 then (
      Driver.commit_patches base;
      if v1 then (
        Printf.printf "%d changes committed\n" !fix;
        flush stdout))
    else if v1 then (
      Printf.printf "No change\n";
      flush stdout);
    Fixbase.write_note conf base "gwfixbase" (List.rev !note_entries);
    if v1 && !note_entries <> [] then
      Printf.printf "%d entries in the note gwfixbase (m=NOTES&f=gwfixbase)\n%!"
        (List.length !note_entries);
    if v1 then (
      Printf.printf "Rebuilding the indexes..\n";
      flush stdout);
    Driver.sync base;
    if v1 then (
      Printf.printf "Done\n";
      flush stdout));
  if fast then (
    Driver.clear_strings_array base;
    Driver.clear_persons_array base;
    Driver.clear_families_array base)

(**/**)

let bname = ref None
let verbosity = ref 2
let fast = ref false
let unidecode_keys = ref false
let f_spouses = ref false
let f_parents = ref false
let f_children = ref false
let p_parents = ref false
let p_families = ref false
let p_NBDS = ref false
let p_not_dead = ref false
let pevents_witnesses = ref false
let fevents_witnesses = ref false
let marriage_divorce = ref false
let invalid_utf8 = ref false
let key = ref false
let children_order = ref false
let index = ref false
let history = ref false
let apply = ref false
let dump = ref false
let ofile = ref ""
let bases_dir = ref (Dirs.path Secure.default_bases_dir)

let speclist =
  [
    ("-bd", Arg.String (fun s -> bases_dir := s), " Bases folder");
    ("-apply", Arg.Set apply, " commit the changes");
    ("-dry-run", Arg.Clear apply, " do not commit the changes (default)");
    ("-q", Arg.Unit (fun () -> verbosity := 1), " quiet mode");
    ("-qq", Arg.Unit (fun () -> verbosity := 0), " very quiet mode");
    ("-fast", Arg.Set fast, " fast mode. Needs more memory.");
    ("-families-parents", Arg.Set f_parents, " fix families’ parents links");
    ("-families-children", Arg.Set f_children, " fix families’ children links");
    ( "-families-spouses",
      Arg.Set f_spouses,
      " restore the deleted persons still parents of a family" );
    ( "-persons-NBDS",
      Arg.Set p_NBDS,
      " fix persons' birth, baptism, death and burial events" );
    ( "-persons-not-dead",
      Arg.Set p_not_dead,
      " report the persons not dead having a death event without date, a \
       burial or a cremation" );
    ( "-unidecode-keys",
      Arg.Set unidecode_keys,
      " move a base built with the former folding of the names (before the \
       corrections of the Unidecode table) to the current one: renumber the \
       colliding keys, rename the files named after the keys, rewrite the \
       links of the notes; run it once, before any other fix and before \
       update_nldb (not included in the default set)" );
    ("-persons-parents", Arg.Set p_parents, " fix persons’ parents links");
    ("-persons-families", Arg.Set p_families, " fix persons’ families links");
    ( "-pevents-witnesses",
      Arg.Set pevents_witnesses,
      " fix witnesses of personal events" );
    ( "-fevents-witnesses",
      Arg.Set fevents_witnesses,
      " fix witnesses of family events" );
    ( "-marriage-divorce",
      Arg.Set marriage_divorce,
      " fix marriage and divorce events" );
    ( "-person-key",
      Arg.Set key,
      " fix duplicate person keys and negative occurrence numbers" );
    ( "-children-order",
      Arg.Set children_order,
      " put dated children in birth order (undated ones are not moved; not \
       included in the default set)" );
    ("-dump", Arg.Set dump, " dump list of persons");
    ("-o", Arg.String (fun x -> ofile := x), " dump list of persons in ofile");
    ( "-index",
      Arg.Unit
        (fun () ->
          index := true;
          apply := true),
      " rebuild the indexes (implies -apply)" );
    ("-invalid-utf8", Arg.Set invalid_utf8, " fix invalid UTF-8 sequences");
    ( "-history",
      Arg.Set history,
      " convert the history of changes (history_d) to the current format" );
  ]
  |> List.sort (fun (a, _, _) (b, _, _) -> String.compare a b)
  |> Arg.align

let anonfun i = bname := Some (GWPARAM.bname_of_arg ~prog:"gwfixbase" i)
let usage = "Usage: " ^ Sys.argv.(0) ^ " [OPTION] base"

let main () =
  Arg.parse speclist anonfun usage;
  Secure.set_bases_dir !bases_dir;
  match !bname with
  | None ->
      Arg.usage speclist usage;
      exit 2
  | Some bname ->
      let bpath = GWPARAM.bpath bname in
      let lock_file = Mutil.lock_file bpath in
      let on_exn exn bt =
        Format.eprintf "%a@." Lock.pp_exception (exn, bt);
        exit 2
      in
      Driver.with_database bpath @@ fun base ->
      let nb_fam = Driver.nb_of_families base in
      let nb_ind = Driver.nb_of_persons base in
      let nb_real_ind = Driver.nb_of_real_persons base in
      nb_ind_init := nb_ind;
      Printf.eprintf "GwFixbase for base %s\n" bpath;
      Printf.eprintf
        "Initial state: %d persons, %d real persons, %d families\n%!" nb_ind
        nb_real_ind nb_fam;

      Lock.control ~on_exn ~wait:false ~lock_file @@ fun () ->
      let fixes =
        !f_spouses || !f_parents || !f_children || !p_parents || !p_families
        || !pevents_witnesses || !fevents_witnesses || !marriage_divorce
        || !p_NBDS || !invalid_utf8 || !key || !index || !children_order
        || !p_not_dead || !unidecode_keys
      in
      if fixes || !history then ()
      else (
        f_spouses := true;
        f_parents := true;
        f_children := true;
        p_parents := true;
        p_families := true;
        pevents_witnesses := true;
        fevents_witnesses := true;
        marriage_divorce := true;
        p_NBDS := true;
        p_not_dead := true;
        invalid_utf8 := true;
        key := true);
      let layout = Layout.of_bname ~mode:Layout.Detect bname in
      let conf =
        {
          Config.empty with
          Config.bname;
          layout;
          base_env = Util.read_base_env layout "" false;
        }
      in
      if fixes || not !history then
        check base conf ~apply ~fast ~verbosity ~unidecode_keys ~f_spouses
          ~f_parents ~f_children ~p_NBDS ~p_not_dead ~p_parents ~p_families
          ~pevents_witnesses ~fevents_witnesses ~marriage_divorce ~invalid_utf8
          ~key ~children_order;
      (if !history then
         let n = HistoryDiff.convert ~dry_run:(not !apply) conf base in
         Printf.eprintf "%d history files converted\n%!" n);
      if !dump then dump_persons bpath !ofile

let _ = main ()
