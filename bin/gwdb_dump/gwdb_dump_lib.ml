(** Low-level database inspection, selective dumping, and test fixture generator. *)

module Io : sig
  val with_secure_in_bin : string -> (in_channel -> 'a) -> 'a
  val with_base : string -> (Gwdb.base -> 'a) -> 'a
end = struct
  let with_secure_in_bin path f =
    let ic = Secure.open_in_bin path in
    Fun.protect ~finally:(fun () -> close_in ic) (fun () -> f ic)

  let with_base bdir f =
    let base_parent = Filename.dirname bdir in
    Secure.set_base_dir base_parent;
    Secure.add_assets base_parent;
    let base = Gwdb.open_base bdir in
    Gwdb.set_fpoi_cache base false;
    Fun.protect ~finally:(fun () -> Gwdb.close_base base) (fun () -> f base)
end

module Format_helpers : sig
  val join_int_list : int list -> string
  val format_ifam_array : Gwdb.ifam array -> string
  val format_iper_array : Gwdb.iper array -> string
end = struct
  let join_int_list l =
    let b = Buffer.create 256 in
    let rec loop = function
      | [] -> ()
      | [ x ] -> Buffer.add_string b (string_of_int x)
      | x :: xs ->
          Buffer.add_string b (string_of_int x);
          Buffer.add_char b ';';
          loop xs
    in
    loop l;
    Buffer.contents b

  let format_ifam_array arr =
    let b = Buffer.create 32 in
    Array.iteri
      (fun idx ifam ->
        if idx > 0 then Buffer.add_char b ';';
        Buffer.add_string b (Gwdb.string_of_ifam ifam))
      arr;
    Buffer.contents b

  let format_iper_array arr =
    let b = Buffer.create 32 in
    Array.iteri
      (fun idx ip ->
        if idx > 0 then Buffer.add_char b ';';
        Buffer.add_string b (Gwdb.string_of_iper ip))
      arr;
    Buffer.contents b
end

module Search_index : sig
  val dump_all : string -> unit
end = struct
  module Int_map = Map.Make (Int)

  let read_int_list ic len =
    let rec loop acc n =
      if n = 0 then List.rev acc else loop (input_binary_int ic :: acc) (n - 1)
    in
    loop [] len

  let dump_single bdir prefix =
    let inx_file = Filename.concat bdir (prefix ^ ".inx") in
    let dat_file = Filename.concat bdir (prefix ^ ".dat") in
    if Sys.file_exists inx_file && Sys.file_exists dat_file then (
      let ix : (int * int) array = Io.with_secure_in_bin inx_file input_value in
      let map, total_ipers =
        Io.with_secure_in_bin dat_file (fun ic_dat ->
            Array.fold_left
              (fun (acc_map, acc_total) (k, off) ->
                seek_in ic_dat off;
                let len = input_binary_int ic_dat in
                let ipl = read_int_list ic_dat len in
                (Int_map.add k ipl acc_map, acc_total + len))
              (Int_map.empty, 0) ix)
      in
      Printf.printf "=== SEARCH_INDEX [%s]: keys=%d total_refs=%d ===\n" prefix
        (Array.length ix) total_ipers;
      Int_map.iter
        (fun k ipl ->
          let refs_str = Format_helpers.join_int_list ipl in
          Printf.printf "  KEY[%d]: count=%d refs=[%s]\n" k (List.length ipl)
            refs_str)
        map)
    else Printf.printf "=== SEARCH_INDEX [%s]: none ===\n" prefix

  let dump_integrity bdir =
    let integrity_file = Filename.concat bdir "index_integrity" in
    if Sys.file_exists integrity_file then
      Io.with_secure_in_bin integrity_file (fun ic ->
          let content = really_input_string ic (in_channel_length ic) in
          Printf.printf "=== INDEX_INTEGRITY: '%s' ===\n" (String.trim content))
    else Printf.printf "=== INDEX_INTEGRITY: none ===\n"

  let dump_all bdir =
    Printf.printf "=== DUMPING SEARCH INDEX FILES ===\n";
    let prefixes =
      [
        "snames_marital";
        "snames_marital_lower";
        "snames";
        "snames_lower";
        "fnames";
        "fnames_lower";
      ]
    in
    List.iter (dump_single bdir) prefixes;
    dump_integrity bdir
end

module Name_index : sig
  val verify : Gwdb.base -> int -> unit
end = struct
  let verify_single_person base i =
    let ip = Gwdb.iper_of_int i in
    let p = Gwdb.poi base ip in
    let fn = Gwdb.p_first_name base p in
    let sn = Gwdb.p_surname base p in
    let occ = Gwdb.get_occ p in
    match Gwdb.person_of_key base fn sn occ with
    | Some found_ip ->
        let found_i = Gwdb.int_of_iper found_ip in
        if found_i = i then
          Printf.printf "  LOOKUP_OK: P[%d] %s %s %d -> %d\n" i fn sn occ i
        else
          Printf.printf "  LOOKUP_MISMATCH: P[%d] (%s %s %d) -> found %d\n" i fn
            sn occ found_i
    | None when fn = "?" && sn = "?" ->
        Printf.printf "  LOOKUP_EMPTY_NAME: P[%d] (? ? %d) -> None\n" i occ
    | None ->
        Printf.printf "  LOOKUP_FAILED: P[%d] (%s %s %d) -> None\n" i fn sn occ

  let verify base np =
    Printf.printf
      "=== PRIMARY NAME INDEX VERIFICATION (names.inx/names.acc): persons=%d ===\n"
      np;
    for i = 0 to np - 1 do
      verify_single_person base i
    done
end

module Base_dump : sig
  val dump_all : string -> unit
  val dump_stats : string -> unit
  val dump_person : string -> int -> (unit, string) result
  val dump_family : string -> int -> (unit, string) result
  val dump_patches : string -> unit
  val dump_notes_links : string -> unit
  val dump_keys : ?max:int -> string -> unit
  val dump_search_index : string -> unit
  val string_of_access : Def.access -> string
  val string_of_nldb_page : (Gwdb.iper, Gwdb.ifam) Def.NLDB.page -> string
end = struct
  type synchro_patch = {
    mutable synch_list : (string * int list * int list) list;
  }

  let dump_stats_of_base base =
    let np = Gwdb.nb_of_persons base in
    let nrp = Gwdb.nb_of_real_persons base in
    let nf = Gwdb.nb_of_families base in
    Printf.printf "=== BASE STATS: persons=%d real_persons=%d families=%d ===\n"
      np nrp nf

  let dump_stats bdir = Io.with_base bdir dump_stats_of_base

  let string_of_sex = function
    | Def.Male -> "M"
    | Def.Female -> "F"
    | Def.Neuter -> "?"

  let string_of_access = function
    | Def.IfTitles -> "iftitles"
    | Def.Public -> "public"
    | Def.Private -> "private"

  let format_parents base p =
    match Gwdb.get_parents p with
    | Some ifam ->
        let fam = Gwdb.foi base ifam in
        let fath = Gwdb.get_father fam in
        let moth = Gwdb.get_mother fam in
        Printf.sprintf "parents=(f:%s,m:%s)" (Gwdb.string_of_iper fath)
          (Gwdb.string_of_iper moth)
    | None -> "parents=none"

  let dump_single_person base i =
    let ip = Gwdb.iper_of_int i in
    let p = Gwdb.poi base ip in
    let fn = Gwdb.p_first_name base p in
    let sn = Gwdb.p_surname base p in
    let occ = Gwdb.sou base (Gwdb.get_occupation p) in
    let sex = string_of_sex (Gwdb.get_sex p) in
    let access = string_of_access (Gwdb.get_access p) in
    let fams = Gwdb.get_family p in
    let fams_str = Format_helpers.format_ifam_array fams in
    let parents_str = format_parents base p in
    Printf.printf "P[%d] %s %s sex=%s access=%s occ='%s' fams=[%s] %s\n" i fn sn
      sex access occ fams_str parents_str

  let dump_person bdir i =
    Io.with_base bdir (fun base ->
        let np = Gwdb.nb_of_persons base in
        if i < 0 || i >= np then
          Error
            (Printf.sprintf "Invalid person index %d (database has %d persons)"
               i np)
        else (
          dump_single_person base i;
          Ok ()))

  let dump_persons base np =
    for i = 0 to np - 1 do
      dump_single_person base i
    done

  let dump_single_family base i =
    let ifam = Gwdb.ifam_of_int i in
    let f = Gwdb.foi base ifam in
    let fath = Gwdb.get_father f in
    let moth = Gwdb.get_mother f in
    let ch = Gwdb.get_children f in
    let ch_str = Format_helpers.format_iper_array ch in
    Printf.printf "F[%d] father=%s mother=%s children=[%s]\n" i
      (Gwdb.string_of_iper fath) (Gwdb.string_of_iper moth) ch_str

  let dump_family bdir i =
    Io.with_base bdir (fun base ->
        let nf = Gwdb.nb_of_families base in
        if i < 0 || i >= nf then
          Error
            (Printf.sprintf "Invalid family index %d (database has %d families)"
               i nf)
        else (
          dump_single_family base i;
          Ok ()))

  let dump_families base nf =
    for i = 0 to nf - 1 do
      dump_single_family base i
    done

  let string_of_nldb_page = function
    | Def.NLDB.PgInd ip -> "PgInd(" ^ Gwdb.string_of_iper ip ^ ")"
    | Def.NLDB.PgFam ifam -> "PgFam(" ^ Gwdb.string_of_ifam ifam ^ ")"
    | Def.NLDB.PgNotes -> "PgNotes"
    | Def.NLDB.PgMisc s -> "PgMisc(" ^ s ^ ")"
    | Def.NLDB.PgWizard s -> "PgWizard(" ^ s ^ ")"

  let dump_notes_links_of_base base =
    let nldb = Gwdb.read_nldb base in
    Printf.printf "=== NOTES_LINKS: entries=%d ===\n" (List.length nldb);
    List.iter
      (fun (page, (str_l, key_ind_l)) ->
        let page_str = string_of_nldb_page page in
        Printf.printf "  PAGE: %s strings=[%s] keys=%d\n" page_str
          (String.concat ";" str_l) (List.length key_ind_l))
      nldb

  let dump_notes_links bdir = Io.with_base bdir dump_notes_links_of_base

  let dump_keys ?max:max_keys bdir =
    Io.with_base bdir (fun base ->
        let np = Gwdb.nb_of_persons base in
        let step =
          match max_keys with
          | Some m when m > 0 && m < np -> max 1 (np / m)
          | _ -> 1
        in
        let rec loop i =
          if i < np then (
            let ip = Gwdb.iper_of_int i in
            let p = Gwdb.poi base ip in
            let fn = Gwdb.p_first_name base p in
            let sn = Gwdb.p_surname base p in
            let occ = Gwdb.get_occ p in
            if fn <> "?" && sn <> "?" then Printf.printf "%s.%d.%s\n" fn occ sn;
            loop (i + step))
        in
        loop 0)

  let dump_search_index bdir = Search_index.dump_all bdir

  let dump_synchro_patches bdir =
    let synchro_file = Filename.concat bdir "synchro_patches" in
    if Sys.file_exists synchro_file then
      Io.with_secure_in_bin synchro_file (fun ic ->
          let s : synchro_patch = input_value ic in
          Printf.printf "=== SYNCHRO_PATCHES: entries=%d ===\n"
            (List.length s.synch_list);
          List.iter
            (fun (ts, ipl, ifaml) ->
              let ipl_str = Format_helpers.join_int_list ipl in
              let ifaml_str = Format_helpers.join_int_list ifaml in
              Printf.printf "  SYNCHRO: ts=%s persons=[%s] families=[%s]\n" ts
                ipl_str ifaml_str)
            s.synch_list)
    else Printf.printf "=== SYNCHRO_PATCHES: none ===\n"

  let dump_patches_file bdir =
    let patches_file = Filename.concat bdir "patches" in
    if Sys.file_exists patches_file then
      let sz = (Unix.stat patches_file).Unix.st_size in
      if sz >= 8 then
        Io.with_secure_in_bin patches_file (fun ic ->
            let magic = really_input_string ic 8 in
            Printf.printf "=== PATCHES_FILE: magic=%s size=%d ===\n" magic sz)
      else
        Printf.printf "=== PATCHES_FILE: invalid/truncated (size=%d) ===\n" sz
    else Printf.printf "=== PATCHES_FILE: none ===\n"

  let dump_patches bdir =
    dump_synchro_patches bdir;
    dump_patches_file bdir

  let dump_all bdir =
    Io.with_base bdir (fun base ->
        Gwdb.load_persons_array base;
        Gwdb.load_families_array base;
        Gwdb.load_strings_array base;
        Gwdb.load_ascends_array base;
        Gwdb.load_unions_array base;
        Gwdb.load_couples_array base;
        Fun.protect
          ~finally:(fun () ->
            Gwdb.clear_persons_array base;
            Gwdb.clear_families_array base;
            Gwdb.clear_strings_array base;
            Gwdb.clear_ascends_array base;
            Gwdb.clear_unions_array base;
            Gwdb.clear_couples_array base)
          (fun () ->
            let np = Gwdb.nb_of_persons base in
            let nf = Gwdb.nb_of_families base in
            dump_stats_of_base base;
            dump_persons base np;
            dump_families base nf;
            Name_index.verify base np;
            Search_index.dump_all bdir;
            dump_notes_links_of_base base;
            dump_synchro_patches bdir;
            dump_patches_file bdir))
end
