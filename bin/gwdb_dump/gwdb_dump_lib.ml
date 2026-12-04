(** Low-level database inspection, structural comparison, and test fixture generator. *)

module Io : sig
  val with_secure_in_bin : string -> (in_channel -> 'a) -> 'a
  val with_base : string -> (Gwdb.base -> 'a) -> 'a
end = struct
  let with_secure_in_bin path f =
    let ic = Secure.open_in_bin path in
    Fun.protect ~finally:(fun () -> close_in ic) (fun () -> f ic)

  let with_base bdir f =
    Secure.set_base_dir (Filename.dirname bdir);
    let base = Gwdb.open_base bdir in
    Gwdb.set_fpoi_cache base false;
    Fun.protect ~finally:(fun () -> Gwdb.close_base base) (fun () -> f base)
end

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
      let ix : (int * int) array =
        Io.with_secure_in_bin inx_file (fun ic_inx -> input_value ic_inx)
      in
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
          let refs_str = join_int_list ipl in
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
    match (Gwdb.person_of_key base fn sn occ, fn = "?" && sn = "?") with
    | Some found_ip, _ ->
        let found_i = Gwdb.int_of_iper found_ip in
        if found_i = i then
          Printf.printf "  LOOKUP_OK: P[%d] %s %s %d -> %d\n" i fn sn occ i
        else
          Printf.printf "  LOOKUP_MISMATCH: P[%d] (%s %s %d) -> found %d\n" i fn
            sn occ found_i
    | None, true ->
        Printf.printf "  LOOKUP_EMPTY_NAME: P[%d] (? ? %d) -> None\n" i occ
    | None, false ->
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
  val verify_access_diff : string -> string -> (unit, string) result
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

  let dump_stats bdir = Io.with_base bdir (fun base -> dump_stats_of_base base)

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
    let fams_str = format_ifam_array fams in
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
    let ch_str = format_iper_array ch in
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

  let dump_notes_links bdir =
    Io.with_base bdir (fun base -> dump_notes_links_of_base base)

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
              let ipl_str = join_int_list ipl in
              let ifaml_str = join_int_list ifaml in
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

  let verify_access_diff bdir_gnt bdir_new =
    Io.with_base bdir_gnt (fun base_gnt ->
        Io.with_base bdir_new (fun base_new ->
            Gwdb.set_fpoi_cache base_gnt false;
            Gwdb.set_fpoi_cache base_new false;
            Gwdb.load_persons_array base_gnt;
            Gwdb.load_persons_array base_new;
            Gwdb.load_strings_array base_gnt;
            Gwdb.load_strings_array base_new;
            Fun.protect
              ~finally:(fun () ->
                Gwdb.clear_persons_array base_gnt;
                Gwdb.clear_persons_array base_new;
                Gwdb.clear_strings_array base_gnt;
                Gwdb.clear_strings_array base_new)
              (fun () ->
                let np = Gwdb.nb_of_persons base_gnt in
                let np_new = Gwdb.nb_of_persons base_new in
                if np <> np_new then
                  Error
                    (Printf.sprintf "Person count mismatch: gnt=%d, new=%d" np
                       np_new)
                else
                  let whitelisted = ref 0 in
                  let unverified = ref 0 in
                  for i = 0 to np - 1 do
                    let ip = Gwdb.iper_of_int i in
                    let p_gnt = Gwdb.poi base_gnt ip in
                    let p_new = Gwdb.poi base_new ip in
                    let acc_gnt = Gwdb.get_access p_gnt in
                    let acc_new = Gwdb.get_access p_new in
                    if acc_gnt <> acc_new then
                      match (acc_gnt, acc_new) with
                      | Def.IfTitles, Def.Public ->
                          incr whitelisted;
                          if !whitelisted <= 5 then
                            Printf.printf
                              "  [VERIFIED BUG FIX] P[%d] %s %s: promoted from \
                               IfTitles to Public by gwResync\n"
                              i
                              (Gwdb.p_first_name base_gnt p_gnt)
                              (Gwdb.p_surname base_gnt p_gnt)
                      | _ ->
                          incr unverified;
                          Printf.eprintf
                            "  [UNEXPECTED ACCESS DIFF] P[%d] %s %s: gnt=%s, \
                             new=%s\n"
                            i
                            (Gwdb.p_first_name base_gnt p_gnt)
                            (Gwdb.p_surname base_gnt p_gnt)
                            (string_of_access acc_gnt)
                            (string_of_access acc_new)
                  done;
                  if !whitelisted > 5 then
                    Printf.printf
                      "  ... and %d more verified promotions from IfTitles to \
                       Public.\n"
                      (!whitelisted - 5);
                  Printf.printf
                    "Access verification summary: %d verified promotions, %d \
                     unexpected differences.\n"
                    !whitelisted !unverified;
                  if !unverified > 0 then
                    Error
                      (Printf.sprintf
                         "Found %d unexpected access rights differences!"
                         !unverified)
                  else Ok ())))
end

module Diff : sig
  type diff_result =
    | Equivalent
    | Count_mismatch of {
        persons1 : int;
        persons2 : int;
        families1 : int;
        families2 : int;
      }
    | Content_mismatch of { person_diffs : int; family_diffs : int }

  val is_equivalent : diff_result -> bool

  val compare_bases :
    ?allow_access_promotions:bool -> string -> string -> diff_result

  val compare_nldb : string -> string -> (unit, string) result
end = struct
  type diff_result =
    | Equivalent
    | Count_mismatch of {
        persons1 : int;
        persons2 : int;
        families1 : int;
        families2 : int;
      }
    | Content_mismatch of { person_diffs : int; family_diffs : int }

  let is_equivalent = function
    | Equivalent -> true
    | Count_mismatch _ | Content_mismatch _ -> false

  let equal_ipers arr1 arr2 =
    Array.length arr1 = Array.length arr2
    &&
    let rec loop i =
      if i = Array.length arr1 then true
      else if arr1.(i) <> arr2.(i) then false
      else loop (i + 1)
    in
    loop 0

  let equal_ifams arr1 arr2 =
    Array.length arr1 = Array.length arr2
    &&
    let rec loop i =
      if i = Array.length arr1 then true
      else if arr1.(i) <> arr2.(i) then false
      else loop (i + 1)
    in
    loop 0

  let equal_title_names base1 base2 tn1 tn2 =
    match (tn1, tn2) with
    | Def.Tmain, Def.Tmain | Def.Tnone, Def.Tnone -> true
    | Def.Tname s1, Def.Tname s2 -> Gwdb.sou base1 s1 = Gwdb.sou base2 s2
    | _ -> false

  let equal_titles base1 base2 t1 t2 =
    equal_title_names base1 base2 t1.Def.t_name t2.Def.t_name
    && Gwdb.sou base1 t1.Def.t_ident = Gwdb.sou base2 t2.Def.t_ident
    && Gwdb.sou base1 t1.Def.t_place = Gwdb.sou base2 t2.Def.t_place
    && t1.Def.t_date_start = t2.Def.t_date_start
    && t1.Def.t_date_end = t2.Def.t_date_end
    && t1.Def.t_nth = t2.Def.t_nth

  let equal_title_lists base1 base2 l1 l2 =
    List.length l1 = List.length l2
    && List.for_all2 (equal_titles base1 base2) l1 l2

  let equal_pevents base1 base2 pe1 pe2 =
    Gwdb.get_pevent_name pe1 = Gwdb.get_pevent_name pe2
    && Gwdb.get_pevent_date pe1 = Gwdb.get_pevent_date pe2
    && Gwdb.sou base1 (Gwdb.get_pevent_place pe1)
       = Gwdb.sou base2 (Gwdb.get_pevent_place pe2)
    && Gwdb.sou base1 (Gwdb.get_pevent_note pe1)
       = Gwdb.sou base2 (Gwdb.get_pevent_note pe2)
    && Gwdb.sou base1 (Gwdb.get_pevent_src pe1)
       = Gwdb.sou base2 (Gwdb.get_pevent_src pe2)
    && Gwdb.get_pevent_witnesses pe1 = Gwdb.get_pevent_witnesses pe2

  let equal_pevent_lists base1 base2 l1 l2 =
    List.length l1 = List.length l2
    && List.for_all2 (equal_pevents base1 base2) l1 l2

  let equal_fevents base1 base2 fe1 fe2 =
    Gwdb.get_fevent_name fe1 = Gwdb.get_fevent_name fe2
    && Gwdb.get_fevent_date fe1 = Gwdb.get_fevent_date fe2
    && Gwdb.sou base1 (Gwdb.get_fevent_place fe1)
       = Gwdb.sou base2 (Gwdb.get_fevent_place fe2)
    && Gwdb.sou base1 (Gwdb.get_fevent_note fe1)
       = Gwdb.sou base2 (Gwdb.get_fevent_note fe2)
    && Gwdb.sou base1 (Gwdb.get_fevent_src fe1)
       = Gwdb.sou base2 (Gwdb.get_fevent_src fe2)
    && Gwdb.get_fevent_witnesses fe1 = Gwdb.get_fevent_witnesses fe2

  let equal_fevent_lists base1 base2 l1 l2 =
    List.length l1 = List.length l2
    && List.for_all2 (equal_fevents base1 base2) l1 l2

  let equal_string_lists base1 base2 l1 l2 =
    List.length l1 = List.length l2
    && List.for_all2 (fun s1 s2 -> Gwdb.sou base1 s1 = Gwdb.sou base2 s2) l1 l2

  let compare_bases ?(allow_access_promotions = false) bdir1 bdir2 =
    Io.with_base bdir1 (fun base1 ->
        Io.with_base bdir2 (fun base2 ->
            Gwdb.set_fpoi_cache base1 false;
            Gwdb.set_fpoi_cache base2 false;
            let np1 = Gwdb.nb_of_persons base1 in
            let np2 = Gwdb.nb_of_persons base2 in
            let nf1 = Gwdb.nb_of_families base1 in
            let nf2 = Gwdb.nb_of_families base2 in
            if np1 <> np2 || nf1 <> nf2 then (
              if np1 <> np2 then
                Printf.eprintf "Person count mismatch: base1=%d, base2=%d\n" np1
                  np2;
              if nf1 <> nf2 then
                Printf.eprintf "Family count mismatch: base1=%d, base2=%d\n" nf1
                  nf2;
              Count_mismatch
                {
                  persons1 = np1;
                  persons2 = np2;
                  families1 = nf1;
                  families2 = nf2;
                })
            else
              let person_diffs = ref 0 in
              let whitelisted_promotions = ref 0 in
              (* Phase 1: Persons, strings, ascends, and unions comparison *)
              Gwdb.load_persons_array base1;
              Gwdb.load_persons_array base2;
              Gwdb.load_strings_array base1;
              Gwdb.load_strings_array base2;
              Gwdb.load_ascends_array base1;
              Gwdb.load_ascends_array base2;
              Gwdb.load_unions_array base1;
              Gwdb.load_unions_array base2;
              Fun.protect
                ~finally:(fun () ->
                  Gwdb.clear_persons_array base1;
                  Gwdb.clear_persons_array base2;
                  Gwdb.clear_strings_array base1;
                  Gwdb.clear_strings_array base2;
                  Gwdb.clear_ascends_array base1;
                  Gwdb.clear_ascends_array base2;
                  Gwdb.clear_unions_array base1;
                  Gwdb.clear_unions_array base2)
                (fun () ->
                  for i = 0 to np1 - 1 do
                    let ip = Gwdb.iper_of_int i in
                    let p1 = Gwdb.poi base1 ip in
                    let p2 = Gwdb.poi base2 ip in
                    let fn1 = Gwdb.p_first_name base1 p1 in
                    let fn2 = Gwdb.p_first_name base2 p2 in
                    let sn1 = Gwdb.p_surname base1 p1 in
                    let sn2 = Gwdb.p_surname base2 p2 in
                    let occ1 = Gwdb.get_occ p1 in
                    let occ2 = Gwdb.get_occ p2 in
                    let sex1 = Gwdb.get_sex p1 in
                    let sex2 = Gwdb.get_sex p2 in
                    let occupation1 = Gwdb.sou base1 (Gwdb.get_occupation p1) in
                    let occupation2 = Gwdb.sou base2 (Gwdb.get_occupation p2) in
                    let acc1 = Gwdb.get_access p1 in
                    let acc2 = Gwdb.get_access p2 in
                    let birth1 = Gwdb.get_birth p1 in
                    let birth2 = Gwdb.get_birth p2 in
                    let bplace1 = Gwdb.sou base1 (Gwdb.get_birth_place p1) in
                    let bplace2 = Gwdb.sou base2 (Gwdb.get_birth_place p2) in
                    let death1 = Gwdb.get_death p1 in
                    let death2 = Gwdb.get_death p2 in
                    let dplace1 = Gwdb.sou base1 (Gwdb.get_death_place p1) in
                    let dplace2 = Gwdb.sou base2 (Gwdb.get_death_place p2) in
                    let par1 = Gwdb.get_parents p1 in
                    let par2 = Gwdb.get_parents p2 in
                    let fams1 = Gwdb.get_family p1 in
                    let fams2 = Gwdb.get_family p2 in
                    let consang1 = Gwdb.get_consang p1 in
                    let consang2 = Gwdb.get_consang p2 in
                    let notes1 = Gwdb.sou base1 (Gwdb.get_notes p1) in
                    let notes2 = Gwdb.sou base2 (Gwdb.get_notes p2) in
                    let titles1 = Gwdb.get_titles p1 in
                    let titles2 = Gwdb.get_titles p2 in
                    let fna1 = Gwdb.get_first_names_aliases p1 in
                    let fna2 = Gwdb.get_first_names_aliases p2 in
                    let sna1 = Gwdb.get_surnames_aliases p1 in
                    let sna2 = Gwdb.get_surnames_aliases p2 in
                    let pevents1 = Gwdb.get_pevents p1 in
                    let pevents2 = Gwdb.get_pevents p2 in
                    if
                      fn1 <> fn2 || sn1 <> sn2 || occ1 <> occ2 || sex1 <> sex2
                      || occupation1 <> occupation2
                    then (
                      incr person_diffs;
                      if !person_diffs <= 10 then
                        Printf.eprintf
                          "  Mismatch person %d: '%s %s' (occ=%d, occ='%s') vs \
                           '%s %s' (occ=%d, occ='%s')\n"
                          i fn1 sn1 occ1 occupation1 fn2 sn2 occ2 occupation2)
                    else if
                      birth1 <> birth2 || bplace1 <> bplace2 || death1 <> death2
                      || dplace1 <> dplace2
                    then (
                      incr person_diffs;
                      if !person_diffs <= 10 then
                        Printf.eprintf
                          "  Mismatch dates/places person %d (%s %s)\n" i fn1
                          sn1)
                    else if par1 <> par2 || not (equal_ifams fams1 fams2) then (
                      incr person_diffs;
                      if !person_diffs <= 10 then
                        Printf.eprintf
                          "  Mismatch lineage/unions person %d (%s %s)\n" i fn1
                          sn1)
                    else if consang1 <> consang2 then (
                      incr person_diffs;
                      if !person_diffs <= 10 then
                        Printf.eprintf
                          "  Mismatch consang person %d (%s %s): %s vs %s\n" i
                          fn1 sn1
                          (string_of_float (Adef.float_of_fix consang1))
                          (string_of_float (Adef.float_of_fix consang2)))
                    else if notes1 <> notes2 then (
                      incr person_diffs;
                      if !person_diffs <= 10 then
                        Printf.eprintf "  Mismatch notes person %d (%s %s)\n" i
                          fn1 sn1)
                    else if
                      (not (equal_title_lists base1 base2 titles1 titles2))
                      || (not (equal_string_lists base1 base2 fna1 fna2))
                      || not (equal_string_lists base1 base2 sna1 sna2)
                    then (
                      incr person_diffs;
                      if !person_diffs <= 10 then
                        Printf.eprintf
                          "  Mismatch titles/aliases person %d (%s %s)\n" i fn1
                          sn1)
                    else if
                      not (equal_pevent_lists base1 base2 pevents1 pevents2)
                    then (
                      incr person_diffs;
                      if !person_diffs <= 10 then
                        Printf.eprintf "  Mismatch pevents person %d (%s %s)\n"
                          i fn1 sn1)
                    else if acc1 <> acc2 then
                      if
                        allow_access_promotions && acc1 = Def.IfTitles
                        && acc2 = Def.Public
                      then incr whitelisted_promotions
                      else (
                        incr person_diffs;
                        if !person_diffs <= 10 then
                          Printf.eprintf
                            "  Mismatch access person %d (%s %s): %s vs %s\n" i
                            fn1 sn1
                            (Base_dump.string_of_access acc1)
                            (Base_dump.string_of_access acc2))
                  done);
              (* Phase 2: Families, couples, descends, and strings comparison *)
              let family_diffs = ref 0 in
              Gwdb.load_families_array base1;
              Gwdb.load_families_array base2;
              Gwdb.load_couples_array base1;
              Gwdb.load_couples_array base2;
              Gwdb.load_descends_array base1;
              Gwdb.load_descends_array base2;
              Gwdb.load_strings_array base1;
              Gwdb.load_strings_array base2;
              Fun.protect
                ~finally:(fun () ->
                  Gwdb.clear_families_array base1;
                  Gwdb.clear_families_array base2;
                  Gwdb.clear_couples_array base1;
                  Gwdb.clear_couples_array base2;
                  Gwdb.clear_descends_array base1;
                  Gwdb.clear_descends_array base2;
                  Gwdb.clear_strings_array base1;
                  Gwdb.clear_strings_array base2)
                (fun () ->
                  for i = 0 to nf1 - 1 do
                    let ifam = Gwdb.ifam_of_int i in
                    let f1 = Gwdb.foi base1 ifam in
                    let f2 = Gwdb.foi base2 ifam in
                    let fath1 = Gwdb.get_father f1 in
                    let fath2 = Gwdb.get_father f2 in
                    let moth1 = Gwdb.get_mother f1 in
                    let moth2 = Gwdb.get_mother f2 in
                    let ch1 = Gwdb.get_children f1 in
                    let ch2 = Gwdb.get_children f2 in
                    let mar1 = Gwdb.get_marriage f1 in
                    let mar2 = Gwdb.get_marriage f2 in
                    let mar_place1 =
                      Gwdb.sou base1 (Gwdb.get_marriage_place f1)
                    in
                    let mar_place2 =
                      Gwdb.sou base2 (Gwdb.get_marriage_place f2)
                    in
                    let rel1 = Gwdb.get_relation f1 in
                    let rel2 = Gwdb.get_relation f2 in
                    let div1 = Gwdb.get_divorce f1 in
                    let div2 = Gwdb.get_divorce f2 in
                    let comment1 = Gwdb.sou base1 (Gwdb.get_comment f1) in
                    let comment2 = Gwdb.sou base2 (Gwdb.get_comment f2) in
                    let fevents1 = Gwdb.get_fevents f1 in
                    let fevents2 = Gwdb.get_fevents f2 in
                    if fath1 <> fath2 || moth1 <> moth2 then (
                      incr family_diffs;
                      if !family_diffs <= 10 then
                        Printf.eprintf "  Mismatch parents family %d\n" i)
                    else if not (equal_ipers ch1 ch2) then (
                      incr family_diffs;
                      if !family_diffs <= 10 then
                        Printf.eprintf
                          "  Mismatch children family %d: count %d vs %d\n" i
                          (Array.length ch1) (Array.length ch2))
                    else if
                      mar1 <> mar2 || mar_place1 <> mar_place2 || rel1 <> rel2
                      || div1 <> div2
                    then (
                      incr family_diffs;
                      if !family_diffs <= 10 then
                        Printf.eprintf
                          "  Mismatch marriage/relation family %d\n" i)
                    else if comment1 <> comment2 then (
                      incr family_diffs;
                      if !family_diffs <= 10 then
                        Printf.eprintf "  Mismatch comment family %d\n" i)
                    else if
                      not (equal_fevent_lists base1 base2 fevents1 fevents2)
                    then (
                      incr family_diffs;
                      if !family_diffs <= 10 then
                        Printf.eprintf "  Mismatch fevents family %d\n" i)
                  done);
              if !whitelisted_promotions > 0 then
                Printf.printf
                  "  (Noted: %d whitelisted access promotions from IfTitles to \
                   Public)\n"
                  !whitelisted_promotions;
              let total_diffs = !person_diffs + !family_diffs in
              if total_diffs = 0 then (
                Printf.printf "Structural diff: databases are equivalent.\n";
                Equivalent)
              else (
                Printf.eprintf
                  "Structural diff failed: %d person differences, %d family \
                   differences found.\n"
                  !person_diffs !family_diffs;
                Content_mismatch
                  { person_diffs = !person_diffs; family_diffs = !family_diffs })))

  let compare_nldb bdir1 bdir2 =
    Io.with_base bdir1 (fun base1 ->
        Io.with_base bdir2 (fun base2 ->
            let nldb1 = Gwdb.read_nldb base1 in
            let nldb2 = Gwdb.read_nldb base2 in
            let normalize db =
              List.sort
                (fun (p1, _) (p2, _) ->
                  compare
                    (Base_dump.string_of_nldb_page p1)
                    (Base_dump.string_of_nldb_page p2))
                db
            in
            let norm1 = normalize nldb1 in
            let norm2 = normalize nldb2 in
            if norm1 = norm2 then Ok ()
            else
              let len1 = List.length norm1 in
              let len2 = List.length norm2 in
              Error
                (Printf.sprintf
                   "NLDB logical mismatch: base1 has %d entries, base2 has %d \
                    entries"
                   len1 len2)))
end

module Cli : sig
  val run : string array -> unit
end = struct
  type command =
    | Dump of { path : string }
    | Dump_stats of { path : string }
    | Dump_person of { path : string; iper : int }
    | Dump_family of { path : string; ifam : int }
    | Dump_patches of { path : string }
    | Dump_notes_links of { path : string }
    | Dump_keys of { path : string; max : int option }
    | Dump_search_index of { path : string }
    | Diff of { path1 : string; path2 : string; allow_access_promotions : bool }
    | Nldb_diff of { path1 : string; path2 : string }
    | Verify_access_diff of { path_gnt : string; path_new : string }

  let opt_arg argv idx default =
    if Array.length argv > idx then argv.(idx) else default

  let opt_int_arg argv idx default =
    if Array.length argv > idx then
      try int_of_string argv.(idx) with Failure _ -> default
    else default

  let print_usage prog =
    Printf.eprintf
      "Usage: %s <command> [options]\n\n\
       Commands:\n\
      \  dump <path>                              Dump complete database \
       structures and indexes\n\
      \  dump_stats <path>                        Dump database summary \
       statistics\n\
      \  dump_person <path> [iper]                Dump single person via \
       random-access seek (default iper=0)\n\
      \  dump_family <path> [ifam]                Dump single family via \
       random-access seek (default ifam=0)\n\
      \  dump_patches <path>                      Dump synchro and regular \
       patch files\n\
      \  dump_notes_links <path>                  Dump note links (NLDB)\n\
      \  dump_keys <path>                         Dump person dot-keys for all \
       named persons\n\
      \  dump_search_index <path>                 Dump search index files\n\
      \  diff <path1> <path2> [options]           Structurally compare two \
       databases\n\
      \    --allow-access-promotions              Whitelist IfTitles -> Public \
       promotions\n\
      \  nldb_diff <path1> <path2>                Logically compare note links \
       in NLDB\n\
      \  verify_access_diff <path_gnt> <path_new> Verify access rights \
       differences\n"
      prog

  let parse argv =
    if Array.length argv < 2 then Error "missing_args"
    else
      let cmd = argv.(1) in
      if cmd = "--help" || cmd = "-h" || cmd = "help" then Error "help"
      else if Array.length argv < 3 then Error "missing_path"
      else
        let path = argv.(2) in
        match cmd with
        | "dump" -> Ok (Dump { path })
        | "dump_stats" -> Ok (Dump_stats { path })
        | "dump_person" ->
            let iper = opt_int_arg argv 3 0 in
            Ok (Dump_person { path; iper })
        | "dump_family" ->
            let ifam = opt_int_arg argv 3 0 in
            Ok (Dump_family { path; ifam })
        | "dump_patches" -> Ok (Dump_patches { path })
        | "dump_notes_links" -> Ok (Dump_notes_links { path })
        | "dump_keys" ->
            let max =
              if Array.length argv > 3 then
                try Some (int_of_string argv.(3)) with _ -> None
              else None
            in
            Ok (Dump_keys { path; max })
        | "dump_search_index" -> Ok (Dump_search_index { path })
        | "diff" ->
            if Array.length argv < 4 then Error "missing_second_path"
            else
              let path2 = argv.(3) in
              let allow_access_promotions =
                Array.exists
                  (fun a ->
                    a = "--allow-access-promotions"
                    || a = "--allow-resync-promotions"
                    || a = "--whitelist-access-promotion")
                  argv
              in
              Ok (Diff { path1 = path; path2; allow_access_promotions })
        | "nldb_diff" ->
            if Array.length argv < 4 then Error "missing_second_path"
            else Ok (Nldb_diff { path1 = path; path2 = argv.(3) })
        | "verify_access_diff" ->
            if Array.length argv < 4 then Error "missing_second_path"
            else
              Ok (Verify_access_diff { path_gnt = path; path_new = argv.(3) })
        | other -> Error ("unknown_cmd:" ^ other)

  let dispatch = function
    | Dump { path } -> Base_dump.dump_all path
    | Dump_stats { path } -> Base_dump.dump_stats path
    | Dump_person { path; iper } -> (
        match Base_dump.dump_person path iper with
        | Ok () -> ()
        | Error err ->
            Printf.eprintf "Error: %s\n" err;
            exit 1)
    | Dump_family { path; ifam } -> (
        match Base_dump.dump_family path ifam with
        | Ok () -> ()
        | Error err ->
            Printf.eprintf "Error: %s\n" err;
            exit 1)
    | Dump_patches { path } -> Base_dump.dump_patches path
    | Dump_notes_links { path } -> Base_dump.dump_notes_links path
    | Dump_keys { path; max } -> Base_dump.dump_keys ?max path
    | Dump_search_index { path } -> Base_dump.dump_search_index path
    | Diff { path1; path2; allow_access_promotions } ->
        let res = Diff.compare_bases ~allow_access_promotions path1 path2 in
        if not (Diff.is_equivalent res) then exit 1
    | Nldb_diff { path1; path2 } -> (
        match Diff.compare_nldb path1 path2 with
        | Ok () ->
            Printf.printf "NLDB diff: note links are logically identical.\n"
        | Error err ->
            Printf.eprintf "NLDB diff failed: %s\n" err;
            exit 1)
    | Verify_access_diff { path_gnt; path_new } -> (
        match Base_dump.verify_access_diff path_gnt path_new with
        | Ok () -> ()
        | Error err ->
            Printf.eprintf "Verification failed: %s\n" err;
            exit 1)

  let run argv =
    match parse argv with
    | Error "help" ->
        print_usage argv.(0);
        exit 0
    | Error "missing_args" ->
        print_usage argv.(0);
        exit 1
    | Error "missing_path" ->
        Printf.eprintf "Error: Missing required database path.\n\n";
        print_usage argv.(0);
        exit 1
    | Error "missing_second_path" ->
        Printf.eprintf
          "Error: Missing second database path for diff/verification.\n\
           Usage: %s %s <path1> <path2>\n"
          argv.(0) argv.(1);
        exit 1
    | Error err when String.starts_with ~prefix:"unknown_cmd:" err ->
        let cmd = String.sub err 12 (String.length err - 12) in
        Printf.eprintf "Unknown command: %s\n\n" cmd;
        print_usage argv.(0);
        exit 1
    | Error err ->
        Printf.eprintf "Error: %s\n" err;
        exit 1
    | Ok cmd -> dispatch cmd
end
