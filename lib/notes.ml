(* Copyright (c) 1998-2007 INRIA *)

open Config
open Util
module StrSet = Mutil.StrSet
module Driver = Geneweb_db.Driver
module Gutil = Geneweb_db.Gutil
module Sosa = Geneweb_sosa

let src = Logs.Src.create ~doc:"Notes" "NOTS"

module Log = (val Logs.src_log src : Logs.LOG)

(* notes_links may reference a person or a family that is not in the base:
   links recorded through patches that are no longer readable, or a base
   recompiled while keeping an older notes_links. Dereferencing them raises
   "access ... out of bounds", so such pages are dropped and reported. *)
let page_exists base pg =
  match pg with
  | Def.NLDB.PgInd ip -> Driver.iper_exists base ip
  | Def.NLDB.PgFam ifam -> Driver.ifam_exists base ifam
  | Def.NLDB.PgNotes | Def.NLDB.PgMisc _ | Def.NLDB.PgWizard _ -> true

let existing_pages base db =
  let db, missing = List.partition (fun (pg, _) -> page_exists base pg) db in
  (match missing with
  | [] -> ()
  | _ :: _ ->
      Log.warn (fun k ->
          k
            "notes_links: %d linked page(s) refer to a person or family absent \
             from the base (ignored); rebuild notes_links"
            (List.length missing)));
  db

let file_path conf base fname =
  String.concat Filename.dir_sep
    [ GWPARAM.bpath conf.bname; Driver.base_notes_dir base; fname ^ ".txt" ]

let path_of_fnotes fnotes =
  match NotesLinks.check_file_name fnotes with
  | Some (dl, f) -> List.fold_right Filename.concat dl f
  | None -> ""

let read_notes base fnotes =
  let fnotes = path_of_fnotes fnotes in
  let s = Driver.base_notes_read base fnotes in
  Wiki.split_title_and_text s

let merge_possible_aliases conf db =
  let aliases = Wiki.notes_aliases conf in
  let db =
    List.map
      (fun (pg, (sl, il)) ->
        let pg =
          match pg with
          | Def.NLDB.PgMisc f -> Def.NLDB.PgMisc (Wiki.map_notes aliases f)
          | x -> x
        in
        let sl = List.map (Wiki.map_notes aliases) sl in
        (pg, (sl, il)))
      db
  in
  let db = List.sort (fun (pg1, _) (pg2, _) -> compare pg1 pg2) db in
  List.fold_left
    (fun list (pg, (sl, il)) ->
      let sl, _il1, list =
        let list1, list2 =
          match list with
          | ((pg1, _) as x) :: l -> if pg = pg1 then ([ x ], l) else ([], list)
          | [] -> ([], list)
        in
        match list1 with
        | [ (_, (sl1, il1)) ] ->
            let sl =
              List.fold_left
                (fun sl s -> if List.mem s sl then sl else s :: sl)
                sl sl1
            in
            let il =
              List.fold_left
                (fun il i -> if List.mem i il then il else i :: il)
                il il1
            in
            (sl, il, list2)
        | _ -> (sl, il, list)
      in
      (pg, (sl, il)) :: list)
    [] db

let notes_links_db conf base eliminate_unlinked =
  let db = Driver.read_nldb base |> existing_pages base in
  let db = merge_possible_aliases conf db in
  let db2 =
    List.fold_left
      (fun db2 (pg, (sl, _il)) ->
        let record_it =
          let open Def.NLDB in
          match pg with
          | PgInd ip -> pget conf base ip |> authorized_age conf base
          | PgFam ifam ->
              Driver.(
                foi base ifam |> get_father |> pget conf base
                |> authorized_age conf base)
          | PgNotes | PgMisc _ | PgWizard _ -> true
        in
        if record_it then
          List.fold_left
            (fun db2 s ->
              try
                let list = List.assoc s db2 in
                (s, pg :: list) :: List.remove_assoc s db2
              with Not_found -> (s, [ pg ]) :: db2)
            db2 sl
        else db2)
      [] db
  in
  (* some kind of basic gc... *)
  let misc = Hashtbl.create 1 in
  let set =
    List.fold_left
      (fun set (pg, (sl, _il)) ->
        let open Def.NLDB in
        match pg with
        | PgInd _ | PgFam _ | PgNotes | PgWizard _ ->
            List.fold_left (fun set s -> StrSet.add s set) set sl
        | PgMisc s ->
            Hashtbl.add misc s sl;
            set)
      StrSet.empty db
  in
  let mark = Hashtbl.create 1 in
  (let rec loop = function
     | s :: sl ->
         if Hashtbl.mem mark s then loop sl
         else (
           Hashtbl.add mark s ();
           let sl1 = try Hashtbl.find misc s with Not_found -> [] in
           loop (List.rev_append sl1 sl))
     | [] -> ()
   in
   loop (StrSet.elements set));
  let is_referenced s = Hashtbl.mem mark s in
  let db2 =
    if eliminate_unlinked then
      List.fold_right
        (fun (s, list) db2 -> if is_referenced s then (s, list) :: db2 else db2)
        db2 []
    else db2
  in
  List.sort
    (fun (s1, _) (s2, _) ->
      Gutil.alphabetic_order (Name.lower s1) (Name.lower s2))
    db2

let image_url_from_path conf path =
  if path = "" then ""
  else if
    String.starts_with ~prefix:"http://" path
    || String.starts_with ~prefix:"https://" path
  then path
  else
    let prefix = (Util.commd conf :> string) in
    let album = "albums/" in
    if String.starts_with ~prefix:album path then
      let n = String.length album in
      prefix ^ "m=IMA&s=" ^ String.sub path n (String.length path - n)
    else prefix ^ "m=DOC&s=" ^ path

let json_extract_img conf s =
  let extract l =
    List.fold_left
      (fun state e ->
        match (state, e) with
        | (None, img), ("path", `String s) -> (Some s, img)
        | (path, None), ("img", `String s) -> (path, Some s)
        | (path, None), ("images", `List images) ->
            (* Extract the first image if available *)
            let img =
              match images with
              | `Assoc img_obj :: _ -> (
                  try
                    match List.assoc "img" img_obj with
                    | `String s -> Some s
                    | _ -> None
                  with Not_found -> None)
              | _ -> None
            in
            (path, img)
        | state, _ -> state)
      (None, None) l
  in
  let json = try Yojson.Basic.from_string s with _ -> `Null in
  let _, img = match json with `Assoc l -> extract l | _ -> (None, None) in
  match img with
  | Some img -> (image_url_from_path conf img, img)
  | None -> ("", "")

let extract_pnoc json =
  let fn =
    try
      json
      |> Yojson.Basic.Util.member "fn"
      |> Yojson.Basic.Util.to_string_option |> Option.value ~default:""
    with _ -> ""
  in
  let sn =
    try
      json
      |> Yojson.Basic.Util.member "sn"
      |> Yojson.Basic.Util.to_string_option |> Option.value ~default:""
    with _ -> ""
  in
  let oc =
    try
      match json |> Yojson.Basic.Util.member "oc" with
      | `String oc_str -> ( try int_of_string oc_str with _ -> 0)
      | `Int oc_int -> oc_int
      | _ -> 0
    with _ -> 0
  in
  (fn, sn, oc)

let mark_pnocs_validity base s =
  let mark_one e =
    match e with
    | `Assoc l ->
        let t =
          try match List.assoc "t" l with `String s -> s | _ -> ""
          with Not_found -> ""
        in
        if t = "" || t = "p" then
          let fn, sn, oc = extract_pnoc (`Assoc l) in
          if fn = "" || sn = "" then `Assoc l
          else
            let ok =
              Driver.person_of_key base (Name.lower fn) (Name.lower sn) oc
              <> None
            in
            `Assoc (l @ [ ("valid", `Bool ok) ])
        else `Assoc l
    | other -> other
  in
  let walk_image_fields l =
    List.map
      (function
        | "map", `List lmap -> ("map", `List (List.map mark_one lmap))
        | other -> other)
      l
  in
  let walk_top_fields l =
    List.map
      (function
        | "map", `List lmap -> ("map", `List (List.map mark_one lmap))
        | "images", `List imgs ->
            ( "images",
              `List
                (List.map
                   (function
                     | `Assoc img_l -> `Assoc (walk_image_fields img_l)
                     | other -> other)
                   imgs) )
        | other -> other)
      l
  in
  let json = try Yojson.Basic.from_string s with _ -> `Assoc [] in
  let json =
    match json with `Assoc l -> `Assoc (walk_top_fields l) | _ -> `Assoc []
  in
  Yojson.Basic.to_string json

let safe_gallery conf base s =
  let html s =
    let s =
      let wi =
        {
          Wiki.wi_mode = "NOTES";
          Wiki.wi_file_path = file_path conf base;
          Wiki.wi_person_exists = person_exists conf base;
          Wiki.wi_mark_if_not_public = mark_if_not_public conf base;
          Wiki.wi_always_show_link = conf.wizard || conf.friend;
        }
      in
      Wiki.syntax_links conf wi s
    in
    Util.string_with_macros conf [] s
  in
  let safe_map e =
    match e with
    | `Assoc l ->
        `Assoc
          (List.map
             (function
               | key, `String s when key = "alt" -> (key, `String (html s))
               | e -> e)
             l)
    | _ -> `Assoc []
  in
  let safe_json l =
    List.map
      (function
        | key, `String s when key = "title" -> (key, `String (html s))
        | key, `String s when key = "chronicle" -> (key, `String (html s))
        | key, `String s when key = "desc" -> (key, `String (html s))
        | "map", `List lmap -> ("map", `List (List.map safe_map lmap))
        | "images", `List images_l ->
            ( "images",
              `List
                (List.map
                   (function
                     | `Assoc img_l ->
                         `Assoc
                           (List.map
                              (function
                                | "map", `List lmap ->
                                    ("map", `List (List.map safe_map lmap))
                                | "img", `String s -> ("img", `String s)
                                | "desc", `String s -> ("desc", `String (html s))
                                | e -> e)
                              img_l)
                     | e -> e)
                   images_l) )
        | e -> e)
      l
  in
  let json = try Yojson.Basic.from_string s with _ -> `Assoc [] in
  let json =
    match json with `Assoc l -> `Assoc (safe_json l) | _ -> `Assoc []
  in
  Yojson.Basic.to_string json

type cache_linked_pages_t = (Def.NLDB.key, int) Hashtbl.t

let cache_linked_pages_name = "cache_linked_pages"

let get_linked_pages_fname conf =
  Filename.concat (GWPARAM.bpath conf.bname) cache_linked_pages_name

let read_cache_linked_pages conf =
  let fname = get_linked_pages_fname conf in
  match try Some (Secure.open_in_bin fname) with Sys_error _ -> None with
  | Some ic ->
      Fun.protect
        ~finally:(fun () -> close_in_noerr ic)
        (fun () -> Some (input_value ic : cache_linked_pages_t))
  | None ->
      Log.warn (fun k -> k "%s not found: run update_nldb" fname);
      None

let save_cache_linked_pages bpath (ht : cache_linked_pages_t) =
  let fname = Filename.concat bpath cache_linked_pages_name in
  let tmp = fname ^ ".tmp" in
  let oc = open_out_bin tmp in
  Fun.protect
    ~finally:(fun () -> close_out_noerr oc)
    (fun () ->
      output_value oc ht;
      close_out oc);
  Sys.rename tmp fname

let write_cache_linked_pages conf ht =
  try save_cache_linked_pages (GWPARAM.bpath conf.bname) ht
  with Sys_error e ->
    Log.warn (fun k -> k "%s not updated: %s" cache_linked_pages_name e)

let adjust_cache_linked_pages conf ~removed ~added =
  if removed <> [] || added <> [] then
    match read_cache_linked_pages conf with
    | None -> ()
    | Some ht ->
        List.iter
          (fun key ->
            match Hashtbl.find_opt ht key with
            | Some 1 -> Hashtbl.remove ht key
            | Some n -> Hashtbl.replace ht key (n - 1)
            | None -> ())
          removed;
        List.iter
          (fun key ->
            let n = try Hashtbl.find ht key with Not_found -> 0 in
            Hashtbl.replace ht key (n + 1))
          added;
        write_cache_linked_pages conf ht

let links_of_text s =
  let list_nt, list_ind =
    NotesLinks.fold_links
      (fun ~pos link (list_nt, list_ind) ->
        match link with
        | NotesLinks.WLpage (_, _, lfname, _, _) ->
            let list_nt =
              if List.mem lfname list_nt then list_nt else lfname :: list_nt
            in
            (list_nt, list_ind)
        | NotesLinks.WLperson (_, key, _, txt, fam_marker) ->
            let link =
              {
                Def.NLDB.lnTxt = txt;
                Def.NLDB.lnPos = pos;
                Def.NLDB.lnFamMarker = fam_marker;
              }
            in
            (list_nt, (key, link) :: list_ind)
        | NotesLinks.WLwizard _ | NotesLinks.WLimage _ | NotesLinks.WLnone _ ->
            (list_nt, list_ind))
      ([], []) s
  in
  (* a URL with p=fn&n=sn designates the person as a [[fn/sn]] link does;
     it has no anchor in the page *)
  NotesLinks.fold_person_urls
    (fun ~start:_ ~stop:_ key ((list_nt, list_ind) as acc) ->
      if List.mem_assoc key list_ind then acc
      else
        let link = { Def.NLDB.lnTxt = None; lnPos = 0; lnFamMarker = None } in
        (list_nt, (key, link) :: list_ind))
    (list_nt, list_ind) s

(* During a rename, the nldb is read once, updated in memory by every page
   rewritten, and written once at the end, with the cache of linked pages. *)
type links_batch = {
  mutable nldb : (Driver.iper, Driver.ifam) Def.NLDB.t;
  mutable removed : Def.NLDB.key list;
  mutable added : Def.NLDB.key list;
}

let update_notes_links_db_gen batch conf base fnotes s =
  let list_nt, list_ind = links_of_text s in
  let keys l = List.sort_uniq compare (List.map fst l) in
  let old_entry =
    match batch with
    | None -> NotesLinks.update_db base fnotes (list_nt, list_ind)
    | Some b ->
        let old_entry = List.assoc_opt fnotes b.nldb in
        b.nldb <- NotesLinks.add_in_db b.nldb fnotes (list_nt, list_ind);
        old_entry
  in
  let old_keys =
    match old_entry with Some (_, old_ind) -> keys old_ind | None -> []
  in
  let new_keys = keys list_ind in
  let removed = List.filter (fun k -> not (List.mem k new_keys)) old_keys in
  let added = List.filter (fun k -> not (List.mem k old_keys)) new_keys in
  match batch with
  | None -> adjust_cache_linked_pages conf ~removed ~added
  | Some b ->
      b.removed <- List.rev_append removed b.removed;
      b.added <- List.rev_append added b.added

let update_notes_links_db conf base fnotes s =
  update_notes_links_db_gen None conf base fnotes s

let notes_bearing_text_of_person base (p : _ Def.gen_person) =
  let sl =
    [
      p.notes;
      p.occupation;
      p.birth_note;
      p.birth_src;
      p.baptism_note;
      p.baptism_src;
      p.death_note;
      p.death_src;
      p.burial_note;
      p.burial_src;
      p.psources;
    ]
  in
  let sl =
    let rec loop l accu =
      match l with
      | [] -> accu
      | evt :: l ->
          let accu =
            Array.fold_left
              (fun accu (_, _, wnote) -> wnote :: accu)
              accu evt.Def.epers_witnesses
          in
          loop l (evt.Def.epers_note :: evt.Def.epers_src :: accu)
    in
    loop p.pevents sl
  in
  String.concat " " (List.map (Driver.sou base) sl)

let notes_bearing_text_of_family base (f : _ Def.gen_family) =
  let sl = [ f.marriage_note; f.marriage_src; f.comment; f.fsources ] in
  let sl =
    let rec loop l accu =
      match l with
      | [] -> accu
      | evt :: l ->
          let accu =
            Array.fold_left
              (fun accu (_, _, wnote) -> wnote :: accu)
              accu evt.Def.efam_witnesses
          in
          loop l (evt.Def.efam_note :: evt.Def.efam_src :: accu)
    in
    loop f.fevents sl
  in
  String.concat " " (List.map (Driver.sou base) sl)

let has_links s = Mutil.contains s "[[" || Mutil.contains s "p="

let update_notes_links_person_gen batch ?old_text conf base
    (p : _ Def.gen_person) =
  let s = notes_bearing_text_of_person base p in
  match old_text with
  | Some t when links_of_text t = links_of_text s -> ()
  | Some _ | None ->
      update_notes_links_db_gen batch conf base (Def.NLDB.PgInd p.Def.key_index)
        s

let update_notes_links_person ?old_text conf base p =
  update_notes_links_person_gen None ?old_text conf base p

let update_notes_links_family_gen batch ?old_text conf base
    (f : _ Def.gen_family) =
  let s = notes_bearing_text_of_family base f in
  match old_text with
  | Some t when links_of_text t = links_of_text s -> ()
  | Some _ | None ->
      update_notes_links_db_gen batch conf base (Def.NLDB.PgFam f.Def.fam_index)
        s

let update_notes_links_family ?old_text conf base f =
  update_notes_links_family_gen None ?old_text conf base f

let rebuild_links_db ?(progress = fun _ _ -> ()) base bpath =
  let say fmt = Console.detail fmt in
  let db = ref [] in
  let linked = Hashtbl.create 1024 in
  let add_page pg ((list_nt, list_ind) as links) =
    if list_nt <> [] || list_ind <> [] then (
      (* each page is visited once: consing spares the List.remove_assoc of
         NotesLinks.add_in_db, quadratic over a whole base *)
      db := (pg, links) :: !db;
      List.iter
        (fun key ->
          let n = Option.value ~default:0 (Hashtbl.find_opt linked key) in
          Hashtbl.replace linked key (n + 1))
        (List.sort_uniq compare (List.map fst list_ind)))
  in
  let is_note_file f =
    f <> "" && f.[0] <> '.' && f.[String.length f - 1] <> '~'
  in
  Driver.load_strings_array base;
  say "--- database notes\n%!";
  add_page Def.NLDB.PgNotes (links_of_text (Driver.base_notes_read base ""));
  say "--- wizard notes\n%!";
  let wdir = Filename.concat bpath (Driver.base_wiznotes_dir base) in
  (match Sys.readdir wdir with
  | exception Sys_error _ -> ()
  | files ->
      Array.iter
        (fun file ->
          if is_note_file file && Filename.check_suffix file ".txt" then
            let wizid = Filename.chop_suffix file ".txt" in
            match links_of_text (Driver.base_wiznotes_read base wizid) with
            | [], [] -> ()
            | links ->
                say "%s... %!" wizid;
                add_page (Def.NLDB.PgWizard wizid) links)
        files;
      say "\n%!");
  say "--- misc notes\n%!";
  let ndir = Filename.concat bpath (Driver.base_notes_dir base) in
  let join name f =
    if name = "" then f
    else Printf.sprintf "%s%c%s" name NotesLinks.char_dir_sep f
  in
  let rec scan_dir dir name =
    match Sys.readdir (Filename.concat ndir dir) with
    | exception Sys_error _ ->
        Console.warning "error while reading misc notes %s" name
    | files ->
        Array.iter
          (fun file ->
            if not (is_note_file file) then ()
            else if Filename.check_suffix file ".txt" then (
              let f = Filename.chop_suffix file ".txt" in
              let fnotes = join name f in
              if NotesLinks.file_name fnotes <> Some fnotes then
                Console.warning "misc note %s skipped: invalid name" fnotes
              else
                match
                  links_of_text
                    (Driver.base_notes_read base (Filename.concat dir f))
                with
                | [], [] -> ()
                | links ->
                    say "%s...\n%!" fnotes;
                    add_page (Def.NLDB.PgMisc fnotes) links)
            else
              let sub = Filename.concat dir file in
              if Sys.is_directory (Filename.concat ndir sub) then
                scan_dir sub (join name file))
          files
  in
  scan_dir "" "";
  let nb_persons = Driver.nb_of_persons base in
  let total = nb_persons + Driver.nb_of_families base in
  let scan title start page text coll =
    say "--- %s\n%!" title;
    Geneweb_db.Collection.iteri
      (fun i x ->
        progress (start + i) total;
        add_page (page x) (links_of_text (text x)))
      coll
  in
  scan "individual notes" 0
    (fun p -> Def.NLDB.PgInd (Driver.get_iper p))
    (fun p -> notes_bearing_text_of_person base (Driver.gen_person_of_person p))
    (Driver.persons base);
  scan "families notes" nb_persons
    (fun f -> Def.NLDB.PgFam (Driver.get_ifam f))
    (fun f -> notes_bearing_text_of_family base (Driver.gen_family_of_family f))
    (Driver.families base);
  Driver.write_nldb base !db;
  save_cache_linked_pages bpath linked

let commit_notes_gen batch conf base fnotes s =
  let pg = if fnotes = "" then Def.NLDB.PgNotes else Def.NLDB.PgMisc fnotes in
  let fname = path_of_fnotes fnotes in
  let fpath =
    String.concat Filename.dir_sep
      [ GWPARAM.bpath conf.bname; Driver.base_notes_dir base; fname ]
  in
  Filesystem.create_dir ~parent:true (Filename.dirname fpath);
  (try Driver.commit_notes base fname s
   with Sys_error m ->
     Hutil.incorrect_request conf ~comment:("explication todo: " ^ m));
  if batch = None then Util.record_nonce conf;
  History.record conf base (Def.U_Notes (p_getint conf.env "v", fnotes)) "mn";
  update_notes_links_db_gen batch conf base pg s

let commit_notes conf base fnotes s = commit_notes_gen None conf base fnotes s

let commit_wiznotes batch conf base fnotes s =
  let pg = Def.NLDB.PgWizard fnotes in
  let fname = path_of_fnotes fnotes in
  let fpath =
    List.fold_left Filename.concat (GWPARAM.bpath conf.bname)
      [ Driver.base_wiznotes_dir base; fname ]
  in
  Filesystem.create_dir ~parent:true (Filename.dirname fpath);
  Driver.commit_wiznotes base fname s;
  if batch = None then Util.record_nonce conf;
  History.record conf base (Def.U_Notes (p_getint conf.env "v", fnotes)) "mn";
  update_notes_links_db_gen batch conf base pg s

(* Matching person names in note texts.
   A name is compared word by word through Name.lower (case, accent and
   hyphen insensitive). Words are maximal runs of ASCII letters/digits and
   non-ASCII bytes (so "d’Antoine" is one word, as for Name.lower). *)

let name_words s =
  String.split_on_char ' ' (Name.lower s)
  |> List.concat_map (String.split_on_char '.')
  |> List.filter (fun w -> w <> "")

let text_words text =
  let len = String.length text in
  let is_word_byte c =
    match c with
    | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' -> true
    | _ -> Char.code c >= 0x80
  in
  let rec loop acc i =
    if i >= len then Array.of_list (List.rev acc)
    else if is_word_byte text.[i] then (
      let j = ref i in
      while !j < len && is_word_byte text.[!j] do
        incr j
      done;
      loop ((i, !j) :: acc) !j)
    else loop acc (i + 1)
  in
  loop [] 0

(* a code point is an uppercase letter if uppercasing leaves it unchanged
   while Name.lower changes it into a non-empty string *)
let has_upper s =
  let rec loop i =
    i < String.length s
    &&
    let j = Utf8.next s i in
    let c = String.sub s i (j - i) in
    let l = Name.lower c in
    (Utf8.uppercase c = c && l <> "" && l <> c) || loop j
  in
  loop 0

(* [match_name text words i ow] matches the name words [ow] starting at word
   [i]. The words may only be separated by spaces, '-', '\'' or '.', and the
   match may not be glued by '-' or '\'' to a neighbouring word ("Jean" is not
   found in "Jean-Pierre", nor "Martin" in "Saint-Martin"). Returns the
   number of words and the byte range of the match. *)
let match_name text words i ow =
  let nw = Array.length words in
  let cnt = List.length ow in
  let sep k =
    String.sub text (snd words.(k)) (fst words.(k + 1) - snd words.(k))
  in
  let glued k = String.for_all (fun c -> c = '-' || c = '\'') (sep k) in
  let inner_ok k =
    String.for_all (fun c -> c = ' ' || c = '-' || c = '\'' || c = '.') (sep k)
  in
  let rec inner k = k >= i + cnt - 1 || (inner_ok k && inner (k + 1)) in
  if cnt = 0 || i + cnt > nw || not (inner i) then None
  else if i > 0 && glued (i - 1) then None
  else if i + cnt < nw && glued (i + cnt - 1) then None
  else
    let a = fst words.(i) and b = snd words.(i + cnt - 1) in
    if name_words (String.sub text a (b - a)) = ow then Some (cnt, a, b)
    else None

let rename_in_text (ofn, osn, _) (nfn, nsn, _) text =
  let parts =
    List.filter_map
      (fun (o, n) ->
        let ow = name_words o in
        if ow = [] || ow = name_words n then None else Some (ow, n))
      [ (ofn, nfn); (osn, nsn) ]
    (* longest first: "Jean Pierre" before "Pierre" *)
    |> List.stable_sort (fun (a, _) (b, _) ->
        compare (List.length b) (List.length a))
  in
  if parts = [] || not (String.is_valid_utf_8 text) then text
  else
    let bare =
      let t = name_words text in
      t = name_words (ofn ^ " " ^ osn)
      || t = name_words (osn ^ " " ^ ofn)
      || t = name_words ofn
      || t = name_words osn
    in
    let words = text_words text in
    let nw = Array.length words in
    let try_part i (ow, n) =
      match match_name text words i ow with
      | Some (cnt, a, b) ->
          let span = String.sub text a (b - a) in
          if bare || has_upper span then
            let caps = String.length span > 1 && Utf8.uppercase span = span in
            Some (cnt, a, b, if caps then Utf8.uppercase n else n)
          else None
      | None -> None
    in
    let len = String.length text in
    let buf = Buffer.create (len + 16) in
    let rec loop pos i =
      if i >= nw then Buffer.add_substring buf text pos (len - pos)
      else
        match List.find_map (try_part i) parts with
        | Some (cnt, a, b, repl) ->
            Buffer.add_substring buf text pos (a - pos);
            Buffer.add_string buf repl;
            loop b (i + cnt)
        | None -> loop pos (i + 1)
    in
    loop 0 0;
    Buffer.contents buf

let name_term fn sn =
  let fn = Name.lower fn and sn = Name.lower sn in
  if fn = "" || sn = "" then "" else Mutil.tr ' ' '?' (fn ^ " " ^ sn)

let old_name_remains (ofn, osn, _) (nfn, nsn, _) text =
  let f = name_words ofn and s = name_words osn in
  if f = [] || s = [] || (f = name_words nfn && s = name_words nsn) then false
  else
    let old_terms = [ name_term ofn osn; name_term osn ofn ] in
    let count terms t =
      NotesSearch.count_occurrences ~full_word:true false terms t
    in
    let p = NotesSearch.plain_text text in
    let n_old = count old_terms p in
    n_old > 0
    &&
    (* overlap is tested on the new name as text: in a term, '?' is a
       wildcard, and Name.lower has turned ' into a separator *)
    let overlapping =
      List.filter_map
        (fun (a, b) ->
          if count old_terms (a ^ " " ^ b) > 0 then Some (name_term a b)
          else None)
        [ (nfn, nsn); (nsn, nfn) ]
    in
    n_old > if overlapping = [] then 0 else count overlapping p

let _print_key label (fn, sn, oc) =
  Printf.eprintf "Key: %s: %s.%d %s\n" label fn oc sn

let lower_key (fn, sn, oc) = (Name.lower fn, Name.lower sn, oc)

let json_gallery_items_for_key conf s key =
  let json = try Yojson.Basic.from_string s with _ -> `Null in
  let lkey = lower_key key in
  let has_key ml =
    let l = match ml with `List l -> l | _ -> [] in
    List.exists
      (fun e -> Def.NLDB.equal_key (lower_key (extract_pnoc e)) lkey)
      l
  in
  let url f = image_url_from_path conf f in
  let str k l =
    try match List.assoc k l with `String v -> v | _ -> ""
    with Not_found -> ""
  in
  let process images =
    let _, r =
      List.fold_left
        (fun (i, acc) img ->
          let i = i + 1 in
          match img with
          | `Assoc il
            when has_key (try List.assoc "map" il with Not_found -> `Null) ->
              let f = str "img" il in
              (i, (i, url f, f, str "desc" il) :: acc)
          | _ -> (i, acc))
        (0, []) images
    in
    List.rev r
  in
  match json with
  | `Assoc l -> (
      match List.assoc_opt "images" l with
      | Some (`List imgs) -> process imgs
      | _ -> process [ `Assoc l ])
  | _ -> []

let replace_person person_json (old_fn, old_sn, _old_oc) (new_fn, new_sn, new_oc)
    =
  let old_name = Name.lower (old_fn ^ " " ^ old_sn) in
  `Assoc
    (List.map
       (function
         | "fn", _ -> ("fn", `String new_fn)
         | "sn", _ -> ("sn", `String new_sn)
         | "oc", _ -> ("oc", `String (string_of_int new_oc))
         | "alt", `String s when String.equal (Name.lower s) old_name ->
             ("alt", `String (new_fn ^ " " ^ new_sn))
         | key, value -> (key, value))
       (Yojson.Basic.Util.to_assoc person_json))

(* Processes the map to replace target person
   with new values if the condition is met *)
let update_map json oldk newk =
  let update_map_list lmap =
    List.map
      (fun person_json ->
        let current_person = extract_pnoc person_json |> lower_key in
        if current_person = lower_key oldk then
          replace_person person_json oldk newk
        else person_json)
      lmap
  in
  let odir, ndir =
    let dir (fn, sn, oc) = Image.key_dir_basename fn sn oc ^ "/" in
    (dir oldk, dir newk)
  in
  let update_img s =
    if String.starts_with ~prefix:odir s then
      ndir
      ^ String.sub s (String.length odir) (String.length s - String.length odir)
    else s
  in
  let update_fields l =
    List.map
      (function
        | "map", `List lmap -> ("map", `List (update_map_list lmap))
        | "img", `String s -> ("img", `String (update_img s))
        | "images", `List imgs ->
            ( "images",
              `List
                (List.map
                   (function
                     | `Assoc il ->
                         `Assoc
                           (List.map
                              (function
                                | "map", `List lmap ->
                                    ("map", `List (update_map_list lmap))
                                | "img", `String s ->
                                    ("img", `String (update_img s))
                                | e -> e)
                              il)
                     | e -> e)
                   imgs) )
        | field -> field)
      l
  in
  `Assoc (update_fields (Yojson.Basic.Util.to_assoc json))

let update_gallery s oldk newk =
  (* assumes the json part starts at the first { *)
  let title_part, json_part =
    try
      let json_start = String.index s '{' in
      let json_end = String.rindex s '}' in
      ( String.sub s 0 json_start,
        String.sub s json_start (json_end - json_start + 1) )
    with Not_found -> ("", "{}")
  in
  let json = Yojson.Basic.from_string json_part in
  match json with
  | `Assoc [] -> s
  | _ ->
      let updated_json = update_map json oldk newk in
      title_part ^ Yojson.Basic.pretty_to_string updated_json ^ "\n"

(* [rewrite_url_query newk query] sets the p, n and oc fields of the query
   string of a URL to the person [newk], keeping the separators, and the case
   of a name that does not change. *)
let rewrite_url_query (nfn, nsn, noc) query =
  let items = NotesLinks.split_query query in
  let has_oc = NotesLinks.query_field items "oc" <> None in
  let name k v sep f =
    match NotesLinks.query_field [ (sep, f) ] k with
    | Some o when Name.lower o = Name.lower v -> (sep, f)
    | Some _ | None -> (sep, k ^ "=" ^ (Mutil.encode v :> string))
  in
  let items =
    List.map
      (fun (sep, f) ->
        match String.index_opt f '=' with
        | Some e -> (
            match String.sub f 0 e with
            | "p" -> name "p" nfn sep f
            | "n" -> name "n" nsn sep f
            | "oc" -> (sep, "oc=" ^ string_of_int noc)
            | _ -> (sep, f))
        | None -> (sep, f))
      items
  in
  let items =
    if has_oc || noc = 0 then items
    else
      let sep =
        match List.find_opt (fun (sep, _) -> sep <> "") items with
        | Some (sep, _) -> sep
        | None -> "&"
      in
      List.rev ((sep, "oc=" ^ string_of_int noc) :: List.rev items)
  in
  String.concat "" (List.map (fun (sep, f) -> sep ^ f) items)

let rename_person_urls oldk newk s =
  let okey = lower_key oldk in
  let buf = Buffer.create (String.length s + 16) in
  let last =
    NotesLinks.fold_person_urls
      (fun ~start ~stop key pos ->
        if key <> okey then pos
        else (
          Buffer.add_substring buf s pos (start - pos);
          Buffer.add_string buf
            (rewrite_url_query newk (String.sub s start (stop - start)));
          stop))
      0 s
  in
  Buffer.add_substring buf s last (String.length s - last);
  Buffer.contents buf

let rewrite_key s oldk newk _file =
  let s =
    if Mutil.contains s "TYPE=gallery" || Mutil.contains s "TYPE=album" then
      update_gallery s oldk newk
    else s
  in
  let s = rename_person_urls oldk newk s in
  let slen = String.length s in
  let out = Buffer.create (slen + 64) in
  (* the text as displayed: links to the person by their new display text,
     other links by a two-byte break, so that a '?' of the search cannot join
     the words around them *)
  let prose = Buffer.create slen in
  let brk = "\000\000" in
  let rec rebuild i =
    if i < slen then
      match NotesLinks.misc_notes_link s i with
      | WLnone (j, _) ->
          Buffer.add_substring out s i (j - i);
          Buffer.add_substring prose s i (j - i);
          rebuild j
      | WLpage (j, _, _, _, _) | WLwizard (j, _, _) | WLimage (j, _, _, _) ->
          Buffer.add_substring out s i (j - i);
          Buffer.add_string prose brk;
          rebuild j
      | WLperson (j, k, name, text, fam_marker) ->
          if Def.NLDB.equal_key k oldk then (
            let fn, sn, oc = newk in
            let ofn, osn, _ = oldk in
            let path, shown =
              match name with
              | NotesLinks.Short (tfn, tsn) ->
                  let keep typed o n = if Name.lower n = o then typed else n in
                  let fn = keep tfn ofn fn and sn = keep tsn osn sn in
                  ( (if oc = 0 then Printf.sprintf "%s/%s" fn sn
                     else Printf.sprintf "%s/%s/%d" fn sn oc),
                    fn ^ " " ^ sn )
              | Explicit t ->
                  let t = rename_in_text oldk newk t in
                  (Printf.sprintf "%s/%s/%d/%s" fn sn oc t, t)
            in
            let fam_suffix =
              match fam_marker with
              | Some n -> "#" ^ string_of_int n
              | None -> ""
            in
            Buffer.add_string prose shown;
            Printf.bprintf out "[[%s%s]]%s" path
              (Option.fold ~none:"" ~some:(fun txt -> ";" ^ txt) text)
              fam_suffix)
          else (
            Buffer.add_substring out s i (j - i);
            Buffer.add_string prose brk);
          rebuild j
  in
  rebuild 0;
  (Buffer.contents out, old_name_remains oldk newk (Buffer.contents prose))

let replace_ind_key_in_str base is oldk newk p =
  let s = Driver.sou base is in
  let design = Gutil.designation base p in
  let s', remains = rewrite_key s oldk newk design in
  (Driver.insert_string base s', remains)

let update_ind_key_pgind batch conf base p oldk newk =
  let oldp = Driver.gen_person_of_person @@ Driver.poi base p in
  let remains = ref false in
  let replace is =
    let is, r = replace_ind_key_in_str base is oldk newk (Driver.poi base p) in
    if r then remains := true;
    is
  in
  let notes = replace oldp.notes in
  let occupation = replace oldp.occupation in
  let birth_note = replace oldp.birth_note in
  let birth_src = replace oldp.birth_src in
  let baptism_note = replace oldp.baptism_note in
  let baptism_src = replace oldp.baptism_src in
  let death_note = replace oldp.death_note in
  let death_src = replace oldp.death_src in
  let burial_note = replace oldp.burial_note in
  let burial_src = replace oldp.burial_src in
  let psources = replace oldp.psources in
  let pevents =
    List.map
      (fun (ev : _ Def.gen_pers_event) ->
        {
          ev with
          epers_note = replace ev.epers_note;
          epers_src = replace ev.epers_src;
          epers_witnesses =
            Array.map
              (fun (ip, wk, wnote) -> (ip, wk, replace wnote))
              ev.epers_witnesses;
        })
      oldp.pevents
  in
  let newp =
    {
      oldp with
      notes;
      occupation;
      birth_note;
      birth_src;
      baptism_note;
      baptism_src;
      death_note;
      death_src;
      burial_note;
      burial_src;
      psources;
      pevents;
    }
  in
  Driver.patch_person base p newp;
  update_notes_links_person_gen (Some batch) conf base newp;
  !remains

let update_ind_key_pgfam batch conf base f oldk newk =
  let oldf = Driver.gen_family_of_family @@ Driver.foi base f in
  let cpl = Driver.foi base f in
  let fath = Driver.poi base (Driver.get_father cpl) in
  let moth = Driver.poi base (Driver.get_mother cpl) in
  let _family =
    Gutil.designation base fath ^ " x " ^ Gutil.designation base moth
  in
  let remains = ref false in
  let replace is =
    let is, r = replace_ind_key_in_str base is oldk newk fath in
    if r then remains := true;
    is
  in
  let marriage_note = replace oldf.marriage_note in
  let marriage_src = replace oldf.marriage_src in
  let comment = replace oldf.comment in
  let fsources = replace oldf.fsources in
  let fevents =
    List.map
      (fun (ev : _ Def.gen_fam_event) ->
        {
          ev with
          efam_note = replace ev.efam_note;
          efam_src = replace ev.efam_src;
          efam_witnesses =
            Array.map
              (fun (ip, wk, wnote) -> (ip, wk, replace wnote))
              ev.efam_witnesses;
        })
      oldf.fevents
  in
  let newf =
    { oldf with marriage_note; marriage_src; comment; fsources; fevents }
  in
  Driver.patch_family base f newf;
  update_notes_links_family_gen (Some batch) conf base newf;
  !remains

let update_ind_key_pgmisc batch conf base f oldk newk =
  let fname = path_of_fnotes f in
  let oldn = Driver.base_notes_read base fname in
  let newn, remains = rewrite_key oldn oldk newk f in
  commit_notes_gen (Some batch) conf base f newn;
  remains

let update_ind_key_pgwiz batch conf base f oldk newk =
  let fname = path_of_fnotes f in
  let oldn = Driver.base_wiznotes_read base fname in
  let newn, remains = rewrite_key oldn oldk newk f in
  commit_wiznotes (Some batch) conf base f newn;
  remains

let update_ind_key conf base link_pages oldk newk =
  Printf.eprintf "updating %d note pages...\n%!" (List.length link_pages);
  let batch = { nldb = Driver.read_nldb base; removed = []; added = [] } in
  Fun.protect
    ~finally:(fun () ->
      if link_pages <> [] then (
        Driver.write_nldb base batch.nldb;
        adjust_cache_linked_pages conf ~removed:batch.removed ~added:batch.added))
    (fun () ->
      List.filter
        (fun pg ->
          match pg with
          | Def.NLDB.PgInd p -> update_ind_key_pgind batch conf base p oldk newk
          | PgFam f -> update_ind_key_pgfam batch conf base f oldk newk
          | PgNotes -> update_ind_key_pgmisc batch conf base "" oldk newk
          | PgMisc f -> update_ind_key_pgmisc batch conf base f oldk newk
          | PgWizard f -> update_ind_key_pgwiz batch conf base f oldk newk)
        link_pages)

let sosa_link s i =
  let len = String.length s in
  let rec digits k =
    if k < len && s.[k] >= '0' && s.[k] <= '9' then digits (k + 1) else k
  in
  let rec close e =
    if e + 1 >= len then None
    else if s.[e] = ']' && s.[e + 1] = ']' then Some e
    else close (e + 1)
  in
  if i + 4 < len && (i = 0 || s.[i - 1] <> '[') && String.sub s i 4 = "[[s:"
  then
    let k = digits (i + 4) in
    match close k with
    | Some e when k > i + 4 && (e = k || s.[k] = '/') ->
        let text =
          if e = k then None else Some (String.sub s (k + 1) (e - k - 1))
        in
        Some (String.sub s (i + 4) (k - i - 4), text, e + 2)
    | Some _ | None -> None
  else None

let expand_sosa_links conf base p s =
  if not (Mutil.contains s "[[s:") then s
  else
    let buf = Buffer.create (String.length s) in
    let rec loop i =
      if i < String.length s then
        match sosa_link s i with
        | Some (n, text, j) ->
            let sosa = Sosa.of_string n in
            let anc =
              if Sosa.eq sosa Sosa.zero then None
              else Util.p_of_sosa conf base sosa p
            in
            (match anc with
            | Some a when not (Util.is_hidden a) ->
                Printf.bprintf buf "[[%s/%s/%d%s]]"
                  (Driver.p_first_name base a)
                  (Driver.p_surname base a) (Driver.get_occ a)
                  (Option.fold ~none:"" ~some:(fun t -> "/" ^ t) text)
            | Some _ | None ->
                Buffer.add_string buf (Option.value ~default:("s" ^ n) text));
            loop j
        | None ->
            Buffer.add_char buf s.[i];
            loop (i + 1)
    in
    loop 0;
    Buffer.contents buf

let wiki_aux pp conf base env str =
  let s = Util.string_with_macros conf env str in
  let lines = pp (Wiki.html_of_tlsw conf s) in
  let wi =
    {
      Wiki.wi_mode = "NOTES";
      Wiki.wi_file_path = file_path conf base;
      Wiki.wi_person_exists = Util.person_exists conf base;
      Wiki.wi_mark_if_not_public = mark_if_not_public conf base;
      Wiki.wi_always_show_link = conf.wizard || conf.friend;
    }
  in
  String.concat "\n" lines |> Wiki.syntax_links conf wi |> Util.safe_html

let unwrap_paragraph lines =
  match lines with
  | "<p>" :: remain when not (List.mem "<p>" remain) -> (
      match List.rev remain with "</p>" :: r -> List.rev r | _ -> lines)
  | _ -> lines

let source conf base str = wiki_aux unwrap_paragraph conf base [] str
let note conf base env str = wiki_aux (fun x -> x) conf base env str

let person_note conf base p str =
  let env =
    [
      ('i', fun () -> Driver.Iper.to_string (Driver.get_iper p));
      ('k', fun () -> Image.default_image_filename "portraits" base p);
    ]
  in
  note conf base env str

let source_note_with_env conf base env str =
  wiki_aux unwrap_paragraph conf base env str

let wiki_of_source conf base ~always_show_link p s =
  let wi =
    {
      Wiki.wi_mode = "NOTES";
      Wiki.wi_file_path = file_path conf base;
      Wiki.wi_person_exists = Util.person_exists conf base;
      Wiki.wi_mark_if_not_public = Util.mark_if_not_public conf base;
      Wiki.wi_always_show_link = always_show_link;
    }
  in
  let env =
    [
      ( 'i',
        fun () ->
          Geneweb_db.Driver.Iper.to_string (Geneweb_db.Driver.get_iper p) );
      ('k', fun () -> Image.default_image_filename "portraits" base p);
    ]
  in
  Util.string_with_macros conf env (Wiki.syntax_links conf wi s)

let fold_linked_pages conf base db key type_filter transform =
  let record_it pg =
    match (pg, type_filter) with
    | Def.NLDB.PgMisc n, Some typ -> (
        let nenv = read_notes base n |> fst in
        try
          let t = List.assoc "TYPE" nenv in
          t = typ || (t = "album" && typ = "gallery")
        with Not_found -> false)
    | Def.NLDB.PgInd ip, None -> (
        authorized_age conf base (pget conf base ip)
        && match type_filter with Some "gallery" -> false | _ -> true)
    | Def.NLDB.PgFam ifam, None -> (
        authorized_age conf base
          (pget conf base (Driver.get_father @@ Driver.foi base ifam))
        && match type_filter with Some "gallery" -> false | _ -> true)
    | _, _ -> ( match type_filter with Some "gallery" -> false | _ -> true)
  in
  List.filter_map
    (fun (pg, (_, il)) ->
      match List.filter (fun (k, _) -> Def.NLDB.equal_key k key) il with
      | [] -> None
      | il -> Some (pg, il))
    db
  |> existing_pages base
  |> List.fold_left
       (fun acc (pg, il) ->
         if record_it pg then
           List.fold_left (fun acc (k, ind) -> transform pg k ind acc) acc il
         else acc)
       []
  |> List.sort_uniq compare

let links_to_ind conf base db key typ =
  fold_linked_pages conf base db key typ (fun pg _k _ind acc -> pg :: acc)

let on_person_saved conf base ~old_key ?old_text
    ~(pgl : unit -> (Driver.iper, Driver.ifam) Def.NLDB.page list) p =
  (* Must run first: if p links to itself, update_ind_key re-indexes the
     rewritten notes. *)
  update_notes_links_person ?old_text conf base p;
  if old_key <> Util.make_key base p then
    update_ind_key conf base (pgl ()) old_key
      (Driver.sou base p.first_name, Driver.sou base p.surname, p.occ)
  else []

let linked_pages_nbr conf base ip =
  let key =
    Util.make_key base (Driver.gen_person_of_person (Driver.poi base ip))
  in
  match read_cache_linked_pages conf with
  | None -> 0
  | Some ht -> ( try Hashtbl.find ht key with Not_found -> 0)

let linked_page_add conf pg nenv tag pos ?(suffix = "") v
    (str : Adef.safe_string) =
  let v =
    let v = String.trim v in
    let v =
      if String.starts_with ~prefix:"<li>" v then
        String.trim (String.sub v 4 (String.length v - 4))
      else v
    in
    if String.ends_with ~suffix:"</li>" v then
      String.trim (String.sub v 0 (String.length v - 5))
    else v
  in
  let a, b, c =
    match (String.index_opt v '{', String.index_opt v '}') with
    | Some i, Some j when i < j ->
        ( String.sub v 0 i,
          String.sub v (i + 1) (j - i - 1),
          String.sub v (j + 1) (String.length v - j - 1) )
    | _ -> ("", v, "")
  in

  let cgl =
    match p_getenv conf.env "cgl" with Some "on" -> true | _ -> false
  in
  let content =
    (if cgl then b
     else
       Printf.sprintf {|%s<a href="%sm=NOTES&f=%s#p_%d">%s</a>%s%s|} a
         (commd conf :> string)
         (Mutil.encode pg :> string)
         pos b c suffix)
    |> safe_html
  in
  let note =
    Option.value ~default:pg (List.assoc_opt "TITLE" nenv)
    |> NotesSearch.plain_text
  in
  let tip =
    Printf.sprintf
      (ftransl_nth conf "added by the note %s"
         (match tag with
         | "HEAD" -> 0
         | "SUBHEAD" -> 1
         | "OCCU" -> 2
         | "NOTE" -> 3
         | _ -> 4))
      ("<b>" ^ (escape_html note :> string) ^ "</b>")
    |> Utf8.capitalize_fst
  in
  let el, sep, content =
    if tag = "NOTE" then ("li", "", Utf8.capitalize_fst (content :> string))
    else ("span", ", ", (content :> string))
  in
  let item =
    Printf.sprintf
      {|<%s class="linked-page" title="" data-bs-toggle="tooltip"
        data-bs-html="true" data-bs-custom-class="linked-page-tip"
        data-bs-title="%s">%s</%s>|}
      el
      (escape_html tip :> string)
      content el
  in
  if (str :> string) = "" then Adef.safe item
  else Adef.safe ((str :> string) ^ sep ^ item)

let linked_page_text_family conf base ifam s (str : Adef.safe_string)
    (pg, (_, il)) : Adef.safe_string =
  match pg with
  | Def.NLDB.PgMisc pg -> (
      let fam = Driver.foi base ifam in
      let father_key =
        let p = Driver.poi base (Driver.get_father fam) in
        let fn = Name.lower (Driver.sou base (Driver.get_first_name p)) in
        let sn = Name.lower (Driver.sou base (Driver.get_surname p)) in
        (fn, sn, Driver.get_occ p)
      in
      let mother_key =
        let p = Driver.poi base (Driver.get_mother fam) in
        let fn = Name.lower (Driver.sou base (Driver.get_first_name p)) in
        let sn = Name.lower (Driver.sou base (Driver.get_surname p)) in
        (fn, sn, Driver.get_occ p)
      in
      let dominated_by_marker =
        let markers =
          List.filter_map (fun (_, ind) -> ind.Def.NLDB.lnFamMarker) il
        in
        List.sort_uniq compare markers
      in
      let matching_marker =
        List.find_opt
          (fun marker ->
            let dominated_keys =
              List.filter_map
                (fun (key, ind) ->
                  if ind.Def.NLDB.lnFamMarker = Some marker then Some key
                  else None)
                il
            in
            List.mem father_key dominated_keys
            && List.mem mother_key dominated_keys)
          dominated_by_marker
      in
      match matching_marker with
      | None -> str
      | Some marker -> (
          try
            let nenv, _ = read_notes base pg in
            let v = List.assoc s nenv in
            if v = "" then raise Not_found;
            let persons_with_marker =
              List.filter
                (fun (_, ind) -> ind.Def.NLDB.lnFamMarker = Some marker)
                il
            in
            let father_annot =
              List.find_map
                (fun (key, ind) ->
                  if key = father_key then ind.Def.NLDB.lnTxt else None)
                persons_with_marker
            in
            let mother_annot =
              List.find_map
                (fun (key, ind) ->
                  if key = mother_key then ind.Def.NLDB.lnTxt else None)
                persons_with_marker
            in
            let annot_suffix =
              match (father_annot, mother_annot) with
              | Some fa, Some ma when fa <> "" && ma <> "" ->
                  Printf.sprintf " (%s/%s)" fa ma
              | Some fa, _ when fa <> "" -> Printf.sprintf " (%s)" fa
              | _, Some ma when ma <> "" -> Printf.sprintf " (%s)" ma
              | _ -> ""
            in
            let lnPos =
              match persons_with_marker with
              | (_, ind) :: _ -> ind.Def.NLDB.lnPos
              | [] -> 0
            in
            linked_page_add conf pg nenv s lnPos ~suffix:annot_suffix v str
          with Not_found -> str))
  | _ -> str

let get_linked_page_family conf base ifam s =
  let db = Driver.read_nldb base in
  let db = merge_possible_aliases conf db in
  List.fold_left (linked_page_text_family conf base ifam s) (Adef.safe "") db

(* [deprecated] TYPE=album is accepted on read for backward compatibility
   with notes, all new notes always write TYPE=gallery. *)
let norm_type = function "album" -> "gallery" | t -> t

let is_ancestor conf base anc =
  let restrict_for_spouses =
    try List.assoc "restrict_for_spouses" conf.base_env = "yes"
    with Not_found -> false
  in
  let max =
    match List.assoc_opt "restrict_note_max" conf.base_env with
    | Some s -> ( try 2 lsl int_of_string s with Failure _ -> 32)
    | None -> 32
  in
  let test_ancestor p1 p2 =
    let ip1 = Driver.get_iper p1 in
    let ip2 = Driver.get_iper p2 in
    ip1 = ip2
    || try Gutil.is_ancestor ~max base p1 p2 with Gutil.Same_person -> true
  in
  let bad_format n =
    Log.warn (fun k -> k "bad pnoc format in RESTRICT (%d) (%s).\n" n anc)
  in
  if String.length anc <= 4 then (
    bad_format 1;
    false)
  else
    match
      String.split_on_char '/' (String.sub anc 2 (String.length anc - 4))
    with
    | [ fn; sn; oc ] -> (
        let oc =
          match int_of_string_opt oc with
          | Some oc -> oc
          | None ->
              bad_format 3;
              0
        in
        match
          ( Driver.person_of_key base (Name.lower fn) (Name.lower sn) oc,
            conf.user_iper )
        with
        | Some anc_ip, Some user_ip ->
            test_ancestor (Driver.poi base anc_ip) (Driver.poi base user_ip)
            || restrict_for_spouses
               &&
               let families = Driver.get_family (Driver.poi base user_ip) in
               Array.exists
                 (fun fam ->
                   let fam = Driver.foi base fam in
                   let fath_ip = Driver.get_father fam in
                   let moth_ip = Driver.get_mother fam in
                   let spouse_ip =
                     if user_ip = fath_ip then moth_ip else fath_ip
                   in
                   test_ancestor (Driver.poi base anc_ip)
                     (Driver.poi base spouse_ip))
                 families
        | _ -> false)
    | [] | _ :: _ ->
        bad_format 2;
        false

let rec is_restricted conf base anc_l =
  match anc_l with
  | [] -> true
  | anc :: l ->
      if is_ancestor conf base anc then false else is_restricted conf base l

let note_is_restricted conf base nenv =
  match List.assoc_opt "RESTRICT" nenv with
  | None | Some "" -> false
  | Some l -> is_restricted conf base (String.split_on_char ',' l)

let note_file base fnotes =
  if fnotes = "" then Some "notes"
  else
    match NotesLinks.check_file_name fnotes with
    | Some (dl, f) ->
        Some
          (String.concat "/"
             (Driver.base_notes_dir base
             :: List.fold_right (fun d acc -> d :: acc) dl [ f ^ ".txt" ]))
    | None -> None

let is_gallery nenv =
  match List.assoc_opt "TYPE" nenv with
  | Some t -> norm_type t = "gallery"
  | None -> false

let include_name line =
  let s = String.trim line in
  let len = String.length s in
  if len > 4 && String.sub s 0 2 = "{{" && String.sub s (len - 2) 2 = "}}" then
    NotesLinks.file_name (String.sub s 2 (len - 4))
  else None

let rec include_pages_aux conf base seen s =
  if not (Mutil.contains s "{{") then s
  else
    String.split_on_char '\n' s
    |> List.map (fun line ->
        match include_name line with
        | Some f when (not (List.mem f seen)) && note_file base f <> None ->
            let nenv, t = read_notes base f in
            if t = "" then line
            else if is_gallery nenv || note_is_restricted conf base nenv then ""
            else
              let html =
                include_pages_aux conf base (f :: seen) t
                |> Wiki.html_of_tlsw conf |> String.concat "\002"
              in
              "\n\001" ^ html ^ "\n"
        | Some _ | None -> line)
    |> String.concat "\n"

let include_pages ?page conf base s =
  include_pages_aux conf base (Option.to_list page) s
