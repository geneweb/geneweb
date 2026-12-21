open Def.NLDB
module Driver = Geneweb_db.Driver

let char_dir_sep = ':'
let dir_sep = ":"

let name_uchar u =
  match Uucp.Gc.general_category u with
  | `Lu | `Ll | `Lt | `Lm | `Lo | `Mn | `Mc | `Me | `Nd | `Nl | `No -> true
  | _ -> false

let split_file_name s =
  if not (String.is_valid_utf_8 s) then None
  else
    let s = Mutil.normalize_utf_8 s in
    let named ibeg i =
      match String.sub s ibeg (i - ibeg) with
      | "" | "." | ".." -> false
      | _ -> true
    in
    let rec loop path ibeg i =
      if i = String.length s then
        if named ibeg i then
          Some (s, (List.rev path, String.sub s ibeg (i - ibeg)))
        else None
      else
        match s.[i] with
        | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '-' | '.' ->
            loop path ibeg (i + 1)
        | '\x80' .. '\xff' ->
            let d = String.get_utf_8_uchar s i in
            if name_uchar (Uchar.utf_decode_uchar d) then
              loop path ibeg (i + Uchar.utf_decode_length d)
            else None
        | c ->
            if c = char_dir_sep then
              if named ibeg i then
                loop (String.sub s ibeg (i - ibeg) :: path) (i + 1) (i + 1)
              else None
            else None
    in
    loop [] 0 0

let check_file_name s = Option.map snd (split_file_name s)
let file_name s = Option.map fst (split_file_name s)

type person_text = Short of string * string | Explicit of string

type wiki_link =
  | WLpage of int * (string list * string) * string * string * string
  | WLperson of int * key * person_text * string option * int option
  | WLwizard of int * string * string
  | WLimage of int * (string list * string) * string * string option
  | WLnone of int * string

(* search in a note (s) wiki references
   to persons [[fn/sn/oc/txt]] or pages [[[page/text]]] *)
let misc_notes_link s i =
  let slen = String.length s in
  let cut j = String.sub s i (j - i) in
  let rec wlnone j =
    (* assume no link up to [j] and find next link position *)
    if j < slen then
      match s.[j] with
      | '%' -> WLnone (j, cut j)
      | '\'' -> WLnone (j, cut j)
      | '{' | '}' -> WLnone (j, cut j)
      | '[' ->
          if j > i && j + 1 < slen && s.[j + 1] = '[' then WLnone (j, cut j)
          else wlnone (j + 1)
      | _ -> wlnone (j + 1)
    else WLnone (slen, cut slen)
  in
  if i < slen - 2 && s.[i] = '[' && s.[i + 1] = '[' then
    if s.[i + 2] = '[' then
      let j =
        let rec loop j =
          if j > slen - 2 then i
          else if s.[j] = ']' && s.[j + 1] = ']' then
            if j + 2 < slen && s.[j + 2] = ']' then j + 3 else i
          else loop (j + 1)
        in
        loop (i + 3)
      in
      if j > i + 6 then
        let b = String.sub s (i + 3) (j - i - 6) in
        (* [[[fname#anchor/text]]], "#anchor" and "/text" being optional.
           File names cannot contain '/', so the first '/' starts the text
           (which may itself contain '/' or '#').
           anchor does not contain the leading '#' *)
        let target, text =
          match String.index_opt b '/' with
          | None -> (b, None)
          | Some k ->
              ( String.sub b 0 k,
                Some (String.sub b (k + 1) (String.length b - k - 1)) )
        in
        let fname, anchor =
          match String.index_opt target '#' with
          | None -> (target, "")
          | Some k ->
              ( String.sub target 0 k,
                String.sub target (k + 1) (String.length target - k - 1) )
        in
        let text = match text with Some t -> t | None -> target in
        match split_file_name fname with
        | Some (fname, pg_path) -> WLpage (j, pg_path, fname, anchor, text)
        | None -> wlnone j
      else wlnone j
    else
      let j =
        let rec loop j =
          if j = slen then j
          else if j <= slen - 2 && s.[j] = ']' && s.[j + 1] = ']' then j + 2
          else loop (j + 1)
        in
        loop (i + 2)
      in
      if j > i + 4 then
        let b = String.sub s (i + 2) (j - i - 4) in
        let spe, b =
          (* a prefix (w:, image:) is recognised only in the first field,
             i.e. before the first '/' or ';' *)
          let lim =
            let first c =
              Option.value (String.index_opt b c) ~default:(String.length b)
            in
            min (first '/') (first ';')
          in
          match String.index_opt b ':' with
          | Some i when i < lim ->
              ( Some (String.sub b 0 i),
                String.sub b (i + 1) (String.length b - i - 1) )
          | Some _ | None -> (None, b)
        in
        let b, text =
          match String.index_opt b ';' with
          | Some i ->
              ( String.sub b 0 i,
                Some (String.sub b (i + 1) (String.length b - i - 1)) )
          | None -> (b, None)
        in
        if spe = Some "s" then wlnone j
        else if spe = Some "w" then
          let wiz, name =
            match String.index_opt b '/' with
            | Some i ->
                ( String.sub b 0 i,
                  String.sub b (i + 1) (String.length b - i - 1) )
            | None -> (b, "")
          in
          WLwizard (j, wiz, name)
        else if spe = Some "image" then
          (* Syntax: [[image:path/alt/width]]
             where path uses ':' as directory separator (same as notes pages).
             Fields are separated by '/': path, optional alt text, optional width. *)
          let img_path, rest =
            match String.index_opt b '/' with
            | Some i ->
                ( String.sub b 0 i,
                  Some (String.sub b (i + 1) (String.length b - i - 1)) )
            | None -> (b, None)
          in
          match check_file_name img_path with
          | None -> wlnone j
          | Some fpath ->
              let alt, width_opt =
                match rest with
                | None -> ("", None)
                | Some r -> (
                    match String.index_opt r '/' with
                    | None -> (r, None)
                    | Some k ->
                        ( String.sub r 0 k,
                          let w =
                            String.sub r (k + 1) (String.length r - k - 1)
                          in
                          if w = "" then None else Some w ))
              in
              WLimage (j, fpath, alt, width_opt)
        else
          let cut s =
            match String.index_opt s '/' with
            | Some l ->
                Some
                  ( String.sub s 0 l,
                    String.sub s (l + 1) (String.length s - l - 1) )
            | None -> None
          in
          match cut b with
          | None -> wlnone j
          | Some (fn, r) ->
              let sn, oc, name =
                match cut r with
                | None -> (r, 0, Short (fn, r))
                | Some (sn, r) -> (
                    match cut r with
                    | Some (oc, t) ->
                        ( sn,
                          Option.value ~default:0 (int_of_string_opt oc),
                          Explicit t )
                    | None -> (
                        match int_of_string_opt r with
                        | Some oc -> (sn, oc, Short (fn, sn))
                        | None -> (sn, 0, Explicit r)))
              in
              let j, fam_marker =
                if j < slen && (s.[j] = '#' || s.[j] = '&') then
                  let rec parse_int acc k =
                    if k < slen && s.[k] >= '0' && s.[k] <= '9' then
                      parse_int
                        ((acc * 10) + Char.code s.[k] - Char.code '0')
                        (k + 1)
                    else (k, acc)
                  in
                  let k, acc = parse_int 0 (j + 1) in
                  if acc > 0 then (k, Some acc) else (j, None)
                else (j, None)
              in
              WLperson
                (j, (Name.lower fn, Name.lower sn, oc), name, text, fam_marker)
      else wlnone j
  else wlnone (i + 1)

let display_text t =
  match t with Short (fn, sn) -> fn ^ " " ^ sn | Explicit t -> t

let end_pos link =
  match link with
  | WLpage (j, _, _, _, _)
  | WLperson (j, _, _, _, _)
  | WLwizard (j, _, _)
  | WLimage (j, _, _, _)
  | WLnone (j, _) ->
      j

let advances_pos link =
  match link with
  | WLperson _ | WLwizard _ -> true
  | WLpage _ | WLimage _ | WLnone _ -> false

let fold_links f acc s =
  let slen = String.length s in
  let is_escapable c = c = '[' || c = ']' || c = '{' || c = '}' || c = '\'' in
  let rec loop acc pos i =
    if i >= slen then acc
    else if i + 1 < slen && s.[i] = '%' && is_escapable s.[i + 1] then
      loop acc pos (i + 2)
    else if s.[i] = '%' then loop acc pos (i + 1)
    else
      let link = misc_notes_link s i in
      let acc = f ~pos link acc in
      let pos = if advances_pos link then pos + 1 else pos in
      loop acc pos (end_pos link)
  in
  loop acc 1 0

let is_url_stop c =
  match c with
  | '"' | '\'' | ' ' | '\t' | '\n' | '\r' | '<' | '>' | '(' | ')' | '[' | ']'
  | '|' | '#' ->
      true
  | _ -> false

let split_query r =
  let n = String.length r in
  let rec loop fstart i sep acc =
    if i >= n then List.rev ((sep, String.sub r fstart (n - fstart)) :: acc)
    else if r.[i] = '&' || r.[i] = ';' then
      let acc = (sep, String.sub r fstart (i - fstart)) :: acc in
      let sep, next =
        if r.[i] = ';' then (";", i + 1)
        else if i + 4 < n && String.sub r i 5 = "&amp;" then ("&amp;", i + 5)
        else ("&", i + 1)
      in
      loop next next sep acc
    else loop fstart (i + 1) sep acc
  in
  loop 0 0 "" []

let query_field items k =
  List.find_map
    (fun (_, f) ->
      match String.index_opt f '=' with
      | Some e when String.sub f 0 e = k ->
          Some
            (Mutil.decode
               (Adef.encoded (String.sub f (e + 1) (String.length f - e - 1))))
      | Some _ | None -> None)
    items

let url_person_key region =
  let items = split_query region in
  match (query_field items "p", query_field items "n") with
  | Some p, Some n when p <> "" && n <> "" && query_field items "b" = None -> (
      match query_field items "oc" with
      | None -> Some (Name.lower p, Name.lower n, 0)
      | Some oc ->
          Option.map
            (fun oc -> (Name.lower p, Name.lower n, oc))
            (int_of_string_opt oc))
  | _ -> None

let fold_person_urls f acc s =
  let len = String.length s in
  let rec loop acc i =
    if i >= len then acc
    else if is_url_stop s.[i] then loop acc (i + 1)
    else
      let a =
        ref (if i + 1 < len && s.[i] = '%' && s.[i + 1] = 's' then i + 2 else i)
      in
      let j = ref i and eq = ref false in
      while !j < len && not (is_url_stop s.[!j]) do
        (match s.[!j] with '?' -> a := !j + 1 | '=' -> eq := true | _ -> ());
        incr j
      done;
      let acc =
        if !eq && !a < !j && not (Mutil.contains (String.sub s i (!a - i)) "//")
        then
          match url_person_key (String.sub s !a (!j - !a)) with
          | Some key -> f ~start:!a ~stop:!j key acc
          | None -> acc
        else acc
      in
      loop acc !j
  in
  loop acc 0

let add_in_db db who (list_nt, list_ind) =
  let db = List.remove_assoc who db in
  if list_nt = [] && list_ind = [] then db else (who, (list_nt, list_ind)) :: db

let update_db base who list =
  let db = Driver.read_nldb base in
  let old_entry = List.assoc_opt who db in
  Driver.write_nldb base (add_in_db db who list);
  old_entry
