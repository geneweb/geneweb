module Divisions = Geneweb_geo.FrenchDivisions

type kind = Commune | Delegated | Associated | District | Interrupted

type commune = {
  code : string;
  name : string;
  postcodes : string list;
  since : string;
  until : string;
  current : string list;
  kind : kind;
}

type department = {
  prefix : string;
  label : string;
  first : int option;
  last : int option;
}

type t = {
  year : string;
  departments : department list;
  regions : department list;
  communes : commune list;
}

(* ---- the CSV files ---- *)

let split_csv separator line =
  let len = String.length line in
  let b = Buffer.create 64 in
  let field () =
    let s = Buffer.contents b in
    Buffer.clear b;
    s
  in
  let rec loop acc quoted i =
    if i >= len then List.rev (field () :: acc)
    else
      match line.[i] with
      | '"' when quoted && i + 1 < len && line.[i + 1] = '"' ->
          Buffer.add_char b '"';
          loop acc quoted (i + 2)
      | '"' -> loop acc (not quoted) (i + 1)
      | c when c = separator && not quoted ->
          loop (field () :: acc) quoted (i + 1)
      | '\r' when i = len - 1 -> loop acc quoted (i + 1)
      | c ->
          Buffer.add_char b c;
          loop acc quoted (i + 1)
  in
  loop [] false 0

(* the results of [row] on the lines of [file]; its argument gives the value of
   a column *)
let read_csv ?(separator = ',') file row =
  In_channel.with_open_bin file (fun ic ->
      let columns = Hashtbl.create 16 in
      Option.iter
        (fun header ->
          List.iteri
            (fun i c -> Hashtbl.replace columns c i)
            (split_csv separator header))
        (In_channel.input_line ic);
      let get fields column =
        match Hashtbl.find_opt columns column with
        | Some i when i < Array.length fields -> fields.(i)
        | Some _ | None ->
            failwith
              (Printf.sprintf "%s: no column %s" (Filename.basename file) column)
      in
      let rec loop acc =
        match In_channel.input_line ic with
        | None -> List.rev acc
        | Some ("" | "\r") -> loop acc
        | Some line -> (
            match row (get (Array.of_list (split_csv separator line))) with
            | Some r -> loop (r :: acc)
            | None -> loop acc)
      in
      loop [])

(* the file [<prefix><year>.csv] of [dir], and its year *)
let find_yearly dir prefix =
  let year f =
    if String.starts_with ~prefix f then
      let n = String.length prefix in
      Filename.chop_suffix_opt ~suffix:".csv"
        (String.sub f n (String.length f - n))
    else None
  in
  match List.filter_map year (Array.to_list (Sys.readdir dir)) with
  | [ year ] -> (Filename.concat dir (prefix ^ year ^ ".csv"), year)
  | [] -> failwith (Printf.sprintf "%s: no file %s<year>.csv" dir prefix)
  | _ :: _ :: _ ->
      failwith (Printf.sprintf "%s: several files %s<year>.csv" dir prefix)

(* ---- the communes ---- *)

(* "Paris 1er Arrondissement" is written "Paris 1er" *)
let clean_name s =
  Option.value ~default:s (Filename.chop_suffix_opt ~suffix:" Arrondissement" s)

let is_overseas code = String.compare code "97" >= 0

let read_names file code_column keep =
  read_csv file (fun get ->
      let code = get code_column in
      if keep code then
        Some
          {
            code;
            name = clean_name (get "LIBELLE");
            postcodes = [];
            since = get "DATE_DEBUT";
            until = get "DATE_FIN";
            current = [];
            kind = Commune;
          }
      else None)

let compare_commune c1 c2 =
  match String.compare c1.code c2.code with
  | 0 -> String.compare c1.since c2.since
  | x -> x

(* the communes of Mayotte have the same names and codes in two files, before
   and after the island became a department *)
let merge communes =
  List.fold_left
    (fun acc c ->
      match acc with
      | p :: acc when p.code = c.code && p.name = c.name && p.until = c.since ->
          { p with until = c.until } :: acc
      | [] | _ :: _ -> c :: acc)
    [] communes
  |> List.rev

type move = {
  date : string;
  before : string;
  after : string;
  new_name : string;
}

(* "COM": the changes of the associated and delegated communes are ignored *)
let read_moves file =
  read_csv file (fun get ->
      if get "TYPECOM_AV" = "COM" && get "TYPECOM_AP" = "COM" then
        Some
          {
            date = get "DATE_EFF";
            before = get "COM_AV";
            after = get "COM_AP";
            new_name = clean_name (get "LIBELLE_AP");
          }
      else None)

let find_all tbl k = Option.value ~default:[] (Hashtbl.find_opt tbl k)
let push tbl k v = Hashtbl.replace tbl k (v :: find_all tbl k)

(* [current code]: the codes of today of a code no longer used, following its
   movements, or, overseas, the commune of the same name appearing the day it
   disappears *)
let follow communes moves =
  let ends = Hashtbl.create 65536 in
  let starts = Hashtbl.create 65536 in
  List.iter
    (fun c ->
      Hashtbl.replace ends c.code (c.until, c.name);
      push starts (c.since, c.name) c.code)
    communes;
  let next = Hashtbl.create 8192 in
  List.iter
    (fun m -> if m.before <> m.after then push next (m.before, m.date) m.after)
    moves;
  let rec current seen code =
    match Hashtbl.find_opt ends code with
    | None -> []
    | Some ("", _) -> [ code ]
    | Some _ when List.mem code seen -> []
    | Some (until, name) ->
        let codes =
          match find_all next (code, until) with
          | [] -> find_all starts (until, name)
          | codes -> codes
        in
        List.concat_map (current (code :: seen)) codes
  in
  fun code ->
    match Hashtbl.find_opt ends code with
    | Some ("", _) | None -> []
    | Some _ -> List.sort_uniq String.compare (current [] code)

(* the delegated and associated communes of today, and the districts, by code
   and name *)
let read_kinds file =
  let kinds = Hashtbl.create 4096 in
  read_csv file (fun get ->
      match get "TYPECOM" with
      | "COMD" -> Some (get "COM", get "LIBELLE", Delegated)
      | "COMA" -> Some (get "COM", get "LIBELLE", Associated)
      | "ARM" -> Some (get "COM", get "LIBELLE", District)
      | _ -> None)
  |> List.iter (fun (code, name, kind) ->
      Hashtbl.replace kinds (code, clean_name name) kind);
  kinds

(* "ST SERVAN SUR MER" and "Saint-Servan-sur-Mer": La Poste abbreviates and
   writes in capitals. Only to match its names, never to write one *)
let postal_key s = Name.abbrev (Name.lower s)

(* the postcodes of a commune of today, by code, and of its localities, by code
   and name *)
let read_postcodes file =
  let communes = Hashtbl.create 65536 in
  let localities = Hashtbl.create 8192 in
  read_csv ~separator:';' file (fun get ->
      Some (get "#Code_commune_INSEE", get "Code_postal", get "Ligne_5"))
  |> List.iter (fun (code, postcode, locality) ->
      push communes code postcode;
      if locality <> "" then
        push localities (code, postal_key locality) postcode);
  fun c ->
    let codes = if c.current = [] then [ c.code ] else c.current in
    let key = postal_key c.name in
    let own =
      if c.until = "" then []
      else List.concat_map (fun code -> find_all localities (code, key)) codes
    in
    List.sort_uniq String.compare
      (if own = [] then List.concat_map (find_all communes) codes else own)

let read_communes dir year moves =
  let file name = Filename.concat dir name in
  let communes =
    List.rev_append
      (read_names (file "v_commune_depuis_1943.csv") "COM" (fun _ -> true))
      (read_names
         (file "v_commune_outremer_depuis_1943.csv")
         "COM_COMER" is_overseas)
    |> List.sort compare_commune |> merge
  in
  let current = follow communes moves in
  let known = Hashtbl.create 8192 in
  let next = Hashtbl.create 8192 in
  List.iter
    (fun m ->
      Hashtbl.replace known (m.after, m.date, m.new_name) ();
      if m.before <> m.after then push next (m.before, m.date) m.after)
    moves;
  let kinds = read_kinds (file ("v_commune_" ^ year ^ ".csv")) in
  let last = Hashtbl.create 65536 in
  List.iter (fun c -> Hashtbl.replace last (c.code, c.name) c.until) communes;
  let born = Hashtbl.create 65536 in
  let ends = Hashtbl.create 65536 in
  List.iter
    (fun c ->
      Hashtbl.replace born (c.code, c.since) ();
      Hashtbl.replace ends c.code c.until)
    communes;
  (* those holding a commune until it came back under its code *)
  let holders c =
    if Hashtbl.find ends c.code = c.until || Hashtbl.mem born (c.code, c.until)
    then []
    else List.sort_uniq String.compare (find_all next (c.code, c.until))
  in
  let postcodes = read_postcodes (file "019HexaSmal.csv") in
  List.map
    (fun c ->
      let since =
        if Hashtbl.mem known (c.code, c.since, c.name) then c.since else ""
      in
      let kind =
        match Hashtbl.find_opt kinds (c.code, c.name) with
        | Some District -> District
        | Some ((Delegated | Associated) as kind)
          when c.until <> ""
               && Hashtbl.find_opt last (c.code, c.name) = Some c.until ->
            kind
        | Some (Commune | Delegated | Associated | Interrupted) | None ->
            Commune
      in
      let named = { c with since; kind; current = current c.code } in
      let named = { named with postcodes = postcodes named } in
      match (kind, holders c) with
      | Commune, (_ :: _ as current) ->
          { named with current; kind = Interrupted }
      | _ -> named)
    communes

(* ---- the departments ---- *)

(* the prefixes of the codes of the communes of a department: the former ones
   have no code, but Corsica, 20 until 1975 *)
let prefixes (e : Divisions.entity) =
  match (e.code, e.names) with
  | Some code, _ -> [ code ]
  | None, { Divisions.name = "Corse"; _ } :: _ -> "20" :: e.successors
  | None, _ -> e.successors

let lines prefix (n : Divisions.name) =
  let line first last = { prefix; label = n.name; first; last } in
  match n.periods with
  | [] -> [ line None None ]
  | l -> List.map (fun (p : Divisions.period) -> line p.since p.until) l

let french_departments () =
  let rec walk (e : Divisions.entity) =
    let own =
      match e.kind with
      | Divisions.Department ->
          List.concat_map
            (fun prefix -> List.concat_map (lines prefix) e.names)
            (prefixes e)
      | Divisions.Country | Divisions.Region -> []
    in
    List.rev_append (List.rev own) (List.concat_map walk e.children)
  in
  List.concat_map walk (Divisions.france :: Divisions.overseas)

let compare_lines d1 d2 =
  let year = Option.value ~default:max_int in
  match String.compare d1.prefix d2.prefix with
  | 0 -> (
      match Int.compare (year d2.last) (year d1.last) with
      | 0 -> (
          match Option.compare Int.compare d2.first d1.first with
          | 0 -> String.compare d1.label d2.label
          | c -> c)
      | c -> c)
  | c -> c

(* the names of a region: one holding the regions merged into it, without
   years in the divisions, starts after them *)
let region_names (e : Divisions.entity) =
  let ends =
    List.concat_map
      (fun (e : Divisions.entity) ->
        match (e.kind, e.names) with
        | Divisions.Region, n :: _ ->
            List.filter_map (fun (p : Divisions.period) -> p.until) n.periods
        | _ -> [])
      e.children
  in
  match (ends, e.names) with
  | y :: l, ({ Divisions.periods = []; _ } as n) :: names ->
      let since = Some (1 + List.fold_left max y l) in
      { n with Divisions.periods = [ { Divisions.since; until = None } ] }
      :: names
  | _ -> e.names

let french_regions () =
  let rec walk names (e : Divisions.entity) =
    match e.kind with
    | Divisions.Department ->
        List.concat_map
          (fun prefix -> List.concat_map (lines prefix) names)
          (prefixes e)
    | Divisions.Country -> List.concat_map (walk names) e.children
    | Divisions.Region ->
        List.concat_map (walk (region_names e @ names)) e.children
  in
  List.sort_uniq compare_lines (walk [] Divisions.france)

(* the names of 1790 to 1871 that the divisions do not tell: Meurthe-et-Moselle
   holds a part of the former Moselle, and Belfort was in Haut-Rhin *)
let until_1871 =
  List.map
    (fun (prefix, label) ->
      { prefix; label; first = Some 1790; last = Some 1871 })
    [ ("54", "Moselle"); ("90", "Haut-Rhin") ]

let read_collectivities dir =
  let year date =
    if date = "" then None else int_of_string_opt (String.sub date 0 4)
  in
  read_csv (Filename.concat dir "v_tom_depuis_1943.csv") (fun get ->
      let prefix = get "COMER" in
      if String.length prefix = 3 && is_overseas prefix then
        Some
          {
            prefix;
            label = get "LIBELLE";
            first = year (get "DATE_DEBUT");
            last = year (get "DATE_FIN");
          }
      else None)

let read dir =
  let moves, year = find_yearly dir "v_mvt_commune_" in
  {
    year;
    departments =
      List.rev_append
        (List.rev (french_departments ()))
        (until_1871 @ read_collectivities dir)
      |> List.stable_sort (fun d1 d2 -> String.compare d1.prefix d2.prefix);
    regions = french_regions ();
    communes = read_communes dir year (read_moves moves);
  }

(* ---- the table ---- *)

let header year =
  Printf.sprintf
    {|# The communes of France since 1943, written by gwcog: do not edit.
# Sources: Code officiel géographique %s, INSEE; base officielle des codes
# postaux, La Poste. Licence Ouverte / Open Licence.
#
# D<TAB>prefix<TAB>name<TAB>first year<TAB>last year
#   a name of the department of the communes whose code starts with the prefix
# R<TAB>prefix<TAB>name<TAB>first year<TAB>last year
#   a name of their region
# code<TAB>name<TAB>postcodes<TAB>since<TAB>until<TAB>current<TAB>kind
#   a name of a commune under an INSEE code
#   since: empty in 1943 or if unknown; until: excluded, empty if in force
#   current: the codes of the communes holding it today, empty if the same code
#   kind: D a delegated and A an associated commune of today, M a municipal
#   district; I a commune re-established later under the same code, current
#   being the codes of those which held it meanwhile
# Several codes are separated by ";". The empty fields at the end of a line are
# left out.
|}
    year

let kind_letter kind =
  match kind with
  | Commune -> ""
  | Delegated -> "D"
  | Associated -> "A"
  | District -> "M"
  | Interrupted -> "I"

let to_string t =
  let b = Buffer.create 1_500_000 in
  let add fields =
    let rec trim l =
      match l with "" :: l -> trim l | [] | _ :: _ -> List.rev l
    in
    Buffer.add_string b (String.concat "\t" (trim (List.rev fields)));
    Buffer.add_char b '\n'
  in
  let year y = Option.fold ~none:"" ~some:string_of_int y in
  Buffer.add_string b (header t.year);
  let names letter =
    List.iter (fun d ->
        add [ letter; d.prefix; d.label; year d.first; year d.last ])
  in
  names "D" t.departments;
  names "R" t.regions;
  List.iter
    (fun c ->
      add
        [
          c.code;
          c.name;
          String.concat ";" c.postcodes;
          c.since;
          c.until;
          String.concat ";" c.current;
          kind_letter c.kind;
        ])
    t.communes;
  Buffer.contents b
