type commune = { name : string; dept_code : string; dept : string }

type t = {
  communes : commune list;
  by_key : (string, commune list) Hashtbl.t;
  depts : (string, string * string) Hashtbl.t;
      (** exact name, cluster key of the name and code -> (code, name) *)
  regions : (string, unit) Hashtbl.t;  (** cluster keys *)
  official : (string, unit) Hashtbl.t;  (** exact spellings *)
}

let key = PlaceTerms.cluster_key
let trim = PlaceTerms.clean_term

let create communes depts regions =
  let by_key = Hashtbl.create 65536 in
  let official = Hashtbl.create 65536 in
  Hashtbl.replace official "France" ();
  List.iter
    (fun c ->
      let k = key c.name in
      Hashtbl.replace by_key k
        (c :: Option.value ~default:[] (Hashtbl.find_opt by_key k));
      Hashtbl.replace official c.name ())
    communes;
  let dh = Hashtbl.create 256 in
  List.iter
    (fun (code, name) ->
      Hashtbl.replace dh (key name) (code, name);
      Hashtbl.replace dh name (code, name);
      Hashtbl.replace dh code (code, name);
      Hashtbl.replace official name ())
    depts;
  let rh = Hashtbl.create 64 in
  List.iter
    (fun name ->
      Hashtbl.replace rh (key name) ();
      Hashtbl.replace official name ())
    regions;
  { communes; by_key; depts = dh; regions = rh; official }

let empty = create [] [] []
let is_empty r = r.communes = [] && Hashtbl.length r.depts = 0

let compare_commune c1 c2 =
  match String.compare c1.dept_code c2.dept_code with
  | 0 -> String.compare c1.name c2.name
  | x -> x

let of_lines lines =
  let rec loop dept communes depts regions lines =
    match lines with
    | [] -> (communes, depts, regions)
    | line :: lines -> (
        let line = String.trim line in
        if line = "" || line.[0] = '#' then
          loop dept communes depts regions lines
        else
          match List.map trim (String.split_on_char '\t' line) with
          | [ "R"; name ] -> loop dept communes depts (name :: regions) lines
          | [ "D"; code; name ] ->
              let d = (code, name) in
              loop (Some d) communes (d :: depts) regions lines
          | [ name ] -> (
              match dept with
              | Some (dept_code, dept_name) ->
                  loop dept
                    ({ name; dept_code; dept = dept_name } :: communes)
                    depts regions lines
              | None -> loop dept communes depts regions lines)
          | _ -> loop dept communes depts regions lines)
  in
  let communes, depts, regions = loop None [] [] [] lines in
  create (List.sort_uniq compare_commune communes) depts regions

let load file =
  Secure.with_open_in_text file (fun ic ->
      let rec loop acc =
        match input_line ic with
        | l -> loop (l :: acc)
        | exception End_of_file -> List.rev acc
      in
      of_lines (loop []))

let communes r = r.communes

let find_communes r term =
  let term = trim term in
  match Hashtbl.find_opt r.by_key (key term) with
  | None -> []
  | Some l -> (
      let l = List.sort compare_commune l in
      match List.filter (fun c -> c.name = term) l with
      | [] -> l
      | exact -> exact)

let department r term =
  let term = trim term in
  match Hashtbl.find_opt r.depts term with
  | Some d -> Some d
  | None ->
      (* the exact spelling of another name is not a variant: "Loiré" is a
         commune, not the department "Loire" *)
      if Hashtbl.mem r.official term then None
      else Hashtbl.find_opt r.depts (key term)

let is_region r term = Hashtbl.mem r.regions (key term)
let is_france term = key term = "france"
let is_official r term = Hashtbl.mem r.official (trim term)
let to_string c = c.name ^ " (" ^ c.dept ^ ")"
let file_name = "communes-fr.tsv"

let load_for_tool file =
  let ( // ) = Filename.concat in
  let file =
    match file with
    | Some f -> Some f
    | None ->
        let dir = Filename.dirname Sys.executable_name in
        List.find_opt Sys.file_exists
          [ dir // "etc" // file_name; dir // "gw" // "etc" // file_name ]
  in
  match file with
  | None ->
      Printf.eprintf
        "Warning: %s not found, Lieux-propres without the communes of France \
         (see -communes)\n\
         %!"
        file_name;
      empty
  | Some f -> (
      Secure.add_assets (Filename.dirname f);
      try load f
      with Sys_error e ->
        Printf.eprintf "Error: cannot read %s: %s\n%!" f e;
        exit 1)
