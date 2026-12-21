type commune = { name : string; dept_code : string; dept : string }

type t = {
  communes : commune list;
  by_key : (string, commune list) Hashtbl.t;
  depts : (string, string * string) Hashtbl.t;
      (** exact name, cluster key of the name and code -> (code, name) *)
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
  List.iter (fun name -> Hashtbl.replace official name ()) regions;
  { communes; by_key; depts = dh; official }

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

let to_string c = c.name ^ " (" ^ c.dept ^ ")"
