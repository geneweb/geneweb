type commune = {
  name : string;
  dept_code : string;
  dept : string;
  former : bool;
}

(* cluster key of the name -> communes *)
type t = (string, commune list) Hashtbl.t

let key = PlaceTerms.cluster_key
let trim = PlaceTerms.clean_term

let compare_commune c1 c2 =
  match String.compare c1.dept_code c2.dept_code with
  | 0 -> (
      match String.compare c1.name c2.name with
      | 0 -> Bool.compare c1.former c2.former
      | x -> x)
  | x -> x

(* the start of the code of a commune telling its department *)
let dept_code code =
  let n = if String.compare code "97" >= 0 then 3 else 2 in
  if String.length code < n then code else String.sub code 0 n

(* the code telling the department of a commune, and whether it is a former
   one, from the fields after its postcodes: since, until, current, kind *)
let status code fields =
  match fields with
  | [] | [ _ ] | _ :: "" :: _ -> (code, false)
  | [ _; _ ] -> (code, true)
  | _ :: _ :: current :: kind -> (
      let code =
        match String.split_on_char ';' current with
        | [] | "" :: _ -> code
        | current :: _ -> current
      in
      (code, match kind with ("D" | "A") :: _ -> false | [] | _ :: _ -> true))

let of_lines lines =
  let depts = Hashtbl.create 256 in
  let communes = Hashtbl.create 65536 in
  List.iter
    (fun line ->
      match String.split_on_char '\t' (String.trim line) with
      | [ "D"; code; name ] | [ "D"; code; name; _ ] ->
          Hashtbl.replace depts code name
      | ("D" | "R") :: _ -> ()
      | code :: name :: fields when code <> "" && code.[0] <> '#' -> (
          let fields = match fields with [] -> [] | _ :: fields -> fields in
          let code, former = status code fields in
          let dept_code = dept_code code in
          match Hashtbl.find_opt depts dept_code with
          | None -> ()
          | Some dept ->
              let k = key name in
              Hashtbl.replace communes k
                ({ name; dept_code; dept; former }
                :: Option.value ~default:[] (Hashtbl.find_opt communes k)))
      | [] | _ :: _ -> ())
    lines;
  Hashtbl.filter_map_inplace
    (fun _ l -> Some (List.sort_uniq compare_commune l))
    communes;
  communes

let load file =
  Secure.with_open_in_text file (fun ic ->
      let rec loop acc =
        match input_line ic with
        | l -> loop (l :: acc)
        | exception End_of_file -> List.rev acc
      in
      of_lines (loop []))

let find_communes ?(former = false) r term =
  let term = trim term in
  let l = Option.value ~default:[] (Hashtbl.find_opt r (key term)) in
  let l =
    match List.filter (fun c -> not c.former) l with
    | [] when former -> l
    | today -> today
  in
  match List.filter (fun c -> c.name = term) l with [] -> l | exact -> exact
