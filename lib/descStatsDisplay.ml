module Driver = Geneweb_db.Driver
module Iper = Driver.Iper

let children base seen ip =
  Array.fold_left
    (fun acc ifam ->
      Array.fold_left
        (fun acc c ->
          if Iper.Table.mem seen c then acc
          else (
            Iper.Table.replace seen c ();
            c :: acc))
        acc
        (Driver.get_children (Driver.foi base ifam)))
    []
    (Driver.get_family (Driver.poi base ip))

let compute_json conf base limit p =
  let seen = Iper.Table.create 1024 in
  let root = Driver.get_iper p in
  Iper.Table.replace seen root ();
  let next level = List.concat_map (children base seen) level in
  let period =
    List.fold_left
      (fun acc ip ->
        let p = Driver.poi base ip in
        let span =
          if Util.authorized_age conf base p then Implex.span p else None
        in
        match (acc, span) with
        | Some (a1, a2), Some (b1, b2) -> Some (min a1 b1, max a2 b2)
        | x, None | None, x -> x)
      None
  in
  let data = Buffer.create 4096 in
  let rec loop v total level =
    match next level with
    | [] -> v - 1
    | level ->
        let n = List.length level in
        let total = total + n in
        if v > 1 then Buffer.add_char data ',';
        Printf.bprintf data {|{"v":%d,"t":"%s","n":%d,"n_l":%d,"per":"%s"}|} v
          (AncStatsDisplay.generation_label conf v)
          total n
          (match period level with
          | Some (a, b) -> Printf.sprintf "%d-%d" a b
          | None -> "-");
        loop (v + 1) total level
  in
  let max = loop 1 0 [ root ] in
  Printf.sprintf {|{"max":%d,"limit":%d,"data":[%s]}|} max limit
    (Buffer.contents data)
