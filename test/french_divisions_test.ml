open Alcotest
module D = Geneweb_geo.FrenchDivisions

let rec fold f acc (e : D.entity) = List.fold_left (fold f) (f acc e) e.children

let entities =
  List.fold_left
    (fold (fun l e -> e :: l))
    []
    (List.concat [ [ D.france ]; D.overseas; D.abroad ])

let codes = List.filter_map (fun (e : D.entity) -> e.code) entities

let ids () =
  let l = List.map (fun (e : D.entity) -> e.id) entities in
  (check int) "unique" (List.length l) (List.length (List.sort_uniq compare l))

let departments () =
  (check int) "current departments" 101 (List.length codes);
  (check int) "unique codes" 101 (List.length (List.sort_uniq compare codes))

let successors () =
  List.iter
    (fun (e : D.entity) ->
      List.iter
        (fun s -> (check bool) (e.id ^ " -> " ^ s) true (List.mem s codes))
        e.successors)
    entities

let names () =
  List.iter
    (fun (e : D.entity) ->
      (check bool) (e.id ^ ": named") true (e.names <> []);
      List.iter
        (fun (nm : D.name) ->
          List.iter
            (fun (p : D.period) ->
              match (p.since, p.until) with
              | Some s, Some u -> (check bool) nm.name true (s <= u)
              | _ -> ())
            nm.periods)
        e.names)
    entities

let leaves () =
  List.iter
    (fun (e : D.entity) ->
      (check bool) e.id (e.kind = D.Department) (e.children = []))
    entities

let v =
  [
    ( "french-divisions",
      [
        test_case "ids" `Quick ids;
        test_case "departments" `Quick departments;
        test_case "successors" `Quick successors;
        test_case "names" `Quick names;
        test_case "leaves" `Quick leaves;
      ] );
  ]
