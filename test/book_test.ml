open Alcotest
open Def
open Geneweb
module Driver = Geneweb_db.Driver

let pages () =
  let conf = { Config.empty with base_env = [ ("book_max_results", "10") ] } in
  let pages l =
    UpdateData.book_pages conf (List.map (fun (g, n) -> (g, n, [])) l)
    |> List.map (List.map (fun (g, _, _) -> g))
  in
  (check (list (list string)))
    "groups share a page under the maximum"
    [ [ "a"; "b" ]; [ "c"; "d" ] ]
    (pages [ ("a", 3); ("b", 4); ("c", 3); ("d", 1) ]);
  (check (list (list string)))
    "a big group is a page of its own"
    [ [ "B" ]; [ "a"; "c" ] ]
    (pages [ ("a", 3); ("B", 20); ("c", 2) ])

let with_base k =
  let sources =
    [|
      "Recensement de Bergues";
      "Registre paroissial de Bergues";
      "registre paroissial de Wormhout";
      "Registre paroissial de Worms";
    |]
  in
  let places =
    [|
      "Bayeux, Calvados, France";
      "Caen, Calvados, France";
      "Lille, Nord, France";
      "Gand, Belgique";
    |]
  in
  let n = Array.length sources in
  let persons =
    Array.init n (fun i ->
        {
          (Mutil.empty_person 0 1) with
          key_index = i;
          psources = 2 + i;
          birth_place = 2 + n + i;
        })
  in
  let data =
    ( ( persons,
        Array.make n { Driver.no_ascend with parents = None },
        Array.make n { family = [||] } ),
      ([||], [||], [||]),
      Array.concat [ [| ""; "?" |]; sources; places ],
      { nread = (fun _ _ -> ""); norigin_file = ""; efiles = (fun () -> []) } )
  in
  Driver.make "book_test" [] data k

let path () =
  with_base @@ fun base ->
  let check_path name data ?(env = []) s expected =
    let conf =
      {
        Config.empty with
        base_env = [ ("book_max_results", "2") ];
        env =
          List.map
            (fun (k, v) -> (k, Mutil.encode v))
            (("data", data) :: ("s", s) :: env);
      }
    in
    (check (pair (list string) string))
      name expected
      (UpdateData.book_path conf base)
  in
  let split = ("split", "on") and rev = ("o", "r") in
  check_path "whole book" "src" "" ([], "");
  check_path "one letter" "src" "R" ([], "Re");
  check_path "up to the next choice" "src" "Reg"
    ([ "Re" ], "Registre Paroissial De ");
  check_path "through the choices, without accents nor case" "src"
    "registre paroissial de w"
    ([ "Re"; "Registre Paroissial De " ], "Registre Paroissial De Worm");
  check_path "entries listed on the page" "src" "Registre paroissial de B"
    ([ "Re"; "Registre Paroissial De " ], "Registre Paroissial De B");
  check_path "part of an index" "src" "Reg"
    ~env:[ ("from", "Regi"); ("to", "Regi") ]
    ([ "Re" ], "Reg");
  check_path "no entry" "src" "Z" ([], "Z");
  check_path "accents and case apart" "src" "Reg" ~env:[ split ]
    ([ "Re" ], "Registre paroissial de ");
  check_path "from the last term" "place" "F" ~env:[ rev ] ([], "France, ");
  check_path "from the last term, next one" "place" "France, C" ~env:[ rev ]
    ([ "France, " ], "France, Calvados, ");
  check_path "from the last term, accents and case apart" "place" "France, C"
    ~env:[ rev; split ]
    ([ "France, " ], "France, Calvados, ")

let v =
  [ ("book", [ test_case "pages" `Quick pages; test_case "path" `Quick path ]) ]
