open Alcotest
open Def
open Geneweb
module Driver = Geneweb_db.Driver
module Dict = Geneweb_db.Dict

let quest = 1
let jean = 2
let dupont = 3
let iper i = Driver.Iper.of_string (string_of_int i)
let ids l = List.sort compare (List.map Driver.Iper.to_string l)

let with_base k =
  let persons =
    Array.mapi
      (fun key_index (first_name, surname) ->
        { (Mutil.empty_person 0 1) with key_index; first_name; surname })
      [|
        (jean, dupont);
        (quest, dupont);
        (jean, quest);
        (quest, quest);
        (quest, dupont);
      |]
  in
  let n = Array.length persons in
  let data =
    ( ( persons,
        Array.make n { Driver.no_ascend with parents = None },
        Array.make n { family = [||] } ),
      ([||], [||], [||]),
      [| ""; "?"; "Jean"; "Dupont" |],
      { nread = (fun _ _ -> ""); norigin_file = ""; efiles = (fun () -> []) } )
  in
  Driver.make "half_unknown_test" [] data k

let test_half_unknown () =
  with_base @@ fun base ->
  (check (list string))
    "first name" [ "1"; "4" ]
    (ids (Driver.half_unknown base Dict.First_name));
  (check (list string))
    "surname" [ "2" ]
    (ids (Driver.half_unknown base Dict.Surname));
  (check (list string))
    "other dictionary" []
    (ids (Driver.half_unknown base Dict.Place))

let test_book () =
  with_base @@ fun base ->
  let count d i =
    UpdateData.entry_count base d (Driver.Istr.of_string (string_of_int i))
  in
  (check int) "count of the first name ?" 2 (count Dict.First_name quest);
  (check int) "count of the surname ?" 1 (count Dict.Surname quest);
  (check int) "count of another name" 2 (count Dict.First_name jean);
  let persons data =
    let conf =
      Config.
        {
          empty with
          wizard = true;
          env = [ ("data", Adef.encoded data); ("key", Adef.encoded "1") ];
        }
    in
    UpdateData.get_person_from_data conf base
    |> List.concat_map (fun (_, pl) -> List.map Driver.get_iper pl)
    |> ids
  in
  (check (list string))
    "persons of the first name ?" [ "1"; "4" ] (persons "fn");
  (check (list string)) "persons of the surname ?" [ "2" ] (persons "sn")

let test_unknown () =
  with_base @@ fun base ->
  (check (list (pair string string)))
    "names to rename"
    [ ("fn", "?"); ("sn", "?") ]
    (UnknownPersons.blank_names base
    |> List.map (fun (data, _, s) -> (data, s))
    |> List.sort compare)

let test_search () =
  with_base @@ fun base ->
  let conf = Config.{ empty with wizard = true } in
  (check (list bool))
    "visible in search"
    [ true; true; true; false; true ]
    (List.init 5 (fun i -> Util.visible_in_search_ip conf base (iper i)))

let test_names () =
  List.iter
    (fun (fn, sn, expected) ->
      (check bool) (fn ^ " " ^ sn) expected (Update.one_name_unknown fn sn))
    [
      ("Jean", "Dupont", false);
      ("?", "?", false);
      ("?", "Dupont", true);
      ("Jean", "?", true);
      ("??", "Dupont", true);
      ("Jean", "-", true);
      ("??", "??", true);
      ("N.", "Dupont", false);
    ]

let test_data () =
  let p = Mutil.empty_person "" "?" in
  (check bool) "no data" false (Update.person_has_data p);
  (check bool) "occupation" true
    (Update.person_has_data { p with occupation = "farmer" });
  let create ci = Update.Create (Neuter, ci) in
  let ci =
    {
      Update.ci_birth_date = None;
      ci_birth_place = "";
      ci_death = NotDead;
      ci_death_date = None;
      ci_death_place = "";
      ci_occupation = "";
      ci_public = false;
    }
  in
  (check bool) "link" false (Update.create_has_data Update.Link);
  (check bool) "short form empty" false
    (Update.create_has_data (create (Some ci)));
  (check bool) "birth place" true
    (Update.create_has_data
       (create (Some { ci with ci_birth_place = "Paris" })))

let v =
  [
    ( "half-unknown",
      [
        test_case "Update.one_name_unknown" `Quick test_names;
        test_case "Update.person_has_data" `Quick test_data;
        test_case "Driver.half_unknown" `Quick test_half_unknown;
        test_case "book entry ?" `Quick test_book;
        test_case "m=UNKNOWN" `Quick test_unknown;
        test_case "search" `Quick test_search;
      ] );
  ]
