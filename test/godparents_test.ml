open Alcotest
open Def
open Geneweb
module Driver = Geneweb_db.Driver

let acte = 2
let autre = 3
let iper i = Driver.Iper.of_string (string_of_int i)
let istr i = Driver.Istr.of_string (string_of_int i)

let event ?(src = 0) ?(witnesses = [||]) epers_name =
  {
    epers_name;
    epers_date = Date.cdate_None;
    epers_place = 0;
    epers_reason = 0;
    epers_note = 0;
    epers_src = src;
    epers_witnesses = witnesses;
  }

let godparents ?(src = 0) () =
  { r_type = GodParent; r_fath = Some 1; r_moth = Some 2; r_sources = src }

(* 1 and 2 are the godparents of the persons from 3, each a case of
   Fixbase.fix_godparents. *)
let cases =
  [|
    ([], []);
    ([], []);
    ([], []);
    ([ godparents () ], []);
    ( [ godparents () ],
      [
        event Epers_Birth; event ~witnesses:[| (1, Witness, 0) |] Epers_Baptism;
      ] );
    ( [
        { r_type = Adoption; r_fath = Some 2; r_moth = None; r_sources = 0 };
        godparents ~src:acte ();
      ],
      [
        event ~src:acte ~witnesses:[| (1, Witness_GodParent, 0) |] Epers_Baptism;
      ] );
    ([ godparents ~src:autre () ], [ event ~src:acte Epers_Baptism ]);
    ([ godparents () ], [ event Epers_Baptism; event Epers_Baptism ]);
    ([ godparents ~src:acte () ], [ event Epers_Birth ]);
  |]

let with_base k =
  let n = Array.length cases in
  let persons =
    Array.mapi
      (fun i (rparents, pevents) ->
        {
          (Mutil.empty_person 0 1) with
          key_index = i;
          occ = i;
          rparents;
          pevents;
          baptism_src = (if i = 5 || i = 6 then acte else 0);
          related = (if i = 1 || i = 2 then List.init (n - 3) (( + ) 3) else []);
        })
      cases
  in
  let data =
    ( ( persons,
        Array.make n { Driver.no_ascend with parents = None },
        Array.make n { family = [||] } ),
      ([||], [||], [||]),
      [| ""; "?"; "acte"; "autre" |],
      { nread = (fun _ _ -> ""); norigin_file = ""; efiles = (fun () -> []) } )
  in
  Driver.make "godparents_test" [] data k

let witnesses p =
  List.concat_map
    (fun e ->
      if e.epers_name = Epers_Baptism then
        Array.to_list
          (Array.map
             (fun (w, k, _) -> (Driver.Iper.to_string w, k = Witness_GodParent))
             e.epers_witnesses)
      else [])
    p.pevents

let test_fix_godparents () =
  with_base @@ fun base ->
  let reports = ref [] in
  Fixbase.fix_godparents
    ~report:(fun r -> reports := r :: !reports)
    (fun _ _ -> ())
    base;
  Driver.commit_patches base;
  let gen i = Driver.gen_person_of_person (Driver.poi base (iper i)) in
  let types i = List.map (fun r -> r.r_type) (gen i).rparents in
  let names i =
    List.map
      (fun e ->
        match e.epers_name with
        | Epers_Birth -> "birth"
        | Epers_Baptism -> "baptism"
        | _ -> "other")
      (gen i).pevents
  in
  let moved, unfixed =
    List.fold_left
      (fun (m, u) -> function
        | Fixbase.Fix_Godparents (ip, _) -> (Driver.Iper.to_string ip :: m, u)
        | Unfixed_Godparents (ip, _, _) -> (m, Driver.Iper.to_string ip :: u)
        | _ -> (m, u))
      ([], []) !reports
  in
  let pairs = list (pair string bool) in
  (check (list string)) "moved" [ "3"; "5"; "8" ] (List.sort compare moved);
  (check (list string)) "unfixed" [ "4"; "6"; "7" ] (List.sort compare unfixed);
  (check int) "relation removed" 0 (List.length (gen 3).rparents);
  (check (list string)) "baptism created" [ "baptism" ] (names 3);
  (check pairs) "godparent witnesses"
    [ ("1", true); ("2", true) ]
    (witnesses (gen 3));
  (check int) "other kind kept" 1 (List.length (gen 4).rparents);
  (check pairs) "other kind unchanged" [ ("1", false) ] (witnesses (gen 4));
  (check bool) "other relation kept" true (types 5 = [ Adoption ]);
  (check pairs) "godparent not added twice"
    [ ("1", true); ("2", true) ]
    (witnesses (gen 5));
  (check int) "sources differ" 1 (List.length (gen 6).rparents);
  (check int) "several baptisms" 1 (List.length (gen 7).rparents);
  (check (list string))
    "created after the birth" [ "birth"; "baptism" ] (names 8);
  (check bool) "sources moved" true
    (List.exists
       (fun e ->
         e.epers_name = Epers_Baptism
         && Driver.Istr.equal e.epers_src (istr acte))
       (gen 8).pevents
    && Driver.Istr.equal (gen 8).baptism_src (istr acte))

let v =
  [
    ( "fixbase-godparents",
      [ test_case "Fixbase.fix_godparents" `Quick test_fix_godparents ] );
  ]
