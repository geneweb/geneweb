open Alcotest
open Def
open Geneweb
module Driver = Geneweb_db.Driver

let date ?(prec = Adef.Sure) ?(cal = Adef.Dgregorian) y =
  Date.cdate_of_od
    (Some (Adef.Dgreg ({ day = 0; month = 0; year = y; prec; delta = 0 }, cal)))

let upto y = { Adef.day2 = 0; month2 = 0; year2 = y; delta2 = 0 }
let between y1 y2 = date ~prec:(YearInt (upto y2)) y1
let either y1 y2 = date ~prec:(OrYear (upto y2)) y1
let before y = date ~prec:Before y
let after y = date ~prec:After y
let none = Date.cdate_None

(* The warnings on ages and gaps, with the age they show. *)
let label w =
  match w with
  | ParentTooYoung (_, a, _) -> Some (Printf.sprintf "young parent %d" a.year)
  | ParentTooOld (_, a, _) -> Some (Printf.sprintf "old parent %d" a.year)
  | ParentBornAfterChild _ -> Some "parent after child"
  | DeadOld (_, a) -> Some (Printf.sprintf "dead old %d" a.year)
  | BirthAfterDeath _ -> Some "birth after death"
  | BigAgeBetweenSpouses (_, _, a) -> Some (Printf.sprintf "spouses %d" a.year)
  | YoungForMarriage (_, a, _) ->
      Some (Printf.sprintf "young marriage %d" a.year)
  | OldForMarriage (_, a, _) -> Some (Printf.sprintf "old marriage %d" a.year)
  | DistantChildren _ -> Some "distant children"
  | DeadTooEarlyToBeFather _ -> Some "father dead too early"
  | _ -> None

(* The warnings on a family and its father, sorted. *)
let warnings name ~father ~death ~mother ~marriage children =
  let n = List.length children + 2 in
  let person i sex birth =
    { (Mutil.empty_person 0 1) with occ = i; key_index = i; sex; birth }
  in
  let father = { (person 0 Male father) with death } in
  let children = List.mapi (fun i b -> person (i + 2) Male b) children in
  let marriage_event =
    {
      efam_name = Efam_Marriage;
      efam_date = marriage;
      efam_place = 0;
      efam_reason = 0;
      efam_note = 0;
      efam_src = 0;
      efam_witnesses = [||];
    }
  in
  let data =
    ( ( Array.of_list (father :: person 1 Female mother :: children),
        Array.init n (fun i ->
            { Driver.no_ascend with parents = (if i < 2 then None else Some 0) }),
        Array.init n (fun i -> { family = (if i < 2 then [| 0 |] else [||]) })
      ),
      ( [|
          {
            (Mutil.empty_family 0) with
            marriage;
            fevents = [ marriage_event ];
            fam_index = 0;
          };
        |],
        [| Adef.couple 0 1 |],
        [| { children = Array.init (n - 2) (fun i -> i + 2) } |] ),
      [| ""; "?" |],
      { nread = (fun _ _ -> ""); norigin_file = ""; efiles = (fun () -> []) } )
  in
  Driver.make name [] data @@ fun base ->
  let found = ref [] in
  let warning w = Option.iter (fun s -> found := s :: !found) (label w) in
  let father = Driver.poi base (Driver.Iper.of_string "0") in
  let ifam = (Driver.get_family father).(0) in
  CheckItem.family ~onchange:false base warning ifam (Driver.foi base ifam);
  ignore (CheckItem.person ~onchange:false base warning father : _ option);
  List.sort_uniq compare !found

let run prefix l =
  List.iteri
    (fun i (msg, expected, f) ->
      (check (list string))
        msg expected
        (f (Printf.sprintf "check_item_%s_%d" prefix i)))
    l

let family ?(father = none) ?(death = DontKnowIfDead) ?(mother = none)
    ?(marriage = none) ?(children = []) () name =
  warnings name ~father ~death ~mother ~marriage children

let test_young_parent () =
  let case msg expected father child =
    (msg, expected, family ~father ~children:[ child ] ())
  in
  run "young_parent"
    [
      case "exact, too young" [ "young parent 5" ] (date 1800) (date 1805);
      case "exact, old enough" [] (date 1800) (date 1811);
      case "child possibly later" [] (date 1800) (between 1805 1825);
      case "child later, mean too low" [] (date 1800) (between 1801 1815);
      case "child certainly too early" [ "young parent 8" ] (date 1800)
        (between 1805 1808);
      case "father possibly earlier" [] (between 1780 1800) (date 1805);
      case "father certainly too late" [ "young parent 9" ] (between 1796 1800)
        (date 1805);
      case "either year" [] (date 1800) (either 1805 1825);
      case "either year, reversed" [] (date 1800) (either 1825 1805);
      case "father before, child interval" [] (before 1800) (between 1805 1808);
      case "child before" [ "young parent 5" ] (date 1800) (before 1805);
      case "child after" [] (date 1800) (after 1805);
    ]

let test_old_parent () =
  let case msg expected father child =
    (msg, expected, family ~father ~children:[ child ] ())
  in
  run "old_parent"
    [
      case "exact, too old" [ "old parent 80" ] (date 1800) (date 1880);
      case "exact, young enough" [] (date 1800) (date 1870);
      case "child possibly earlier" [] (date 1800) (between 1868 1880);
      case "child certainly too late" [ "old parent 75" ] (date 1800)
        (between 1875 1880);
      case "father possibly later" [] (between 1800 1820) (date 1880);
      case "father certainly too early" [ "old parent 75" ] (between 1800 1805)
        (date 1880);
      case "two intervals" [] (between 1800 1820) (between 1880 1900);
      case "either year, reversed" [] (date 1800) (either 1880 1868);
      case "father after, child interval" [] (after 1800) (between 1875 1880);
      case "father before, child interval" [ "old parent 75" ] (before 1800)
        (between 1875 1880);
      ( "mother possibly later",
        [],
        family ~mother:(between 1800 1820) ~children:[ date 1860 ] () );
      ( "mother certainly too early",
        [ "old parent 58" ],
        family ~mother:(between 1800 1802) ~children:[ date 1860 ] () );
    ]

let test_death () =
  let case msg expected father death =
    (msg, expected, family ~father ~death:(Death (Unspecified, death)) ())
  in
  run "death"
    [
      case "exact" [ "dead old 110" ] (date 1700) (date 1810);
      case "birth possibly later" [] (between 1700 1750) (date 1810);
      case "birth certainly too early" [ "dead old 105" ] (between 1700 1705)
        (date 1810);
      case "death possibly earlier" [] (date 1700) (between 1790 1810);
      case "birth after death" [ "birth after death" ] (between 1820 1830)
        (between 1800 1810);
      case "overlapping" [] (between 1800 1830) (between 1810 1820);
      case "either side of 1900, reversed" [ "dead old 101" ] (date 1794)
        (either 1905 1895);
      ( "child possibly in time",
        [],
        family ~father:(date 1800)
          ~death:(Death (Unspecified, date 1852))
          ~children:[ either 1860 1850 ]
          () );
      ( "child certainly too late",
        [ "father dead too early" ],
        family ~father:(date 1800)
          ~death:(Death (Unspecified, date 1852))
          ~children:[ either 1860 1855 ]
          () );
    ]

let test_couple () =
  let spouses msg expected father mother =
    (msg, expected, family ~father ~mother ())
  in
  let marriage msg expected father marriage =
    (msg, expected, family ~father ~marriage ())
  in
  run "couple"
    [
      spouses "exact" [ "spouses 60" ] (date 1800) (date 1860);
      spouses "possibly closer" [] (between 1800 1830) (date 1860);
      spouses "possibly closer, wife older" [] (date 1860) (between 1800 1830);
      spouses "certainly too far" [ "spouses 55" ] (date 1860)
        (between 1800 1805);
      marriage "too young" [ "young marriage 8" ] (date 1800) (date 1808);
      marriage "possibly later" [] (date 1800) (between 1808 1820);
      marriage "husband possibly older" [] (between 1780 1800) (date 1808);
      marriage "certainly too young" [ "young marriage 10" ] (date 1800)
        (between 1808 1810);
      marriage "too old" [ "old marriage 110" ] (date 1700) (date 1810);
      marriage "possibly not so old" [] (between 1700 1750) (date 1810);
    ]

let test_siblings () =
  let case msg expected children = (msg, expected, family ~children ()) in
  let distant = [ "distant children" ] in
  run "siblings"
    [
      case "exact" distant [ date 1800; date 1855 ];
      case "possibly closer" [] [ between 1800 1810; date 1855 ];
      case "certainly distant" distant [ between 1800 1803; date 1855 ];
      case "exact date within the interval of the eldest" distant
        [ between 1795 1830; date 1800; date 1855 ];
      case "eldest born after" [] [ after 1800; date 1855 ];
      case "eldest born after, certain gap" distant
        [ after 1800; date 1803; date 1855 ];
      case "eldest born before, certain gap" distant
        [ before 1850; date 1800; date 1855 ];
      case "date refused by the calendars" distant
        [ date 0; date 1800; date 1855 ];
    ]

(* A partial date of another calendar is an interval of Gregorian days. *)
let test_calendar () =
  run "calendar"
    [
      ( "year of the Republic",
        [],
        family ~father:(date 1791) ~children:[ date ~cal:Dfrench 10 ] () );
      ( "year of the Republic, too young",
        [ "young parent 10" ],
        family ~father:(date 1792) ~children:[ date ~cal:Dfrench 10 ] () );
    ]

let v =
  [
    ( "check-item",
      [
        test_case "young parent" `Quick test_young_parent;
        test_case "old parent" `Quick test_old_parent;
        test_case "age at death" `Quick test_death;
        test_case "spouses and marriage" `Quick test_couple;
        test_case "siblings" `Quick test_siblings;
        test_case "other calendars" `Quick test_calendar;
      ] );
  ]
