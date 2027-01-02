open Alcotest
open Def
module Driver = Geneweb_db.Driver

let today = { Adef.day = 19; month = 12; year = 2026; prec = Sure; delta = 0 }
let none = Date.cdate_None

let date ?(prec = Adef.Sure) ?(cal = Adef.Dgregorian) year =
  Date.cdate_of_date
    (Dgreg ({ day = 0; month = 0; year; prec; delta = 0 }, cal))

let upto year = { Adef.day2 = 0; month2 = 0; year2 = year; delta2 = 0 }
let died year = Death (Unspecified, date year)

let test_dead_by_dates () =
  let chk msg ?(baptism = none) birth expected =
    (check bool) msg expected (Lifespan.dead_by_dates ~today ~birth ~baptism)
  in
  chk "1900" (date 1900) true;
  chk "1902" (date 1902) false;
  chk "no date" none false;
  chk "text date" (Date.cdate_of_date (Dtext "vers 1700")) false;
  chk "year 0, refused by the calendars" (date 0) false;
  chk "before 1850" (date ~prec:Before 1850) true;
  chk "after 1850" (date ~prec:After 1850) false;
  chk "1850 or 1950" (date ~prec:(OrYear (upto 1950)) 1850) false;
  chk "between 1850 and 1890" (date ~prec:(YearInt (upto 1890)) 1850) true;
  chk "about 1885" (date ~prec:About 1885) true;
  chk "about 1900" (date ~prec:About 1900) false;
  chk "year 8 of the Republic" (date ~cal:Dfrench 8) true;
  chk "Hebrew year 5710 (1949-1950)" (date ~cal:Dhebrew 5710) false;
  chk "Hebrew year 5610 (1849-1850)" (date ~cal:Dhebrew 5610) true;
  chk "baptism alone" none ~baptism:(date 1850) true;
  chk "after 1850, baptised in 1860" (date ~prec:After 1850)
    ~baptism:(date 1860) true;
  chk "1700, baptised in 1699" (date 1700) ~baptism:(date 1699) true;
  chk "1990, baptised in 1890" (date 1990) ~baptism:(date 1890) false;
  chk "1890, baptised in 1990" (date 1890) ~baptism:(date 1990) false

let test_presumed_alive () =
  let chk msg ?(baptism = none) birth expected =
    (check bool) msg expected
      (Lifespan.presumed_alive ~today ~max_age:80 ~birth ~baptism)
  in
  chk "1990" (date 1990) true;
  chk "80 years old" (date 1946) true;
  chk "81 years old" (date 1945) false;
  chk "no date" none false;
  chk "before 1990" (date ~prec:Before 1990) false;
  chk "after 1990" (date ~prec:After 1990) true;
  chk "1940 or 1990" (date ~prec:(OrYear (upto 1990)) 1940) false;
  chk "about 1960" (date ~prec:About 1960) true;
  chk "about 1950" (date ~prec:About 1950) false;
  chk "Hebrew year 5610 (1849-1850)" (date ~cal:Dhebrew 5610) false;
  chk "baptism alone" none ~baptism:(date 2000) true;
  chk "before 1950, baptised in 2000" (date ~prec:Before 1950)
    ~baptism:(date 2000) false

(* [persons]: birth and death, [families]: father, mother, marriage, children,
   by their ranks. *)
let with_base persons families k =
  let families = Array.of_list families in
  let n = List.length persons in
  let ranks = List.init (Array.length families) Fun.id in
  let select f = List.filter (fun i -> f families.(i)) ranks in
  let data =
    ( ( Array.of_list
          (List.mapi
             (fun i (birth, death) ->
               {
                 (Mutil.empty_person 0 1) with
                 key_index = i;
                 first_name = 2;
                 surname = 3;
                 occ = i;
                 birth;
                 death;
               })
             persons),
        Array.init n (fun i ->
            let parents =
              match select (fun (_, _, _, children) -> List.mem i children) with
              | ifam :: _ -> Some ifam
              | [] -> None
            in
            { Driver.no_ascend with parents }),
        Array.init n (fun i ->
            {
              family =
                Array.of_list (select (fun (f, m, _, _) -> f = i || m = i));
            }) ),
      ( Array.mapi
          (fun i (_, _, marriage, _) ->
            { (Mutil.empty_family 0) with fam_index = i; marriage })
          families,
        Array.map (fun (f, m, _, _) -> Adef.couple f m) families,
        Array.map
          (fun (_, _, _, children) -> { children = Array.of_list children })
          families ),
      [| ""; "?"; "Jean"; "TEST" |],
      { nread = (fun _ _ -> ""); norigin_file = ""; efiles = (fun () -> []) } )
  in
  Driver.make "lifespan_test" [] data k

let iper i = Driver.Iper.of_string (string_of_int i)
let undated = (none, DontKnowIfDead)
let born year = (date year, DontKnowIfDead)

(* [expected]: the ranks of the persons proven dead. *)
let chk msg persons families expected =
  with_base persons families @@ fun base ->
  let t = Lifespan.make ~today base in
  (check (list int))
    msg expected
    (List.filter
       (fun i -> Lifespan.proven_dead t (Driver.poi base (iper i)))
       (List.init (List.length persons) Fun.id))

let test_family () =
  chk "spouse, child and grandchild of a man dead in 1700"
    [ (none, died 1700); undated; undated; undated; undated ]
    [ (0, 1, none, [ 2 ]); (2, 3, none, [ 4 ]) ]
    [ 0; 1; 2; 4 ];
  chk "parents and grandparents of a man born in 1850"
    [ undated; undated; undated; undated; born 1850 ]
    [ (0, 1, none, [ 2 ]); (2, 3, none, [ 4 ]) ]
    [ 0; 1; 2; 3; 4 ];
  chk "married in 1890, their child may be alive"
    [ undated; undated; undated ]
    [ (0, 1, date 1890, [ 2 ]) ]
    [ 0; 1 ];
  chk "married after 1850" [ undated; undated ]
    [ (0, 1, date ~prec:After 1850, []) ]
    [];
  chk "mother born in 1830"
    [ undated; born 1830; undated ]
    [ (0, 1, none, [ 2 ]) ]
    [ 1; 2 ];
  chk "mother born in 1860, her child may be alive"
    [ undated; born 1860; undated ]
    [ (0, 1, none, [ 2 ]) ]
    [ 1 ];
  chk "father born in 1830, his child may be alive"
    [ born 1830; undated; undated ]
    [ (0, 1, none, [ 2 ]) ]
    [ 0 ];
  chk "born after 1850, mother dead in 1870"
    [ undated; (none, died 1870); (date ~prec:After 1850, NotDead) ]
    [ (0, 1, none, [ 2 ]) ]
    [ 0; 1; 2 ]

let test_contradictions () =
  chk "a known birth is not replaced by the relatives"
    [ undated; (none, died 1700); born 1990 ]
    [ (0, 1, none, [ 2 ]) ]
    [];
  chk "child of 1990 entered as born in 1890, sister of 1987"
    [ undated; undated; born 1890; born 1987 ]
    [ (0, 1, none, [ 2; 3 ]) ]
    [ 2 ];
  chk "same, parents married in 1985"
    [ undated; undated; born 1890 ]
    [ (0, 1, date 1985, [ 2 ]) ]
    [ 2 ];
  chk "born in 1990, entered as 1890, married in 2015"
    [ born 1890; undated; undated ]
    [ (0, 1, date 2015, [ 2 ]) ]
    [];
  chk "born in 1990, entered as 1890, of parents born in 1960"
    [ born 1960; born 1962; born 1890; undated; undated ]
    [ (0, 1, none, [ 2 ]); (2, 3, none, [ 4 ]) ]
    [];
  chk "dead in 1990, entered as 1890, father in 1950"
    [ (none, died 1890); undated; born 1950; undated ]
    [ (0, 1, none, [ 2; 3 ]) ]
    [];
  chk "loop"
    [ undated; undated; undated ]
    [ (0, 1, none, [ 2 ]); (2, 1, none, [ 0 ]) ]
    []

(* Status recorded for a person created in a form. *)
let test_new_person () =
  let chk msg ?(base_env = []) ?(baptism = none) birth expected =
    let conf = Geneweb.Config.{ empty with today; base_env } in
    (check bool) msg true
      (Geneweb.Update.infer_death conf ~birth ~baptism = expected)
  in
  chk "born in 1990" (date 1990) NotDead;
  chk "born in 1930" (date 1930) DontKnowIfDead;
  chk "born in 1850" (date 1850) OfCourseDead;
  chk "born after 1850" (date ~prec:After 1850) DontKnowIfDead;
  chk "baptised in 1850" none ~baptism:(date 1850) OfCourseDead;
  chk "no date" none DontKnowIfDead;
  chk "max_living_age=30" (date 1990)
    ~base_env:[ ("max_living_age", "30") ]
    DontKnowIfDead;
  chk "max_living_age=100" (date 1930)
    ~base_env:[ ("max_living_age", "100") ]
    NotDead

(* Children of a man dead in 1700 and of an unknown wife: unknown, alive without
   date, born after 1690 and alive, unknown with an empty death event, of course
   dead, unknown with a dated death event. The last two are left as they are. *)
let test_infer_deaths death text () =
  let persons =
    [
      (none, died 1700);
      undated;
      undated;
      (none, NotDead);
      (date ~prec:After 1690, NotDead);
      undated;
      (none, OfCourseDead);
      undated;
    ]
  in
  with_base persons [ (0, 1, none, [ 2; 3; 4; 5; 6; 7 ]) ] @@ fun base ->
  let gen i = Driver.gen_person_of_person (Driver.poi base (iper i)) in
  let death_event =
    {
      epers_name = Epers_Death;
      epers_date = none;
      epers_place = Driver.Istr.empty;
      epers_reason = Driver.Istr.empty;
      epers_note = Driver.Istr.empty;
      epers_src = Driver.Istr.empty;
      epers_witnesses = [||];
    }
  in
  Driver.patch_person base (iper 5) { (gen 5) with pevents = [ death_event ] };
  Driver.patch_person base (iper 7)
    { (gen 7) with pevents = [ { death_event with epers_date = date 1720 } ] };
  Driver.commit_patches base;
  let tally = Lifespan.tally () in
  Geneweb.Fixbase.infer_deaths ~today ~death tally (fun _ _ -> ()) base;
  Driver.commit_patches base;
  let set = [ 1; 2; 3; 4; 5 ] in
  (check bool) "status" true (List.for_all (fun i -> (gen i).death = death) set);
  (check bool) "others" true
    ((gen 6).death = OfCourseDead && (gen 7).death = DontKnowIfDead);
  (check string) "summary"
    ("5 persons set " ^ text ^ " (2 alive, 3 unknown until now)")
    (Lifespan.summary ~death tally);
  (check bool) "death event" true
    (List.for_all (fun i -> (gen i).pevents = [ death_event ]) set);
  let again = Lifespan.tally () in
  Geneweb.Fixbase.infer_deaths ~today ~death again (fun _ _ -> ()) base;
  (check int) "nothing left" 0 (Lifespan.total again)

let v =
  [
    ( "lifespan",
      [
        test_case "dead by its dates" `Quick test_dead_by_dates;
        test_case "presumed alive" `Quick test_presumed_alive;
        test_case "dead from its family" `Quick test_family;
        test_case "contradictory dates" `Quick test_contradictions;
        test_case "new person" `Quick test_new_person;
        test_case "Fixbase.infer_deaths" `Quick
          (test_infer_deaths DeadDontKnowWhen "dead");
        test_case "Fixbase.infer_deaths, of course dead" `Quick
          (test_infer_deaths OfCourseDead "of course dead");
      ] );
  ]
