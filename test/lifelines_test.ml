open Alcotest

let sdn ?(day = 1) ?(month = 1) year =
  Date.to_sdn ~from:Adef.Dgregorian
    { Adef.day; month; year; prec = Sure; delta = 0 }

let whole_year y = (sdn y, sdn ~day:31 ~month:12 y)
let unknown = (min_int, max_int)

let test_position () =
  let chk msg interval expected =
    (check (option (pair int bool))) msg expected (Lifelines.position interval)
  in
  let day = sdn ~day:22 ~month:2 1915 in
  chk "day" (day, day) (Some (day, true));
  chk "before 1849" (min_int, sdn 1849 - 1) (Some (sdn 1849 - 1, false));
  chk "after 1849" (sdn 1850, max_int) (Some (sdn 1850, false));
  chk "no date" unknown None;
  (match Lifelines.position (whole_year 1852) with
  | Some (sdn, true) -> (check (float 0.01)) "year" 1852.5 (Lifelines.year sdn)
  | Some (_, false) | None -> fail "1852 is exact to the year");
  match Lifelines.position (sdn 1850, sdn ~day:31 ~month:12 1859) with
  | Some (_, exact) -> (check bool) "between 1850 and 1859" false exact
  | None -> fail "between 1850 and 1859 has a position"

let test_life () =
  let chk msg ~born ~died seen expected =
    let life = Lifelines.life ~born ~died seen in
    let year sdn = int_of_float (Lifelines.year sdn) in
    let bound sdn =
      if sdn = min_int || sdn = max_int then None else Some (year sdn)
    in
    (check (option (pair (pair (option int) int) (pair int (option int)))))
      msg expected
      (Option.map
         (fun { Lifelines.first; from; upto; last } ->
           ((bound first, year from), (year upto, bound last)))
         life)
  in
  let y = whole_year in
  chk "known" ~born:(y 1852) ~died:(y 1942) []
    (Some ((Some 1852, 1852), (1942, Some 1942)));
  chk "same year" ~born:(y 1940) ~died:(y 1940) []
    (Some ((Some 1940, 1940), (1940, Some 1940)));
  chk "no death" ~born:(y 1850) ~died:unknown
    [ y 1880; y 1890; y 1885 ]
    (Some ((Some 1850, 1850), (1890, None)));
  chk "no birth" ~born:unknown ~died:(y 1900)
    [ y 1880; y 1870 ]
    (Some ((None, 1870), (1900, Some 1900)));
  chk "only children" ~born:unknown ~died:unknown
    [ y 1880; y 1870 ]
    (Some ((None, 1870), (1880, None)));
  chk "dead before 1849, a child in 1830" ~born:unknown
    ~died:(min_int, sdn 1849 - 1)
    [ y 1830 ]
    (Some ((None, 1830), (1830, Some 1848)));
  chk "born between 1840 and 1859"
    ~born:(sdn 1840, sdn ~day:31 ~month:12 1859)
    ~died:(y 1900) []
    (Some ((Some 1840, 1859), (1900, Some 1900)));
  chk "a child after the death" ~born:(y 1800) ~died:(y 1850)
    [ y 1880 ]
    (Some ((Some 1800, 1800), (1850, Some 1850)));
  chk "no date" ~born:unknown ~died:unknown [] None

let test_birth () =
  let chk msg ~born expected =
    match Lifelines.life ~born ~died:(whole_year 1900) [ whole_year 1880 ] with
    | None -> fail msg
    | Some life ->
        (check int) msg expected
          (int_of_float (Lifelines.year (Lifelines.birth life)))
  in
  chk "known" ~born:(whole_year 1852) 1852;
  chk "between 1840 and 1859" ~born:(sdn 1840, sdn ~day:31 ~month:12 1859) 1849;
  chk "unknown" ~born:unknown 1880

let test_year () =
  let chk msg expected sdn =
    (check (float 0.001)) msg expected (Lifelines.year sdn)
  in
  chk "first day" 1852. (sdn 1852);
  chk "last day" 1852.99 (sdn ~day:31 ~month:12 1852);
  chk "first of July" 1852.5 (sdn ~month:7 1852)

let v =
  [
    ( "lifelines",
      [
        test_case "Lifelines.position" `Quick test_position;
        test_case "Lifelines.life" `Quick test_life;
        test_case "Lifelines.birth" `Quick test_birth;
        test_case "Lifelines.year" `Quick test_year;
      ] );
  ]
