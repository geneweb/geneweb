open Alcotest

let dmy year month day = { Adef.day; month; year; prec = Adef.Sure; delta = 0 }
let strings l = List.map StatsGrowth.to_string l

let test_parse () =
  (check (list string))
    "items, separators and comments"
    [ "2010:100"; "2015-06:200"; "2020-01-05:300"; "2024-02-29:400" ]
    (strings
       (StatsGrowth.parse
          "2010:100, 2015-06:200;2020-1-5:300 # 2021:9\n\
           2024-02-29:400\r\n\
           bad:1 1999-13:4 2000-00:1 2023-02-29:5 0x10:3 2001:-4 2002:1_0"))

let test_record () =
  let lines = [ "# measures"; "2026-12-01:1000" ] in
  (check (option (list string)))
    "appended"
    (Some [ "# measures"; "2026-12-01:1000"; "2026-12-04:1010" ])
    (StatsGrowth.record ~today:(dmy 2026 12 4) ~count:1010 lines);
  (check (option (list string)))
    "replaced"
    (Some [ "# measures"; "2026-12-01:1005" ])
    (StatsGrowth.record ~today:(dmy 2026 12 1) ~count:1005 lines);
  (check (option (list string)))
    "unchanged" None
    (StatsGrowth.record ~today:(dmy 2026 12 1) ~count:1000 lines)

let test_rate () =
  let points =
    StatsGrowth.parse
      "2026-11-04:900 2026-11-27:980 2026-11-30:990 2026-12-01:1000"
  in
  let rate days =
    StatsGrowth.rate ~days ~today:(dmy 2026 12 4) ~count:1010 points
  in
  (check (option int)) "week" (Some 30) (rate 7);
  (check (option int)) "month" (Some 110) (rate 30);
  (check (option int)) "year" None (rate 365)

let test_update () =
  let dir = "stats_growth_test" in
  (try Sys.remove (Filename.concat dir StatsGrowth.file_name)
   with Sys_error _ -> ());
  let update count day seed =
    strings (StatsGrowth.update ~dir ~seed ~today:(dmy 2026 12 day) ~count)
  in
  (check (list string))
    "seeded"
    [ "2018:100"; "2020:500"; "2026-12-04:1010" ]
    (update 1010 4 (Some "2020:500 2018:100"));
  (check (list string))
    "same day"
    [ "2018:100"; "2020:500"; "2026-12-04:1012" ]
    (update 1012 4 (Some "2030:1"));
  (check (list string))
    "next day"
    [ "2018:100"; "2020:500"; "2026-12-04:1012"; "2026-12-05:1020" ]
    (update 1020 5 None)

let v =
  [
    ( "stats-growth",
      [
        test_case "parse" `Quick test_parse;
        test_case "record" `Quick test_record;
        test_case "rate" `Quick test_rate;
        test_case "update" `Quick test_update;
      ] );
  ]
