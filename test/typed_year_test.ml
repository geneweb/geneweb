(* Update.reconstitute_date: the precisions typed in the year field. *)

open Alcotest
open Geneweb

let date y =
  let env = [ ("d_yyyy", Mutil.encode y); ("d_mm", Adef.encoded "") ] in
  match Update.reconstitute_date Config.{ empty with env } "d" with
  | Some (Adef.Dgreg (d, _)) -> (
      let y = string_of_int d.Adef.year in
      match d.Adef.prec with
      | Adef.Sure -> y
      | Adef.About -> "about " ^ y
      | Adef.Maybe -> "maybe " ^ y
      | Adef.Before -> "before " ^ y
      | Adef.After -> "after " ^ y
      | Adef.OrYear d2 -> Printf.sprintf "%s or %d" y d2.Adef.year2
      | Adef.YearInt d2 -> Printf.sprintf "%s to %d" y d2.Adef.year2)
  | Some (Adef.Dtext _) -> "text"
  | None -> "none"

let test_typed_year () =
  List.iter
    (fun (expected, typed) ->
      List.iter (fun y -> (check string) y expected (date y)) typed)
    [
      ("1789", [ "1789"; " 1789 " ]);
      ("-50", [ "-50" ]);
      ("about 1789", [ "/1789/"; "//1789"; "~1789"; "1787 + 2"; "1791-2" ]);
      ("maybe 1789", [ "?1789"; ".1789"; "1789?" ]);
      ("before 1789", [ "/1789"; "<1789" ]);
      ("after 1789", [ "1789/"; ">1789" ]);
      ("1789 or 1791", [ "1789/1791"; "1789 / 1791" ]);
      ("1787 to 1789", [ "1787..1789"; "1787.1789" ]);
      ("none", [ ""; "?"; "/"; "-"; "+"; "p"; "1900-1905"; "1787 2" ]);
      ("none", [ "1789 1791"; "1789/12/1791" ]);
    ]

let v = [ ("typed-year", [ test_case "precisions" `Quick test_typed_year ]) ]
