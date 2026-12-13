open Alcotest
open Def
module Driver = Geneweb_db.Driver
module ConsangIndex = Geneweb_db.ConsangIndex

let empty_string = 0
let quest_string = 1
let ascend parents = { Driver.no_ascend with Def.parents }
let descend children = { Def.children }
let union family = { Def.family }
let couple a b = Adef.couple a b

let person i =
  { (Mutil.empty_person empty_string quest_string) with occ = i; key_index = i }

let family i = { (Mutil.empty_family empty_string) with fam_index = i }
let iper i = Driver.Iper.of_string (string_of_int i)
let ifam i = Driver.Ifam.of_string (string_of_int i)

let consang base i =
  Option.value ~default:0. (Driver.consanguinity base (iper i))

(* g and h are the parents of c, p and q of s, c and s of k. g then gets p
   and q as parents, committed as gwd does: its consanguinity is set to
   unknown, not that of its descendants. s becomes the aunt of c: k is
   consanguineous. *)
let test_descendants () =
  Logs.set_reporter (Logs.format_reporter ());
  Logs.set_level (Some Logs.Warning);
  let g, h, c, p, q, s, k = (0, 1, 2, 3, 4, 5, 6) in
  let persons = Array.init 7 person in
  let ascends =
    [|
      ascend None;
      ascend None;
      ascend (Some 0);
      ascend None;
      ascend None;
      ascend (Some 1);
      ascend (Some 2);
    |]
  in
  let unions =
    [|
      union [| 0 |];
      union [| 0 |];
      union [| 2 |];
      union [| 1 |];
      union [| 1 |];
      union [| 2 |];
      union [||];
    |]
  in
  let families = Array.init 3 family in
  let couples = [| couple g h; couple p q; couple c s |] in
  let descends = [| descend [| c |]; descend [| s |]; descend [| k |] |] in
  let strings = [| ""; "?" |] in
  let base_notes =
    { nread = (fun _ _ -> ""); norigin_file = ""; efiles = (fun () -> []) }
  in
  let data =
    ( (persons, ascends, unions),
      (families, couples, descends),
      strings,
      base_notes )
  in
  Driver.make "consang_all_base" [] data @@ fun base ->
  ignore
    (ConsangAll.compute ~verbosity:0 base true : (float * Driver.iper) option);
  (check (float 0.)) "k before" 0. (consang base k);
  Driver.patch_ascend base (iper g)
    { parents = Some (ifam 1); consang = Adef.no_consang };
  Driver.patch_descend base (ifam 1) (descend [| iper s; iper g |]);
  Driver.commit_patches base;
  (check int) "journal" 1 (Driver.consang_pending base);
  (check bool) "g outdated" true
    ((Driver.consang_index base (iper g)).ConsangIndex.consang
   = ConsangIndex.Outdated);
  ignore
    (ConsangAll.compute ~verbosity:0 base false : (float * Driver.iper) option);
  (check int) "journal done" 0 (Driver.consang_pending base);
  (check bool) "index dated" true (Driver.consang_stamp base <> None);
  (check (float 1e-6)) "k, descendant of the changed g" 0.125 (consang base k);
  (check (float 0.)) "g" 0. (consang base g);
  ignore
    (ConsangAll.compute ~verbosity:0 base true : (float * Driver.iper) option);
  (check (float 1e-6)) "k from scratch" 0.125 (consang base k)

let v =
  [
    ( "consang-all",
      [
        test_case "descendants of a person whose parents changed" `Quick
          test_descendants;
      ] );
  ]
