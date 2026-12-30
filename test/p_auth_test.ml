open Alcotest
open Def
open Geneweb
module Driver = Geneweb_db.Driver
module Collection = Geneweb_db.Collection

let date ?(prec = Adef.Sure) y =
  Date.cdate_of_od
    (Some
       (Adef.Dgreg
          ({ day = 0; month = 0; year = y; prec; delta = 0 }, Dgregorian)))

let died ?prec y = Death (Unspecified, date ?prec y)

(* A visitor, today 1 January 2026, with 100 years everywhere. *)
let visitor =
  Config.
    {
      empty with
      private_years = 100;
      private_months_death = 1200;
      private_years_marriage = 100;
      today = { Adef.day = 1; month = 1; year = 2026; prec = Sure; delta = 0 };
    }

let pierre = 0
let marie = 1
let jean = 2
let paul = 3
let anne = 4
let luc = 5
let louis = 6
let rose = 7
let marc = 8
let henri = 9
let claire = 10
let eve = 11

(* fam 0: Pierre (died 1700) x Marie (undated): Jean (undated), Eve (born
   1990). fam 1: Paul x Anne (undated): Luc (born 1850). fam 2: Louis
   (undated) x Rose (died after 1700). fam 3: Henri (died 1950) x Claire
   (undated): Marc (undated). *)
let with_base k =
  let persons =
    [|
      (pierre, Date.cdate_None, died 1700);
      (marie, Date.cdate_None, DontKnowIfDead);
      (jean, Date.cdate_None, DontKnowIfDead);
      (paul, Date.cdate_None, DontKnowIfDead);
      (anne, Date.cdate_None, DontKnowIfDead);
      (luc, date 1850, DontKnowIfDead);
      (louis, Date.cdate_None, DontKnowIfDead);
      (rose, Date.cdate_None, died ~prec:After 1700);
      (marc, Date.cdate_None, DontKnowIfDead);
      (henri, Date.cdate_None, died 1950);
      (claire, Date.cdate_None, DontKnowIfDead);
      (eve, date 1990, DontKnowIfDead);
    |]
    |> Array.map (fun (occ, birth, death) ->
        {
          (Mutil.empty_person 0 1) with
          key_index = occ;
          first_name = 2;
          surname = 3;
          occ;
          birth;
          death;
        })
  in
  let spouses =
    [| (pierre, marie); (paul, anne); (louis, rose); (henri, claire) |]
  in
  let children = [| [| jean; eve |]; [| luc |]; [||]; [| marc |] |] in
  let nfam = Array.length spouses in
  let families = List.init nfam Fun.id in
  let n = Array.length persons in
  let data =
    ( ( persons,
        Array.init n (fun i ->
            {
              Driver.no_ascend with
              parents =
                List.find_opt (fun f -> Array.mem i children.(f)) families;
            }),
        Array.init n (fun i ->
            {
              family =
                Array.of_list
                  (List.filter
                     (fun f -> fst spouses.(f) = i || snd spouses.(f) = i)
                     families);
            }) ),
      ( Array.init nfam (fun i -> { (Mutil.empty_family 0) with fam_index = i }),
        Array.map (fun (f, m) -> Adef.couple f m) spouses,
        Array.map (fun children -> { Def.children }) children ),
      [| ""; "?"; "Jean"; "TEST" |],
      { nread = (fun _ _ -> ""); norigin_file = ""; efiles = (fun () -> []) } )
  in
  Driver.make "p_auth_base" [] data k

let iper i = Driver.Iper.of_string (string_of_int i)

let check_visible base msg i expected =
  (check bool) msg expected
    (GWPARAM.p_auth visitor base (Driver.poi base (iper i)))

let test_undated_from_relatives () =
  with_base @@ fun base ->
  let chk = check_visible base in
  chk "died more than private_months_death ago" pierre true;
  chk "spouse died long ago" marie true;
  chk "parent died long ago" jean true;
  chk "dated child" paul true;
  chk "dated child, other parent" anne true;
  chk "own birth" luc true;
  chk "a known birth is not replaced by the relatives" eve false

let test_after_proves_nothing () =
  with_base @@ fun base ->
  let chk = check_visible base in
  chk "died after a date" rose false;
  chk "spouse died after a date" louis false

let test_recent_relatives () =
  with_base @@ fun base ->
  let chk = check_visible base in
  chk "died recently" henri false;
  chk "spouse died recently" claire false;
  chk "parent died recently" marc false

(* Alive hides an undated person, which public_if_no_date shows otherwise. *)
let test_undated_alive () =
  with_base @@ fun base ->
  let visitor = { visitor with public_if_no_date = true } in
  let chk msg death expected =
    let p = Driver.gen_person_of_person (Driver.poi base (iper marc)) in
    Driver.patch_person base (iper marc) { p with death };
    (check bool) msg expected
      (GWPARAM.p_auth visitor base (Driver.poi base (iper marc)))
  in
  chk "unknown status" DontKnowIfDead true;
  chk "dead" DeadDontKnowWhen true;
  chk "alive" NotDead false

let test_is_public_is_visitor_view () =
  with_base @@ fun base ->
  let wizard = { visitor with wizard = true; friend = true } in
  Collection.iter
    (fun p ->
      let i = string_of_int (Driver.Iper.hash (Driver.get_iper p)) in
      (check bool) ("is_public " ^ i)
        (GWPARAM.p_auth ~view:GWPARAM.As_visitor visitor base p)
        (Util.is_public wizard base p))
    (Driver.persons base)

(* Eve, born in 1990, is alive; Henri is the user. *)
let test_semi_public () =
  with_base @@ fun base ->
  let visitor = { visitor with semi_public = true } in
  let friend = { visitor with friend = true; user_iper = Some (iper henri) } in
  let consenting = { friend with consent = true } in
  let chk who conf access ~data ~names ~sources =
    let p = Driver.gen_person_of_person (Driver.poi base (iper eve)) in
    Driver.patch_person base (iper eve) { p with access };
    let p = Driver.poi base (iper eve) in
    let msg what =
      Printf.sprintf "%s, %s, %s" who (Util.access_status p) what
    in
    (check bool) (msg "data") data (GWPARAM.p_auth conf base p);
    (check bool) (msg "names") names (GWPARAM.p_auth_sp conf base p);
    (check bool) (msg "sources") sources (GWPARAM.p_auth_src conf base p)
  in
  let all = chk ~data:true ~names:true ~sources:true in
  let nothing = chk ~data:false ~names:false ~sources:false in
  all "consenting friend" consenting SemiPublic;
  chk "consenting friend" consenting IfTitles ~data:false ~names:true
    ~sources:true;
  nothing "consenting friend" consenting Private;
  chk "other friend" friend SemiPublic ~data:false ~names:true ~sources:false;
  chk "other friend" friend IfTitles ~data:false ~names:true ~sources:false;
  nothing "other friend" friend Private;
  nothing "visitor" visitor SemiPublic;
  nothing "visitor" visitor IfTitles;
  nothing "visitor" visitor Private;
  all "wizard" { visitor with wizard = true } Private;
  (check bool) "a friend sees himself" true
    (GWPARAM.p_auth friend base (Driver.poi base (iper henri)));
  (* the links tell the names only to those who see them *)
  chk "other friend" friend IfTitles ~data:false ~names:true ~sources:false;
  let by_key conf =
    let conf = { conf with Config.access_by_key = true } in
    Util.accessible_by_key conf base (Driver.poi base (iper eve)) "jean" "test"
  in
  (check bool) "key in the links of a friend" true (by_key friend);
  (check bool) "no key in the links of a visitor" false (by_key visitor)

let dmy ?(day = 0) ?(month = 0) year =
  { Adef.day; month; year; prec = Adef.Sure; delta = 0 }

(* Today 15 March 2026, visible more than one month after the death. *)
let test_months_after_death () =
  let today = dmy ~day:15 ~month:3 2026 in
  let chk msg expected d =
    (check bool) msg expected
      (Date.strictly_after_months (Date.time_elapsed d today) 1)
  in
  chk "died 14 February: a month and a day" true (dmy ~day:14 ~month:2 2026);
  chk "died 15 February: a month exactly" false (dmy ~day:15 ~month:2 2026);
  chk "died 20 February" false (dmy ~day:20 ~month:2 2026);
  chk "died in January" true (dmy ~month:1 2026);
  chk "died in February" false (dmy ~month:2 2026);
  chk "died in 2026" false (dmy 2026);
  chk "died in 2025" true (dmy 2025)

(* 12 * y months is the former rule of private_years_death = y. *)
let test_months_as_years () =
  let more_years a y =
    a.Adef.year > y || (a.year = y && (a.month > 0 || a.day > 0))
  in
  for y = 0 to 2 do
    for year = 0 to 3 do
      for month = 0 to 11 do
        for day = 0 to 30 do
          let a = { (dmy ~day ~month year) with prec = Adef.Sure } in
          (check bool)
            (Printf.sprintf "%d years, %d/%d/%d" y day month year)
            (more_years a y)
            (Date.strictly_after_months a (12 * y))
        done
      done
    done
  done

let v =
  [
    ( "p-auth",
      [
        test_case "undated person, dated relatives" `Quick
          test_undated_from_relatives;
        test_case "an \"after\" date proves nothing" `Quick
          test_after_proves_nothing;
        test_case "recent relatives prove nothing" `Quick test_recent_relatives;
        test_case "undated, shown unless alive" `Quick test_undated_alive;
        test_case "is_public is the view of a visitor" `Quick
          test_is_public_is_visitor_view;
        test_case "semi-public" `Quick test_semi_public;
        test_case "visible some months after the death" `Quick
          test_months_after_death;
        test_case "private_months_death = 12 * private_years_death" `Quick
          test_months_as_years;
      ] );
  ]
