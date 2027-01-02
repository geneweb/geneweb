open Def
module Driver = Geneweb_db.Driver
module Gutil = Geneweb_db.Gutil

type 'a event_name =
  | Pevent of 'a gen_pers_event_name
  | Fevent of 'a gen_fam_event_name

(*
   On ignore les événements personnalisés.
   Dans l'ordre de priorité :
     birth, baptism, ..., death, funeral, burial/cremation.
   Pour les évènements familiaux, cet ordre est envisageable :
     engage, PACS, marriage bann, marriage contract, marriage, ...,
     separate, divorce
*)
let compare_event_name name1 name2 =
  match (name1, name2) with
  | Pevent Epers_Birth, _ -> -1
  | _, Pevent Epers_Birth -> 1
  | Pevent Epers_PrivateBaptism, Pevent Epers_Baptism -> -1
  | Pevent Epers_Baptism, Pevent Epers_PrivateBaptism -> 1
  | ( Pevent Epers_Baptism,
      Pevent (Epers_Death | Epers_Funeral | Epers_Burial | Epers_Cremation) ) ->
      -1
  | ( Pevent (Epers_Death | Epers_Funeral | Epers_Burial | Epers_Cremation),
      Pevent Epers_Baptism ) ->
      1
  | ( Pevent Epers_Cremation,
      Pevent (Epers_Burial | Epers_UrnDeposit | Epers_AshesScattering) ) ->
      -1
  | ( Pevent (Epers_Burial | Epers_UrnDeposit | Epers_AshesScattering),
      Pevent Epers_Cremation ) ->
      1
  | ( Pevent
        ( Epers_Burial | Epers_Cremation | Epers_Exhumation | Epers_UrnDeposit
        | Epers_AshesScattering | Epers_Probate ),
      Pevent
        ( Epers_Burial | Epers_Cremation | Epers_Exhumation | Epers_UrnDeposit
        | Epers_AshesScattering | Epers_Probate ) ) ->
      0
  | ( Pevent
        ( Epers_Burial | Epers_Cremation | Epers_Exhumation | Epers_UrnDeposit
        | Epers_AshesScattering | Epers_Probate ),
      _ ) ->
      1
  | ( _,
      Pevent
        ( Epers_Burial | Epers_Cremation | Epers_Exhumation | Epers_UrnDeposit
        | Epers_AshesScattering | Epers_Probate ) ) ->
      -1
  | Pevent Epers_Funeral, _ -> 1
  | _, Pevent Epers_Funeral -> -1
  | Pevent Epers_Death, _ -> 1
  | _, Pevent Epers_Death -> -1
  | _ -> 0
(*TODO Fevent??*)

let life_events =
  [
    Epers_Birth;
    Epers_PrivateBaptism;
    Epers_Baptism;
    Epers_CivilBaptism;
    Epers_AdultBaptism;
    Epers_Death;
    Epers_Funeral;
    Epers_Cremation;
    Epers_Burial;
    Epers_Exhumation;
    Epers_UrnDeposit;
    Epers_AshesScattering;
    Epers_Probate;
  ]

let life_rank name =
  let rec loop i l =
    match l with
    | [] -> None
    | n :: l -> if n = name then Some i else loop (i + 1) l
  in
  loop 0 life_events

let compare_names name1 name2 =
  match (name1, name2) with
  | Pevent n1, Pevent n2 -> (
      match (life_rank n1, life_rank n2) with
      | Some r1, Some r2 -> Int.compare r1 r2
      | (Some _ | None), _ -> 0)
  | Pevent _, Fevent _ | Fevent _, (Pevent _ | Fevent _) ->
      compare_event_name name1 name2

let compare get_name get_date e1 e2 =
  match Date.cdate_to_gregorian_dmy_opt (get_date e1) with
  | None -> compare_names (get_name e1) (get_name e2)
  | Some d1 -> (
      match Date.cdate_to_gregorian_dmy_opt (get_date e2) with
      | None -> compare_names (get_name e1) (get_name e2)
      | Some d2 -> (
          match Date.compare_dmy_period d1 d2 with
          | 0 -> compare_names (get_name e1) (get_name e2)
          | x -> x))

let pevent_key e = Hasher.SHA256.(feeder_to_hasher (gen_pers_event iper istr)) e
let fevent_key e = Hasher.SHA256.(feeder_to_hasher (gen_fam_event iper istr)) e

let align ~name ~score l1 l2 =
  let a1 = Array.of_list l1 and a2 = Array.of_list l2 in
  let ranks a =
    let seen = Hashtbl.create 8 in
    Array.map
      (fun e ->
        let k = name e in
        let r = Option.value ~default:0 (Hashtbl.find_opt seen k) in
        Hashtbl.replace seen k (r + 1);
        r)
      a
  in
  let r1 = ranks a1 and r2 = ranks a2 in
  let candidates = ref [] in
  Array.iteri
    (fun i e1 ->
      Array.iteri
        (fun j e2 ->
          if name e1 = name e2 then
            candidates :=
              (-score e1 e2, abs (r1.(i) - r2.(j)), i, j) :: !candidates)
        a2)
    a1;
  let p1 = Array.make (Array.length a1) None in
  let p2 = Array.make (Array.length a2) None in
  List.iter
    (fun (_, _, i, j) ->
      if Option.is_none p1.(i) && Option.is_none p2.(j) then (
        p1.(i) <- Some j;
        p2.(j) <- Some i))
    (List.sort Stdlib.compare !candidates);
  let n2 = Array.length a2 in
  let removed = Array.make (n2 + 1) [] in
  let next = ref n2 in
  for i = Array.length a1 - 1 downto 0 do
    match p1.(i) with
    | Some j -> next := j
    | None -> removed.(!next) <- i :: removed.(!next)
  done;
  let with_removed j acc =
    List.fold_right (fun i acc -> (Some a1.(i), None) :: acc) removed.(j) acc
  in
  let acc = ref (with_removed n2 []) in
  for j = n2 - 1 downto 0 do
    acc :=
      with_removed j ((Option.map (Array.get a1) p2.(j), Some a2.(j)) :: !acc)
  done;
  !acc

let count_true l = List.fold_left (fun n b -> if b then n + 1 else n) 0 l

let align_pevents l1 l2 =
  align
    ~name:(fun e -> e.epers_name)
    ~score:(fun e1 e2 ->
      count_true
        [
          e1.epers_date = e2.epers_date;
          e1.epers_place = e2.epers_place;
          e1.epers_reason = e2.epers_reason;
          e1.epers_note = e2.epers_note;
          e1.epers_src = e2.epers_src;
          e1.epers_witnesses = e2.epers_witnesses;
        ])
    l1 l2

let align_fevents l1 l2 =
  align
    ~name:(fun e -> e.efam_name)
    ~score:(fun e1 e2 ->
      count_true
        [
          e1.efam_date = e2.efam_date;
          e1.efam_place = e2.efam_place;
          e1.efam_reason = e2.efam_reason;
          e1.efam_note = e2.efam_note;
          e1.efam_src = e2.efam_src;
          e1.efam_witnesses = e2.efam_witnesses;
        ])
    l1 l2

let sort_events get_name get_date events =
  List.stable_sort (fun e1 e2 -> compare get_name get_date e1 e2) events

let main_pevent_kind = function
  | Epers_Birth -> Some 0
  | Epers_Baptism -> Some 1
  | Epers_Death -> Some 2
  | Epers_Burial | Epers_Cremation -> Some 3
  | _ -> None

let attests_death name =
  match name with
  | Epers_Death | Epers_Funeral | Epers_Burial | Epers_Cremation
  | Epers_Exhumation | Epers_UrnDeposit | Epers_AshesScattering | Epers_Probate
    ->
      true
  | _ -> false

let relation_of_fevent_name = function
  | Efam_Marriage | Efam_CivilMarriage -> Some Married
  | Efam_NoMarriage -> Some NotMarried
  | Efam_Engage -> Some Engaged
  | Efam_NoMention -> Some NoMention
  | Efam_MarriageBann -> Some MarriageBann
  | Efam_MarriageContract -> Some MarriageContract
  | Efam_MarriageLicense -> Some MarriageLicense
  | Efam_PACS -> Some Pacs
  | Efam_Residence -> Some Residence
  | Efam_Divorce | Efam_Separated | Efam_Annulation | Efam_MarriageDispensation
  | Efam_Census | Efam_DivorceFiling | Efam_MarriageSettlement | Efam_Name _ ->
      None

let fevent_name_of_relation = function
  | Married | NoSexesCheckMarried -> Efam_Marriage
  | NotMarried | NoSexesCheckNotMarried -> Efam_NoMarriage
  | Engaged -> Efam_Engage
  | NoMention -> Efam_NoMention
  | MarriageBann -> Efam_MarriageBann
  | MarriageContract -> Efam_MarriageContract
  | MarriageLicense -> Efam_MarriageLicense
  | Pacs -> Efam_PACS
  | Residence -> Efam_Residence

let plain_relation = function
  | NoSexesCheckMarried -> Married
  | NoSexesCheckNotMarried -> NotMarried
  | r -> r

type 'a event_item =
  'a event_name
  * Adef.cdate
  * Driver.istr
  * Driver.istr
  * Driver.istr
  * (Driver.iper * witness_kind * Driver.istr) array
  * Driver.iper option

let events ?(auth = Util.authorized_age) conf base p =
  if not (auth conf base p) then []
  else
    let pevents =
      List.fold_right
        (fun evt events ->
          let name = Pevent evt.epers_name in
          let date = evt.epers_date in
          let place = evt.epers_place in
          let note = evt.epers_note in
          let src = evt.epers_src in
          let wl = evt.epers_witnesses in
          let x = (name, date, place, note, src, wl, None) in
          x :: events)
        (Driver.get_pevents p) []
    in
    let fevents =
      Array.fold_right
        (fun ifam fevents ->
          let fam = Driver.foi base ifam in
          let isp = Gutil.spouse (Driver.get_iper p) fam in
          let m_auth = auth conf base (Driver.poi base isp) in
          let fam_fevents =
            if m_auth then
              List.fold_right
                (fun evt fam_fevents ->
                  let name = Fevent evt.efam_name in
                  let date = evt.efam_date in
                  let place = evt.efam_place in
                  let note = evt.efam_note in
                  let src = evt.efam_src in
                  let wl = evt.efam_witnesses in
                  let x = (name, date, place, note, src, wl, Some isp) in
                  x :: fam_fevents)
                (Driver.get_fevents fam) []
            else []
          in
          fam_fevents @ fevents)
        (Driver.get_family p) []
    in
    pevents @ fevents

let is_dated (_, date, _, _, _, _, _) = Option.is_some (Date.od_of_cdate date)

let main_events conf base p =
  let events = events conf base p in
  let main kind =
    List.find_opt
      (function
        | Pevent name, _, _, _, _, _, _ -> main_pevent_kind name = Some kind
        | Fevent _, _, _, _, _, _, _ -> false)
      events
  in
  let dated kind =
    match main kind with Some e when is_dated e -> Some e | _ -> None
  in
  let undated name =
    let empty = Driver.Istr.empty in
    (Pevent name, Date.cdate_None, empty, empty, empty, [||], None)
  in
  let birth = Option.value ~default:(undated Epers_Birth) (main 0) in
  let births =
    match dated 1 with
    | None -> [ ("n", birth) ]
    | Some baptism when is_dated birth -> [ ("n", birth); ("b", baptism) ]
    | Some baptism -> [ ("nb", baptism) ]
  in
  let marriages =
    Array.to_list (Driver.get_family p)
    |> List.filter_map (fun ifam ->
        let fam = Driver.foi base ifam in
        let spouse = Some (Gutil.spouse (Driver.get_iper p) fam) in
        let date = Driver.get_marriage fam in
        List.find_opt
          (function
            | Fevent name, d, _, _, _, _, isp ->
                isp = spouse && d = date
                && Option.is_some (relation_of_fevent_name name)
            | Pevent _, _, _, _, _, _, _ -> false)
          events)
    |> List.filter is_dated
    |> List.map (fun e -> ("m", e))
  in
  let death =
    match (main 2, Driver.get_death p) with
    | None, (Death _ | DeadYoung | DeadDontKnowWhen) ->
        Some (undated Epers_Death)
    | death, _ -> death
  in
  let deaths =
    match (death, dated 3) with
    | None, None -> []
    | Some death, None -> [ ("d", death) ]
    | Some death, Some burial when is_dated death ->
        [ ("d", death); ("s", burial) ]
    | _, Some burial -> [ ("ds", burial) ]
  in
  if Util.authorized_age conf base p then
    List.concat [ births; marriages; deaths ]
  else []

let kin_events conf base p =
  let self = Driver.get_iper p in
  let families ip = Array.to_list (Driver.get_family (Driver.poi base ip)) in
  let children ifam =
    Array.to_list (Driver.get_children (Driver.foi base ifam))
  in
  let events ?but kin ip =
    let relative = Util.pget conf base ip in
    main_events conf base relative
    |> List.filter_map (fun (kind, ((_, _, _, _, _, _, isp) as e)) ->
        let blood = kin = "sibling" || kin = "child" in
        if
          (Option.is_some isp && isp = but)
          || (kind = "n" && (not blood) && not (is_dated e))
        then None
        else Some (kin, kind, relative, e))
  in
  let of_parents =
    match Driver.get_parents p with
    | None -> []
    | Some ifam ->
        let fam = Driver.foi base ifam in
        let father = Driver.get_father fam in
        let mother = Driver.get_mother fam in
        let siblings =
          List.rev_append (families father) (families mother)
          |> List.sort_uniq Stdlib.compare
          |> List.concat_map children
          |> List.filter (fun ip -> ip <> self)
        in
        List.concat
          [
            events "parent" father;
            events ~but:father "parent" mother;
            List.concat_map (events "sibling") siblings;
          ]
  in
  let spouses =
    families self
    |> List.map (fun ifam -> Gutil.spouse self (Driver.foi base ifam))
    |> List.sort_uniq Stdlib.compare
  in
  List.concat
    [
      of_parents;
      List.concat_map (events ~but:self "spouse") spouses;
      List.concat_map (events "child")
        (List.concat_map children (families self));
    ]

let last_day =
  Date.cdate_of_date
    (Adef.Dgreg
       ( { Adef.day = 31; month = 12; year = 9999; prec = Sure; delta = 0 },
         Dgregorian ))

let sorted_events ?auth conf base p =
  let events = events ?auth conf base p in
  let ends_life = function Pevent n -> attests_death n | Fevent _ -> false in
  let life_end =
    List.fold_left
      (fun first (name, date, _, _, _, _, _) ->
        match Date.cdate_to_gregorian_dmy_opt date with
        | Some d when ends_life name -> (
            match first with
            | Some (_, d0) when Date.compare_dmy_period d0 d <= 0 -> first
            | Some _ | None -> Some (date, d))
        | Some _ | None -> first)
      None events
    |> Option.fold ~none:last_day ~some:fst
  in
  let birth = Driver.get_birth p in
  let birth_dmy = Date.cdate_to_gregorian_dmy_opt birth in
  (* An end-of-life event can never precede the birth: clamp its sort key to
     the birth date, so that rounding (partial / non-Gregorian dates) or a
     data error cannot put the death before the birth, e.g. for a stillborn
     child.  Only the sort key changes; the displayed date stays the same. *)
  let clamp name d =
    match (name, birth_dmy, Date.cdate_to_gregorian_dmy_opt d) with
    | ( Pevent
          ( Epers_Death | Epers_Funeral | Epers_Burial | Epers_Cremation
          | Epers_Exhumation | Epers_UrnDeposit | Epers_AshesScattering
          | Epers_Probate ),
        Some b,
        Some dd )
      when Date.compare_dmy_period dd b < 0 ->
        birth
    | _ -> d
  in
  let anchored, _, _, _ =
    List.fold_left
      (fun (l, src, prev, ended) ((name, date, _, _, _, _, isp) as e) ->
        let prev = if src = Some isp then prev else Date.cdate_None in
        let d =
          match Date.cdate_to_gregorian_dmy_opt date with
          | Some _ -> date
          | None when ends_life name && not ended -> life_end
          | None -> prev
        in
        ((clamp name d, e) :: l, Some isp, d, ended || ends_life name))
      ([], None, Date.cdate_None, false)
      events
  in
  List.rev anchored
  |> List.stable_sort (compare (fun (_, (n, _, _, _, _, _, _)) -> n) fst)
  |> List.map snd

let any_baptism p =
  let blank (d, pl) = d = Date.cdate_None && Driver.Istr.is_empty pl in
  let baptism = (Driver.get_baptism p, Driver.get_baptism_place p) in
  let of_name name =
    List.find_map
      (fun e ->
        let x = (e.epers_date, e.epers_place) in
        if e.epers_name = name && not (blank x) then Some x else None)
      (Driver.get_pevents p)
  in
  if not (blank baptism) then baptism
  else
    match of_name Epers_PrivateBaptism with
    | Some x -> x
    | None -> Option.value (of_name Epers_CivilBaptism) ~default:baptism
