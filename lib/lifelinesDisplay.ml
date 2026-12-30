open Config
open Def
module Driver = Geneweb_db.Driver
module Gutil = Geneweb_db.Gutil
module Iper = Driver.Iper

type relative = {
  kinship : string;
  collateral : bool;
  generation : int;
  relative : Driver.iper option;
}

let degree conf = Cousins.degree_of_env conf ~default:3
let sex_index p = Util.index_of_sex (Driver.get_sex p)

(* {1 Relatives} *)

let adopted_children base p =
  Array.fold_left
    (fun l ifam ->
      List.rev_append (Perso.adopted_children base (Driver.foi base ifam)) l)
    (Perso.sole_adopted_children base p)
    (Driver.get_family p)

let parents base p =
  Option.map
    (fun ifam ->
      let fam = Driver.foi base ifam in
      (Driver.get_father fam, Driver.get_mother fam))
    (Driver.get_parents p)

let is_natural_child base p ip =
  match parents base p with
  | Some (fa, mo) -> fa = ip || mo = ip
  | None -> false

let blood_kinship conf base root p ~half up down_br =
  let down = List.length down_br in
  let adoptive () =
    Util.transl_nth conf "adoptive son/adoptive daughter/adoptive child"
      (sex_index p)
  in
  let label () =
    RelationDisplay.kinship_label conf (Driver.get_sex p) ~half up down
  in
  match down_br with
  | [] when up = 0 -> Util.transl_nth conf "him/her" (sex_index root)
  | parent :: _ when not (is_natural_child base p parent) ->
      if up + down = 1 then adoptive ()
      else Printf.sprintf "%s (%s)" (label ()) (adoptive ())
  | [] | _ :: _ -> label ()

let relative_of_link conf base root ip ((_, down_br, relative) as link) =
  let up, down = CousinsDisplay.generations link in
  let p = Util.pget conf base ip in
  let blood = Option.fold ~none:p ~some:(Util.pget conf base) relative in
  let half =
    up = 1 && down = 1 && Driver.get_parents blood <> Driver.get_parents root
  in
  let kinship = blood_kinship conf base root blood ~half up down_br in
  let kinship =
    if relative = None then kinship
    else
      let spouse = Util.transl_nth conf "the spouse" (sex_index p) in
      let by_marriage label =
        (label conf (Driver.get_sex p) (Driver.get_sex root)
          : Adef.safe_string
          :> string)
      in
      match (up, down) with
      | 0, 0 -> spouse
      | 0, 1 -> by_marriage RelationDisplay.child_in_law_label
      | 1, 1 when not half -> by_marriage RelationDisplay.brother_in_law_label
      | _ -> Util.transl_a_of_gr_eq_gen_lev conf spouse kinship kinship
  in
  { kinship; collateral = up > 0 && down > 0; generation = down - up; relative }

(* The parents of its spouses and its adoptive parents are not in
   [CousinsDisplay.relatives]. *)
let add_other_parents conf base root set =
  let add ?relative label set ip =
    if Iper.Map.mem ip set then set
    else
      let kinship = label (Util.pget conf base ip) in
      Iper.Map.add ip
        { kinship; collateral = false; generation = -1; relative }
        set
  in
  let in_law p =
    (RelationDisplay.parent_in_law_label conf (Driver.get_sex root)
       (Driver.get_sex p)
      :> string)
  in
  let adoptive p =
    (Util.relation_type_text conf Adoption (sex_index p) :> string)
  in
  let set =
    Array.fold_left
      (fun set ifam ->
        let fam = Driver.foi base ifam in
        let spouse = Gutil.spouse (Driver.get_iper root) fam in
        match parents base (Util.pget conf base spouse) with
        | Some (fa, mo) ->
            let add set ip = add ~relative:spouse in_law set ip in
            add (add set fa) mo
        | None -> set)
      set (Driver.get_family root)
  in
  List.fold_left
    (fun set r ->
      if r.r_type = Adoption then
        List.fold_left
          (fun set ip -> add adoptive set ip)
          set
          (List.filter_map Fun.id [ r.r_fath; r.r_moth ])
      else set)
    set (Driver.get_rparents root)

let relatives conf base root =
  CousinsDisplay.relatives ~adopted:(adopted_children base) conf base root
    ~level:(Cousins.max_cousin_level conf)
    ~max_deg:(degree conf)
  |> Iper.Map.mapi (relative_of_link conf base root)
  |> add_other_parents conf base root
  |> Iper.Map.filter (fun ip _ ->
      not (Util.is_empty_name (Util.pget conf base ip)))

(* {1 Lives} *)

let is_dated cd = Lifespan.interval cd <> (min_int, max_int)

let birth p =
  let cd = Driver.get_birth p in
  if is_dated cd then cd else fst (Event.any_baptism p)

let death p =
  match Driver.get_death p with
  | Death (_, cd) when is_dated cd -> cd
  | Death _ | NotDead | DeadYoung | DeadDontKnowWhen | DontKnowIfDead
  | OfCourseDead -> (
      match Driver.get_burial p with
      | Buried cd | Cremated cd -> cd
      | UnknownBurial -> Date.cdate_None)

let visible_children conf base fam =
  Driver.get_children fam |> Array.to_list
  |> List.filter_map (fun ip ->
      let child = Util.pget conf base ip in
      if Util.authorized_age conf base child then Some child else None)

(* The unions whose dates may be shown, with the spouse. *)
let visible_unions conf base p =
  Driver.get_family p |> Array.to_list
  |> List.filter_map (fun ifam ->
      let fam = Driver.foi base ifam in
      let spouse = Util.pget conf base (Gutil.spouse (Driver.get_iper p) fam) in
      if Util.authorized_age conf base spouse then Some (fam, spouse) else None)

let life conf base p =
  if not (Util.authorized_age conf base p) then None
  else
    let today = Date.to_sdn ~from:Adef.Dgregorian conf.today in
    let died =
      let cd = death p in
      if is_dated cd then Lifespan.interval cd
      else
        match Driver.get_death p with
        | NotDead -> (today, today)
        | DontKnowIfDead
          when Update.presumed_alive conf ~birth:(Driver.get_birth p)
                 ~baptism:(Driver.get_baptism p) ->
            (min_int, today)
        | DontKnowIfDead | Death _ | DeadYoung | DeadDontKnowWhen | OfCourseDead
          ->
            (min_int, max_int)
    in
    let marriages =
      List.map
        (fun (fam, _) -> Lifespan.interval (Driver.get_marriage fam))
        (visible_unions conf base p)
    in
    let seen =
      Array.fold_left
        (fun l ifam ->
          List.fold_left
            (fun l child -> Lifespan.interval (birth child) :: l)
            l
            (visible_children conf base (Driver.foi base ifam)))
        marriages (Driver.get_family p)
    in
    Lifelines.life ~born:(Lifespan.interval (birth p)) ~died seen

let age conf p =
  let known date =
    match date with
    | Some (Adef.Dgreg (({ Adef.prec = Sure | About | Maybe; _ } as d), cal)) ->
        Some (Date.approx_gregorian ~from:cal d)
    | Some (Adef.Dgreg _ | Adef.Dtext _) | None -> None
  in
  let birth, death, _ = Gutil.get_birth_death_date p in
  match (known birth, known death) with
  | Some b, Some d when b <> d ->
      (DateDisplay.string_of_age conf (Date.time_elapsed b d) :> string)
  | Some b, None when Driver.get_death p = NotDead ->
      let symbol =
        List.assoc_opt "birth_symbol" conf.base_env |> Option.value ~default:"°"
      in
      Printf.sprintf "%s %s" symbol
        (DateDisplay.string_of_age conf (Date.time_elapsed b conf.today)
          :> string)
  | _ -> ""

(* {1 JSON} *)

let name conf base p = (Util.gen_person_text ~html:false conf base p :> string)
let year_json sdn = `Float (Lifelines.year sdn)

let year_of_cdate cd =
  match Date.cdate_to_gregorian_dmy_opt cd with
  | Some d -> `Int d.Adef.year
  | None -> `Null

let life_json life =
  match life with
  | None -> `Null
  | Some { Lifelines.first; from; upto; last } ->
      `List
        [
          (if first = min_int then `Null else year_json first);
          year_json from;
          year_json upto;
          (if last = max_int then `Null else year_json last);
        ]

let union_json conf base row life_of_p (fam, spouse) =
  let start =
    match Lifelines.position (Lifespan.interval (Driver.get_marriage fam)) with
    | Some _ as start -> start
    | None ->
        List.filter_map
          (fun child ->
            Lifelines.position (Lifespan.interval (birth child))
            |> Option.map fst)
          (visible_children conf base fam)
        |> List.fold_left min max_int
        |> fun sdn -> if sdn = max_int then None else Some (sdn, false)
  in
  match (start, life_of_p, life conf base spouse) with
  | Some (start, exact), Some l1, Some l2 ->
      let parted =
        match Driver.get_divorce fam with
        | Divorced cd | Separated cd ->
            Option.fold ~none:max_int ~some:fst
              (Lifelines.position (Lifespan.interval cd))
        | NotDivorced | Separated_old | NotSeparated -> max_int
      in
      let widowed = min l1.Lifelines.upto l2.Lifelines.upto in
      let stop = max start (min parted widowed) in
      Some
        (`List
           [
             year_json start;
             year_json stop;
             `Bool exact;
             row (Driver.get_iper spouse);
           ])
  | _ -> None

let event_json conf kind ~label ?(place = "") ?(spouse = "") cd target =
  let position, exact =
    match Lifelines.position (Lifespan.interval cd) with
    | Some (sdn, exact) -> (year_json sdn, exact)
    | None -> (`Null, false)
  in
  let date =
    match Date.od_of_cdate cd with
    | Some d -> (DateDisplay.string_of_ondate ~link:false conf d :> string)
    | None -> ""
  in
  `Assoc
    [
      ("kind", `String kind);
      ("at", position);
      ("exact", `Bool exact);
      ("label", `String (Utf8.capitalize_fst label));
      ("spouse", `String spouse);
      ("date", `String date);
      ("place", `String place);
      ("to", target);
    ]

let own_event conf base row (name_of_event, date, place, _, _, _, isp) =
  let kind, label =
    match name_of_event with
    | Event.Pevent n ->
        ( (if n = Epers_Birth || n = Epers_Baptism then "b"
           else if Event.attests_death n then "d"
           else "o"),
          Util.string_of_pevent_name conf base n )
    | Event.Fevent n ->
        ( (if Event.relation_of_fevent_name n = None then "o" else "u"),
          Util.string_of_fevent_name conf base n )
  in
  let spouse =
    Option.fold ~none:""
      ~some:(fun ip -> name conf base (Util.pget conf base ip))
      isp
  in
  event_json conf kind
    ~label:(label :> string)
    ~place:(Util.string_of_place conf (Driver.sou base place) :> string)
    ~spouse date
    (Option.fold ~none:`Null ~some:row isp)

let births_of_children conf base row p =
  let of_child child =
    let cd = birth child in
    if is_dated cd then
      let name = name conf base child in
      let birth = Util.transl_nth conf "birth/births" 0 in
      let label =
        Util.translate_eval (Util.transl_a_of_b conf birth name name)
      in
      Some (event_json conf "c" ~label cd (row (Driver.get_iper child)))
    else None
  in
  Array.fold_left
    (fun l ifam ->
      visible_children conf base (Driver.foi base ifam)
      |> List.filter_map of_child |> List.rev_append l)
    [] (Driver.get_family p)

let person_json conf base row adoptive_parents (ip, relative, life) =
  let p = Util.pget conf base ip in
  let visible = Util.authorized_age conf base p in
  let named = (not (Util.is_hidden p)) && GWPARAM.p_auth_sp conf base p in
  let if_visible s = `String (if visible then s () else "") in
  let rows ips = `List (List.map row ips) in
  let events =
    if visible then
      List.rev_append
        (List.rev_map (own_event conf base row)
           (Event.sorted_events conf base p))
        (births_of_children conf base row p)
    else []
  in
  `Assoc
    [
      ("a", `String (if named then (Util.acces conf base p :> string) else ""));
      ("key", `String (if named then Gutil.designation base p else ""));
      ("n", `String (name conf base p));
      ( "s",
        `String
          (match Driver.get_sex p with
          | Male -> "male"
          | Female -> "female"
          | Neuter -> "neuter") );
      ( "dates",
        if_visible (fun () -> DateDisplay.short_dates_text_notag conf base p) );
      ("age", if_visible (fun () -> age conf p));
      ("rel", `String (Util.translate_eval relative.kinship));
      ("col", `Bool relative.collateral);
      ("sp", Option.fold ~none:`Null ~some:row relative.relative);
      ( "occ",
        if_visible (fun () ->
            (Util.escape_html (Driver.sou base (Driver.get_occupation p))
              :> string)) );
      ("by", if visible then year_of_cdate (birth p) else `Null);
      ("dy", if visible then year_of_cdate (death p) else `Null);
      ("alive", `Bool (visible && Driver.get_death p = NotDead));
      ("life", life_json life);
      ( "pa",
        rows
          (match parents base p with Some (fa, mo) -> [ fa; mo ] | None -> [])
      );
      ("ap", rows (Iper.Table.find_all adoptive_parents ip));
      ( "un",
        `List
          (if visible then
             List.filter_map
               (union_json conf base row life)
               (visible_unions conf base p)
           else []) );
      ("ev", `List events);
    ]

let words conf =
  let word = Util.transl_nth conf "lifelines words" in
  let cap s = `String (Utf8.capitalize_fst s) in
  let hidden n = cap (Util.transl_nth conf "lifelines hidden" n) in
  let singular_plural n = `List [ `String (word n); `String (word (n + 1)) ] in
  `Assoc
    [
      ("contemporaries", singular_plural 0);
      ("living", singular_plural 2);
      ("uncertain", singular_plural 4);
      ("hidden", `List [ hidden 1; hidden 2 ]);
      ("undated", cap (word 6));
      ("center", cap (word 7));
      ("after", `String (word 8));
      ("kinship", cap (Util.transl_nth conf "relationship" 0));
      ("modify", cap (Util.transl conf "modify"));
      ("persons", `String (Util.transl_nth conf "person/persons" 1));
    ]

(* The persons by birth, then those without any date by generation. *)
let sorted_lives conf base relatives =
  let key (_, relative, life) =
    match life with
    | Some life -> (Lifelines.birth life, 0)
    | None -> (max_int, relative.generation)
  in
  Iper.Map.bindings relatives
  |> List.map (fun (ip, relative) ->
      (ip, relative, life conf base (Util.pget conf base ip)))
  |> List.stable_sort (fun a b -> compare (key a) (key b))

let json conf base root =
  let persons = sorted_lives conf base (relatives conf base root) in
  let ranks = Iper.Table.create 128 in
  let adoptive_parents = Iper.Table.create 16 in
  List.iteri
    (fun i (ip, _, _) ->
      Iper.Table.replace ranks ip i;
      List.iter
        (fun child -> Iper.Table.add adoptive_parents child ip)
        (adopted_children base (Util.pget conf base ip)))
    persons;
  let row ip : Yojson.Safe.t =
    match Iper.Table.find_opt ranks ip with Some i -> `Int i | None -> `Null
  in
  let today = Date.to_sdn ~from:Adef.Dgregorian conf.today in
  `Assoc
    [
      ("prefix", `String (Util.commd conf :> string));
      ("degree", `Int (degree conf));
      ("max_degree", `Int (Cousins.max_degree conf));
      ("wizard", `Bool conf.wizard);
      ("max_graph", `Int (2 * Place.max_rlm_nbr_of_base conf));
      ("root", row (Driver.get_iper root));
      ("today", year_json today);
      ("t", words conf);
      ( "persons",
        `List (List.map (person_json conf base row adoptive_parents) persons) );
    ]

let print conf base p =
  Perso.interp_templ "lifelines" conf base p;
  Output.printf conf
    {|<script id="lifelines-data" type="application/json">%s</script>
</body>
</html>
|}
    (Util.json_for_script (json conf base p))
