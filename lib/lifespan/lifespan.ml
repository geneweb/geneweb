open Def
module Driver = Geneweb_db.Driver
module Gutil = Geneweb_db.Gutil
module Table = Driver.Iper.Table

let max_age = 125
let max_active_age = 80
let max_mother_age = 60
let max_father_age = 100
let approximation = 10
let days years = years * 1461 / 4
let ago today years = Date.to_sdn ~from:Adef.Dgregorian today - days years

(* [min_int] and [max_int]: no bound. A date the calendars refuse (month 13,
   year 0) gives none. *)
let interval cd =
  try
    match Option.map Date.date_to_gregorian_bounds (Date.od_of_cdate cd) with
    | Some (Adef.Dgreg (d, _)) -> (
        let lo, hi = Date.gregorian_interval d in
        match d.Adef.prec with
        | About | Maybe -> (lo - days approximation, hi + days approximation)
        | Sure | Before | After | OrYear _ | YearInt _ -> (lo, hi))
    | Some (Adef.Dtext _) | None -> (min_int, max_int)
  with Failure _ -> (min_int, max_int)

let earliest cd = fst (interval cd)
let latest cd = snd (interval cd)
let older_than ~today years cd = latest cd < ago today years

let dead_by_dates ?(age = max_age) ~today ~birth ~baptism () =
  let born, by = interval birth in
  let baptised, by' = interval baptism in
  let by = min by by' in
  by < ago today age
  && born <= by + days 1
  && baptised <= by + days max_active_age

let presumed_alive ~today ~max_age ~birth ~baptism =
  let cd = if birth = Date.cdate_None then baptism else birth in
  earliest cd > ago today (max_age + 1)

(* The tables hold the latest possible birth (SDN) of the persons without
   dated birth, [max_int] when nothing proves it before [limit]. *)
type t = {
  base : Driver.base;
  limit : int;
  below : int Table.t;
  above : int Table.t;
}

let make ?(age = max_age) ~today base =
  {
    base;
    limit = ago today age;
    below = Table.create 64;
    above = Table.create 64;
  }

let add by years = if by = max_int then by else by + days years
let birth_of t ip = earliest (Driver.get_birth (Driver.poi t.base ip))
let families t p = Array.map (Driver.foi t.base) (Driver.get_family p)

(* Not born before this day, nor before its parents. *)
let first_day t p =
  let born = earliest (Driver.get_birth p) in
  match Driver.get_parents p with
  | None -> born
  | Some ifam ->
      let fam = Driver.foi t.base ifam in
      max born
        (max
           (birth_of t (Driver.get_father fam))
           (birth_of t (Driver.get_mother fam)))

(* Last baptism, marriage or birth of a child. *)
let last_fact t p =
  Array.fold_left
    (fun last fam ->
      Array.fold_left
        (fun last ic -> max last (birth_of t ic))
        (max last (earliest (Driver.get_marriage fam)))
        (Driver.get_children fam))
    (earliest (Driver.get_baptism p))
    (families t p)

(* [by], the latest possible day of the birth or death of [p], if it is before
   [limit] and agrees with the other dates of [p] within a year, none of its
   facts being more than [years] later. *)
let proof t p years by =
  if
    by < t.limit
    && first_day t p <= by + days 1
    && last_fact t p <= by + days years
  then by
  else max_int

let died t p =
  let death =
    match Driver.get_death p with
    | Death (_, cd) -> latest cd
    | NotDead | DeadYoung | DeadDontKnowWhen | DontKnowIfDead | OfCourseDead ->
        max_int
  in
  let by =
    match Driver.get_burial p with
    | (Buried cd | Cremated cd) when death = max_int -> latest cd
    | Buried _ | Cremated _ | UnknownBurial -> death
  in
  proof t p 1 by

let dated_birth p =
  min (latest (Driver.get_birth p)) (latest (Driver.get_baptism p))

(* The value set before [compute] stops on a loop of the base. *)
let memo table p compute =
  let ip = Driver.get_iper p in
  match Table.find_opt table ip with
  | Some by -> by
  | None ->
      Table.replace table ip max_int;
      let by = compute () in
      Table.replace table ip by;
      by

let dated t p =
  let by = dated_birth p in
  if by < max_int then proof t p max_active_age by else max_int

(* Latest possible birth from the death and the unions of [p], [birth] giving
   that of a child. *)
let from_unions t p birth =
  let ip = Driver.get_iper p in
  Array.fold_left
    (fun by fam ->
      let spouse = Driver.poi t.base (Gutil.spouse ip fam) in
      let union = min (latest (Driver.get_marriage fam)) (died t spouse) in
      Array.fold_left
        (fun by ic -> min by (birth (Driver.poi t.base ic)))
        (min by union) (Driver.get_children fam))
    (died t p) (families t p)

(* Same from the parents of [p], [birth] giving that of a parent: a child is
   born before the death of its mother, within a year of that of its father. *)
let from_parents t p birth =
  match Driver.get_parents p with
  | None -> max_int
  | Some ifam ->
      let fam = Driver.foi t.base ifam in
      let child_of ip ~after_death ~max_parent_age =
        let parent = Driver.poi t.base ip in
        min
          (add (died t parent) after_death)
          (add (birth parent) max_parent_age)
      in
      min
        (child_of (Driver.get_father fam) ~after_death:1
           ~max_parent_age:max_father_age)
        (child_of (Driver.get_mother fam) ~after_death:0
           ~max_parent_age:max_mother_age)

(* From the person, its unions and its descendants. *)
let rec below t p =
  if dated_birth p < max_int then dated t p
  else
    memo t.below p @@ fun () ->
    proof t p max_active_age (from_unions t p (below t))

(* Same with its ascendants. *)
let rec above t p =
  if dated_birth p < max_int then dated t p
  else
    memo t.above p @@ fun () ->
    let by = below t p in
    if Driver.get_parents p = None then by
    else proof t p max_active_age (min by (from_parents t p (above t)))

let proven_dead t p = above t p < max_int

(* Same as [below] and [above], without table, on a number of generations: the
   search is short, but grows fast with them. *)
let rec below_nearby t generations p =
  if generations = 0 || dated_birth p < max_int then dated t p
  else
    proof t p max_active_age
      (from_unions t p (below_nearby t (generations - 1)))

let rec above_nearby t generations p =
  if generations = 0 || dated_birth p < max_int then dated t p
  else
    proof t p max_active_age
      (min
         (from_unions t p (below_nearby t (generations - 1)))
         (from_parents t p (above_nearby t (generations - 1))))

let proven_dead_nearby t p = above_nearby t 2 p < max_int

let bare_death p =
  let blank = Driver.Istr.is_empty in
  Driver.get_death p = DeadDontKnowWhen
  && blank (Driver.get_death_place p)
  && blank (Driver.get_death_note p)
  && blank (Driver.get_death_src p)
  && Driver.get_burial p = UnknownBurial
  && List.for_all
       (fun e ->
         e.epers_name <> Epers_Death
         || Date.od_of_cdate e.epers_date = None
            && blank e.epers_place && blank e.epers_reason && blank e.epers_note
            && blank e.epers_src
            && Array.length e.epers_witnesses = 0)
       (Driver.get_pevents p)

type tally = {
  mutable alive : int;
  mutable of_course : int;
  mutable unknown : int;
}

let tally () = { alive = 0; of_course = 0; unknown = 0 }

let count tally death =
  match death with
  | NotDead -> tally.alive <- tally.alive + 1
  | OfCourseDead -> tally.of_course <- tally.of_course + 1
  | DontKnowIfDead -> tally.unknown <- tally.unknown + 1
  | Death _ | DeadYoung | DeadDontKnowWhen -> ()

let total tally = tally.alive + tally.of_course + tally.unknown

let summary tally =
  if total tally = 0 then "unchanged"
  else
    Printf.sprintf
      "%s set dead (%s alive, %s of course dead, %s unknown until now)"
      (Console.plural (total tally) "person" "persons")
      (Console.count tally.alive)
      (Console.count tally.of_course)
      (Console.count tally.unknown)
