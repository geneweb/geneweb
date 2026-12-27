type interval = int * int

let is_open sdn = sdn = min_int || sdn = max_int

(* A date known by its year only is taken as exact, in the middle of it. *)
let settle (lo, hi) =
  if (not (is_open lo || is_open hi)) && hi - lo <= 366 then
    let middle = (lo + hi) / 2 in
    (middle, middle)
  else (lo, hi)

let position interval =
  let lo, hi = settle interval in
  if lo = hi then Some (lo, true)
  else if is_open lo && is_open hi then None
  else if is_open lo then Some (hi, false)
  else if is_open hi then Some (lo, false)
  else Some ((lo + hi) / 2, false)

type t = { first : int; from : int; upto : int; last : int }

let life ~born ~died seen =
  let b0, b1 = settle born in
  let d0, d1 =
    let lo, hi = died in
    let overlap = (not (is_open lo)) && lo < b0 && b0 <= hi in
    settle (if overlap then (b0, hi) else died)
  in
  let seen =
    List.filter_map
      (fun interval ->
        let lo, hi = settle interval in
        if hi >= b0 && lo <= d1 then Some (lo, hi) else None)
      seen
  in
  let from =
    if is_open b1 then List.fold_left (fun n (_, hi) -> min n hi) max_int seen
    else b1
  in
  let upto =
    if is_open d0 then List.fold_left (fun n (lo, _) -> max n lo) min_int seen
    else d0
  in
  List.find_opt (fun sdn -> not (is_open sdn)) [ from; upto; b0; d1 ]
  |> Option.map (fun known ->
      let from = if is_open from then known else from in
      let upto = if is_open upto then known else upto in
      let from = min from upto in
      { first = min b0 from; from; upto; last = max d1 upto })

let birth life =
  if is_open life.first then life.from else (life.first + life.from) / 2

let year sdn =
  let { Adef.day; month; year; _ } = Date.gregorian_of_sdn ~prec:Sure sdn in
  let elapsed = (31 * (month - 1)) + day - 1 in
  float_of_int ((year * 100) + (elapsed * 100 / 372)) /. 100.
