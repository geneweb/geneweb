module Driver = Geneweb_db.Driver
module Collection = Geneweb_db.Collection

type t = {
  father : int array; (* -1 without parents *)
  mother : int array;
  rank : int array; (* topological sort: an ancestor has a higher rank *)
  consang : Float.Array.t; (* 0 when unknown, as Consang.consang_of *)
  (* state of the visit of the last call, valid where stamp = mark *)
  stamp : int array;
  weight1 : Float.Array.t;
  weight2 : Float.Array.t;
  rel : Float.Array.t;
  anc1 : Bytes.t;
  anc2 : Bytes.t;
  mutable mark : int;
  mutable visited : int;
  (* ancestors to visit, by rank; the last pushed is visited first *)
  mutable levels : int array array;
  mutable counts : int array;
  sum : Float.Array.t; (* one cell: the relationship being summed *)
}

let index = Driver.Iper.hash
let consang_value c = if c = Adef.no_consang then 0.0 else Adef.float_of_fix c

let create ~father ~mother ~rank ~consang =
  let n = Array.length father in
  {
    father;
    mother;
    rank;
    consang;
    stamp = Array.make n 0;
    weight1 = Float.Array.make n 0.0;
    weight2 = Float.Array.make n 0.0;
    rel = Float.Array.make n 0.0;
    anc1 = Bytes.make n '\000';
    anc2 = Bytes.make n '\000';
    mark = 0;
    visited = 0;
    levels = [||];
    counts = [||];
    sum = Float.Array.make 1 0.0;
  }

let make base tstab =
  let n = Driver.nb_of_persons base in
  let father = Array.make n (-1) in
  let mother = Array.make n (-1) in
  let rank = Array.make n 0 in
  let consang = Float.Array.make n 0.0 in
  Collection.iter
    (fun ip ->
      let i = index ip in
      let p = Driver.poi base ip in
      rank.(i) <- Collection.Marker.get tstab ip;
      Float.Array.set consang i (consang_value (Driver.get_consang p));
      match Driver.get_parents p with
      | Some ifam ->
          let cpl = Driver.foi base ifam in
          father.(i) <- index (Driver.get_father cpl);
          mother.(i) <- index (Driver.get_mother cpl)
      | None -> ())
    (Driver.ipers base);
  create ~father ~mother ~rank ~consang

let set_consang_index k i x = Float.Array.set k.consang i x
let set_consang k ip c = set_consang_index k (index ip) (consang_value c)
let visited k = k.visited

let ensure_level k v =
  let len = Array.length k.levels in
  if v >= len then (
    let len' = max (v + 1) (2 * len) in
    k.levels <-
      Array.append k.levels (Array.init (len' - len) (fun _ -> Array.make 16 0));
    k.counts <- Array.append k.counts (Array.make (len' - len) 0))

let push k v u =
  let c = k.counts.(v) in
  let a = k.levels.(v) in
  let a =
    if c < Array.length a then a
    else
      let a' = Array.make (2 * Array.length a) 0 in
      Array.blit a 0 a' 0 c;
      k.levels.(v) <- a';
      a'
  in
  a.(c) <- u;
  k.counts.(v) <- c + 1

let is_anc b i = Bytes.unsafe_get b i <> '\000'
let set_anc b i = Bytes.unsafe_set b i '\001'

(* The steps of Consang.relationship_and_links, with b = false. *)
let relationship_index k i1 i2 =
  if i1 = i2 then 1.0
  else (
    k.mark <- k.mark + 1;
    let mark = k.mark in
    let qi = ref (min k.rank.(i1) k.rank.(i2)) in
    let qmax = ref (-1) in
    let insert u =
      let v = k.rank.(u) in
      k.stamp.(u) <- mark;
      Float.Array.set k.weight1 u 0.0;
      Float.Array.set k.weight2 u 0.0;
      Float.Array.set k.rel u 0.0;
      Bytes.unsafe_set k.anc1 u '\000';
      Bytes.unsafe_set k.anc2 u '\000';
      ensure_level k v;
      if !qmax < 0 then (
        for i = !qi to v - 1 do
          k.counts.(i) <- 0
        done;
        qmax := v;
        k.counts.(v) <- 0)
      else if v > !qmax then (
        for i = !qmax + 1 to v do
          k.counts.(i) <- 0
        done;
        qmax := v);
      push k v u
    in
    let nb_anc1 = ref 1 in
    let nb_anc2 = ref 1 in
    let treat_parent u y =
      if k.stamp.(y) <> mark then insert y;
      let p1 = Float.Array.get k.weight1 u *. 0.5 in
      let p2 = Float.Array.get k.weight2 u *. 0.5 in
      if is_anc k.anc1 u && not (is_anc k.anc1 y) then (
        set_anc k.anc1 y;
        incr nb_anc1);
      if is_anc k.anc2 u && not (is_anc k.anc2 y) then (
        set_anc k.anc2 y;
        incr nb_anc2);
      Float.Array.set k.weight1 y (Float.Array.get k.weight1 y +. p1);
      Float.Array.set k.weight2 y (Float.Array.get k.weight2 y +. p2);
      Float.Array.set k.rel y (Float.Array.get k.rel y +. (p1 *. p2))
    in
    let treat_ancestor u =
      let contribution =
        (Float.Array.get k.weight1 u *. Float.Array.get k.weight2 u)
        -. (Float.Array.get k.rel u *. (1.0 +. Float.Array.get k.consang u))
      in
      k.visited <- k.visited + 1;
      if is_anc k.anc1 u then decr nb_anc1;
      if is_anc k.anc2 u then decr nb_anc2;
      Float.Array.set k.sum 0 (Float.Array.get k.sum 0 +. contribution);
      let f = k.father.(u) in
      if f >= 0 then (
        treat_parent u f;
        treat_parent u k.mother.(u))
    in
    Float.Array.set k.sum 0 0.0;
    insert i1;
    insert i2;
    Float.Array.set k.weight1 i1 1.0;
    Float.Array.set k.weight2 i2 1.0;
    set_anc k.anc1 i1;
    set_anc k.anc2 i2;
    while !qi <= !qmax && !nb_anc1 > 0 && !nb_anc2 > 0 do
      let v = !qi in
      (* the parents are inserted at higher ranks: this level is complete *)
      let a = k.levels.(v) in
      for j = k.counts.(v) - 1 downto 0 do
        treat_ancestor a.(j)
      done;
      incr qi
    done;
    Float.Array.get k.sum 0 *. 0.5)

let relationship k ip1 ip2 = relationship_index k (index ip1) (index ip2)
