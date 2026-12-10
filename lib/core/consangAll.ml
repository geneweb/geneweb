(* Copyright (c) 1998-2007 INRIA *)

module Driver = Geneweb_db.Driver
module Collection = Geneweb_db.Collection
module Index = Geneweb_db.ConsangIndex

let trace verbosity cnt max_cnt =
  if verbosity >= 2 then (
    Printf.eprintf "%7d\008\008\008\008\008\008\008" cnt;
    flush stderr)
  else if verbosity >= 1 then ProgrBar.run (max_cnt - cnt) max_cnt

(* The persons by decreasing rank in [tstab] (a counting sort): the ancestors
   of a person come before it. *)
let by_rank persons tstab =
  let rank i = Collection.Marker.get tstab i in
  let top = Collection.fold (fun m i -> max m (rank i)) 0 persons in
  let next = Array.make (top + 2) 0 in
  Collection.iter
    (fun i ->
      let r = top - rank i + 1 in
      next.(r) <- next.(r) + 1)
    persons;
  for r = 1 to top + 1 do
    next.(r) <- next.(r) + next.(r - 1)
  done;
  let order = Array.make (Collection.length persons) Driver.Iper.dummy in
  Collection.iter
    (fun i ->
      let r = top - rank i in
      order.(next.(r)) <- i;
      next.(r) <- next.(r) + 1)
    persons;
  order

let compute ?(verbosity = 2) ?progress base from_scratch =
  Driver.load_ascends_array base;
  Driver.load_couples_array base;
  let parents i = Driver.get_parents @@ Driver.poi base i in
  Driver.update_consang_index base @@ fun get set roots ->
  let value i =
    match (get i).Index.consang with
    | Index.Known x -> Some x
    | Index.Unset | Index.Outdated | Index.Deferred -> None
  in
  let ts = Consang.topological_sort base Driver.poi in
  let kin =
    Kinship.make base ts (fun i -> Option.value ~default:0. (value i))
  in
  let most = ref None in
  let note i x =
    match !most with
    | Some (m, _) when m >= x -> ()
    | Some _ | None -> if x > 0. then most := Some (x, i)
  in
  let known i x =
    set i
      {
        (get i) with
        Index.consang = Index.Known x;
        implexes = None;
        ancestors = None;
      };
    Kinship.set_consang kin i x;
    note i x
  in
  let persons = Driver.ipers base in
  let families = Driver.ifams base in
  let order = by_rank persons ts in
  (* To do: the persons whose consanguinity is not known in the index (all of
     them with [from_scratch]), those of its journal, whose ancestry changed,
     and their descendants. The ancestors of a person are before it. *)
  let todo = Driver.iper_marker persons false in
  let root = Driver.iper_marker persons false in
  List.iter
    (fun i ->
      try Collection.Marker.set root i true with Invalid_argument _ -> ())
    roots;
  let parents_todo ifam =
    let cpl = Driver.foi base ifam in
    Collection.Marker.get todo (Driver.get_father cpl)
    || Collection.Marker.get todo (Driver.get_mother cpl)
  in
  let cnt = ref 0 in
  Array.iter
    (fun i ->
      if
        from_scratch
        || value i = None
        || Collection.Marker.get root i
        || Option.fold ~none:false ~some:parents_todo (parents i)
      then (
        Collection.Marker.set todo i true;
        incr cnt)
      else Option.iter (note i) (value i))
    order;
  (* the consanguinity of a family is that of its children: kept from a child
     not to do, whose parents are not to do either *)
  let family = Driver.ifam_marker families (-1.) in
  Collection.iter
    (fun i ->
      if not (Collection.Marker.get todo i) then
        Option.iter
          (fun ifam ->
            Option.iter (Collection.Marker.set family ifam) (value i))
          (parents i))
    persons;
  let max_cnt = !cnt in
  let trace cnt =
    match progress with
    | Some f -> f (max_cnt - cnt) max_cnt
    | None -> trace verbosity cnt max_cnt
  in
  if verbosity >= 1 then Printf.eprintf "To do: %d persons\n" max_cnt;
  if max_cnt <> 0 then
    if verbosity >= 2 then (
      Printf.eprintf "Computing consanguinity...";
      flush stderr)
    else if verbosity >= 1 && progress = None then ProgrBar.start ();
  (* the parents of a person, and all its ancestors, are done before it *)
  Array.iter
    (fun i ->
      if Collection.Marker.get todo i then (
        trace !cnt;
        decr cnt;
        match parents i with
        | Some ifam ->
            let x = Collection.Marker.get family ifam in
            if x < 0. then (
              let cpl = Driver.foi base ifam in
              let x =
                Kinship.relationship kin (Driver.get_father cpl)
                  (Driver.get_mother cpl)
              in
              known i x;
              Collection.Marker.set family ifam x)
            else known i x
        | None -> known i 0.))
    order;
  if max_cnt <> 0 then
    if verbosity >= 2 then (
      Printf.eprintf " done   \n";
      flush stderr)
    else if verbosity >= 1 && progress = None then ProgrBar.finish ();
  !most
