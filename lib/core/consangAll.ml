(* Copyright (c) 1998-2007 INRIA *)

module Driver = Geneweb_db.Driver
module Collection = Geneweb_db.Collection
module Gutil = Geneweb_db.Gutil
module Index = Geneweb_db.ConsangIndex

let trace verbosity cnt max_cnt =
  if verbosity >= 2 then (
    Printf.eprintf "%7d\008\008\008\008\008\008\008" cnt;
    flush stderr)
  else if verbosity >= 1 then ProgrBar.run (max_cnt - cnt) max_cnt

let consang_array base =
  let patched = ref false in
  let fget i = Driver.get_parents @@ Driver.poi base i in
  let cget i = Driver.get_consang @@ Driver.poi base i in
  let cset i v =
    patched := true;
    Driver.patch_ascend base i
      Def.
        { (Driver.gen_ascend_of_person @@ Driver.poi base i) with consang = v }
  in
  (fget, cget, cset, patched)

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
  let fget, cget, cset, patched = consang_array base in
  Driver.update_consang_index base @@ fun get set roots ->
  let known i x =
    set i
      {
        (get i) with
        Index.consang = Index.Known x;
        implexes = None;
        ancestors = None;
      }
  in
  let interrupted = ref false in
  (try
     let ts = Consang.topological_sort base Driver.poi in
     let kin = Kinship.make base ts in
     let cset i v =
       cset i v;
       Kinship.set_consang kin i v
     in
     let persons = Driver.ipers base in
     let families = Driver.ifams base in
     let order = by_rank persons ts in
     (* To do: the persons whose consanguinity is unknown (all of them with
        [from_scratch]) or outdated, those of the journal of the index, whose
        ancestry changed, and their descendants: gwd sets to unknown the
        consanguinity of a child whose parents change, not that of its
        descendants. The ancestors of a person are before it. *)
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
     let outdated i =
       match (get i).Index.consang with
       | Index.Outdated | Index.Deferred -> true
       | Index.Unset | Index.Known _ -> false
     in
     let cnt = ref 0 in
     Array.iter
       (fun i ->
         if
           from_scratch
           || cget i = Adef.no_consang
           || outdated i
           || Collection.Marker.get root i
           || Option.fold ~none:false ~some:parents_todo (fget i)
         then (
           Collection.Marker.set todo i true;
           incr cnt))
       order;
     (* the consanguinity of a family is that of its children: kept from a
        child not to do, whose parents are not to do either *)
     let consang_tab = Driver.ifam_marker families Adef.no_consang in
     let exact = Driver.ifam_marker families (-1.) in
     Collection.iter
       (fun i ->
         if not (Collection.Marker.get todo i) then
           Option.iter
             (fun ifam -> Collection.Marker.set consang_tab ifam (cget i))
             (fget i))
       persons;
     (* number of persons which need consanguinity to be computed *)
     let max_cnt = !cnt in
     let trace cnt =
       match progress with
       | Some f -> f (max_cnt - cnt) max_cnt
       | None -> trace verbosity cnt max_cnt
     in
     let most = ref None in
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
           match fget i with
           | Some ifam ->
               let pconsang = Collection.Marker.get consang_tab ifam in
               if pconsang = Adef.no_consang then (
                 let cpl = Driver.foi base ifam in
                 let consang =
                   Kinship.relationship kin (Driver.get_father cpl)
                     (Driver.get_mother cpl)
                 in
                 let cg = Adef.fix_of_float consang in
                 cset i cg;
                 known i consang;
                 Collection.Marker.set consang_tab ifam cg;
                 Collection.Marker.set exact ifam consang;
                 if verbosity >= 2 then
                   if match !most with Some m -> cg > cget m | None -> true
                   then (
                     Printf.eprintf "\nMax consanguinity %g for %s... " consang
                       (Gutil.designation base (Driver.poi base i));
                     flush stderr;
                     most := Some i))
               else (
                 cset i pconsang;
                 let x = Collection.Marker.get exact ifam in
                 known i (if x >= 0. then x else Adef.float_of_fix pconsang))
           | None ->
               cset i (Adef.fix_of_float 0.0);
               known i 0.))
       order;
     if max_cnt <> 0 then
       if verbosity >= 2 then (
         Printf.eprintf " done   \n";
         flush stderr)
       else if verbosity >= 1 && progress = None then ProgrBar.finish ()
   with Sys.Break ->
     interrupted := true;
     if verbosity > 0 then (
       Printf.eprintf "\n";
       flush stderr));
  if !patched then Driver.commit_patches ~write_to_disk:false base;
  if !interrupted then raise Sys.Break;
  !patched

let max_consang base =
  match
    Collection.fold
      (fun ((c, _) as m) p ->
        let c' = Adef.float_of_fix (Driver.get_consang p) in
        if c' > c then (c', Some p) else m)
      (0., None) (Driver.persons base)
  with
  | c, Some p -> Some (c, p)
  | _, None -> None
