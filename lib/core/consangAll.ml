(* Copyright (c) 1998-2007 INRIA *)

module Driver = Geneweb_db.Driver
module Collection = Geneweb_db.Collection
module Gutil = Geneweb_db.Gutil

(* let rec clear_descend_consang base consang mark ifam =
 *   let des = foi base ifam in
 *   Array.iter
 *     (fun ip ->
 *        if not (Collection.Marker.get mark ip) then
 *          begin
 *            consang ip Adef.no_consang;
 *            Collection.Marker.set mark ip true ;
 *            let u = poi base ip in
 *            Array.iter (clear_descend_consang base consang mark) (get_family u)
 *          end)
 *     (get_children des) *)

let relationship base tab ip1 ip2 =
  fst (Consang.relationship_and_links base tab false ip1 ip2)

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
  let interrupted = ref false in
  (try
     let ts = Consang.topological_sort base Driver.poi in
     let tab = Consang.make_relationship_info base ts in
     let persons = Driver.ipers base in
     let families = Driver.ifams base in
     let consang_tab = Driver.ifam_marker families Adef.no_consang in
     let cnt = ref 0 in
     (* FIXME *)
     (* if not from_scratch then
      *   begin
      *     let mark = Collection.Marker.make (Geneweb_db.Collection.length persons) false in
      *     List.iter
      *       (fun ip ->
      *          let u = poi base ip in
      *          Array.iter (clear_descend_consang base cset mark) (get_family u))
      *       (patched_ascends base)
      *   end; *)
     Collection.iter
       (fun i ->
         if from_scratch then (
           cset i Adef.no_consang;
           incr cnt)
         else
           let cg = cget i in
           Option.iter
             (fun ifam -> Collection.Marker.set consang_tab ifam cg)
             (fget i);
           if cg = Adef.no_consang then incr cnt)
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
         if cget i = Adef.no_consang then (
           trace !cnt;
           decr cnt;
           match fget i with
           | Some ifam ->
               let pconsang = Collection.Marker.get consang_tab ifam in
               if pconsang = Adef.no_consang then (
                 let cpl = Driver.foi base ifam in
                 let consang =
                   relationship base tab (Driver.get_father cpl)
                     (Driver.get_mother cpl)
                 in
                 let cg = Adef.fix_of_float consang in
                 cset i cg;
                 Collection.Marker.set consang_tab ifam cg;
                 if verbosity >= 2 then
                   if match !most with Some m -> cg > cget m | None -> true
                   then (
                     Printf.eprintf "\nMax consanguinity %g for %s... " consang
                       (Gutil.designation base (Driver.poi base i));
                     flush stderr;
                     most := Some i))
               else cset i pconsang
           | None -> cset i (Adef.fix_of_float 0.0)))
       (by_rank persons ts);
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
