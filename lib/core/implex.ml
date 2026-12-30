module Driver = Geneweb_db.Driver
module Iper = Driver.Iper
module Sosa = Geneweb_sosa

module SosaMap = Map.Make (struct
  type t = Sosa.t

  let compare = Sosa.compare
end)

type generation = {
  gen : int;
  paths : int;
  present : int;
  fresh : int;
  loops : int;
  period : (int * int) option;
}

type ancestor = {
  ip : Driver.iper;
  first_gen : int;
  multiplicity : int;
  levels : int list;
  weight : float;
}

type profile = { generations : generation list; ancestors : ancestor list }

type link = {
  ancestor : Driver.iper;
  partner : Driver.iper option;
  sosa1 : Sosa.t;
  sosa2 : Sosa.t;
  len1 : int;
  len2 : int;
  contribution : float;
}

type junction = {
  sosa : Sosa.t;
  person : Driver.iper;
  links : link list;
  direct : float;
  nested : Driver.iper list;
  enclosing : Sosa.t option;
  cluster : int;
}

type cluster = {
  id : int;
  members : Sosa.t list;
  common : Iper.Set.t;
  size : int;
}

type implex = {
  persons : Driver.iper list;
  occurrences : Sosa.t list;
  closing : Sosa.t list;
  above : (int * int) Lazy.t;
}

type structure = {
  implexes : implex list;
  junctions : junction list;
  clusters : cluster list;
  count : int;
}

type graph = {
  ipers : Driver.iper array;
  up : int array array;
  mark : int array;
  seen : int array;
  mutable stamp : int;
}

let add a b =
  let s = a + b in
  if s < a then max_int else s

let year cd =
  Option.map (fun d -> d.Adef.year) (Date.cdate_to_gregorian_dmy_opt cd)

let span p =
  let pick a b = match a with Some _ -> a | None -> b in
  let early = pick (year (Driver.get_birth p)) (year (Driver.get_baptism p)) in
  let late =
    pick
      (match Driver.get_death p with Def.Death (_, cd) -> year cd | _ -> None)
      (match Driver.get_burial p with
      | Def.Buried cd | Def.Cremated cd -> year cd
      | Def.UnknownBurial -> None)
  in
  match (early, late) with
  | Some a, Some b -> Some (min a b, max a b)
  | Some a, None | None, Some a -> Some (a, a)
  | None, None -> None

let merge a b =
  match (a, b) with
  | Some (a1, a2), Some (b1, b2) -> Some (min a1 b1, max a2 b2)
  | x, None | None, x -> x

type tally = {
  t_gen : int;
  t_span : (int * int) option;
  mutable t_paths : int;
  mutable t_weight : float;
  mutable t_levels : int list;
}

let profile ?(visible = fun _ -> true) base g =
  let root = Inbreeding.root g in
  let seen = Iper.Table.create 4096 in
  let met = Iper.Table.create 4096 in
  Iper.Table.replace met root ();
  let tally gen ip =
    match Iper.Table.find_opt seen ip with
    | Some t -> t
    | None ->
        let t =
          {
            t_gen = gen;
            t_span =
              (let p = Driver.poi base ip in
               if visible p then span p else None);
            t_paths = 0;
            t_weight = 0.;
            t_levels = [];
          }
        in
        Iper.Table.replace seen ip t;
        t
  in
  let rec loop gen curr fresh_prev acc =
    let next = Iper.Table.create (2 * Iper.Table.length curr) in
    let fresh = Iper.Table.create 64 in
    let paths = ref 0 in
    let present = ref 0 in
    let fresh_known = ref 0 in
    let edges = ref 0 in
    let period = ref None in
    Iper.Table.iter
      (fun child n ->
        let from_fresh = Iper.Table.mem fresh_prev child in
        List.iter
          (fun ip ->
            if not (Iper.Table.mem met ip) then (
              Iper.Table.replace met ip ();
              Iper.Table.replace fresh ip ();
              if not (Inbreeding.unknown g ip) then incr fresh_known);
            if from_fresh then incr edges;
            if not (Inbreeding.unknown g ip) then (
              let t = tally gen ip in
              if not (Iper.Table.mem next ip) then (
                incr present;
                period := merge !period t.t_span);
              paths := add !paths n;
              t.t_paths <- add t.t_paths n;
              t.t_weight <- t.t_weight +. ldexp (float n) (-gen);
              match t.t_levels with
              | l :: _ when l = gen -> ()
              | _ -> t.t_levels <- gen :: t.t_levels);
            Iper.Table.replace next ip
              (add n (Option.value ~default:0 (Iper.Table.find_opt next ip))))
          (Inbreeding.parents g child))
      curr;
    if Iper.Table.length next = 0 then List.rev acc
    else
      let generation =
        {
          gen;
          paths = !paths;
          present = !present;
          fresh = !fresh_known;
          loops = !edges - Iper.Table.length fresh;
          period = !period;
        }
      in
      loop (gen + 1) next fresh (generation :: acc)
  in
  let single v =
    let t = Iper.Table.create 1 in
    Iper.Table.replace t root v;
    t
  in
  let generations = loop 1 (single 1) (single ()) [] in
  let ancestors =
    Iper.Table.fold
      (fun ip t acc ->
        {
          ip;
          first_gen = t.t_gen;
          multiplicity = t.t_paths;
          levels = List.rev t.t_levels;
          weight = t.t_weight;
        }
        :: acc)
      seen []
  in
  { generations; ancestors }

let walk g0 =
  let root = Inbreeding.root g0 in
  let first = Iper.Table.create 4096 in
  let index = Iper.Table.create 4096 in
  let ups = ref [] in
  let add ip s =
    Iper.Table.replace first ip s;
    Iper.Table.replace index ip (Iper.Table.length index)
  in
  add root Sosa.one;
  let visit (next, at, roots) s ip =
    match Iper.Table.find_opt first ip with
    | Some t -> (next, at, (ip, s, t) :: roots)
    | None ->
        add ip s;
        ((s, ip) :: next, SosaMap.add s ip at, roots)
  in
  let rec loop frontier at roots =
    match frontier with
    | [] -> (at, roots)
    | _ ->
        let next, at, roots =
          List.fold_left
            (fun acc (s, ip) ->
              match Inbreeding.parents g0 ip with
              | [ father; mother ] as l ->
                  let s = Sosa.twice s in
                  let acc = visit (visit acc s father) (Sosa.inc s 1) mother in
                  ups := (ip, l) :: !ups;
                  acc
              | _ -> acc)
            ([], at, roots) frontier
        in
        loop (List.rev next) at roots
  in
  let at, roots =
    loop [ (Sosa.one, root) ] (SosaMap.singleton Sosa.one root) []
  in
  let n = Iper.Table.length index in
  let pos = Iper.Table.find index in
  let g =
    {
      ipers = Array.make n root;
      up = Array.make n [||];
      mark = Array.make n 0;
      seen = Array.make n 0;
      stamp = 0;
    }
  in
  Iper.Table.iter (fun ip i -> g.ipers.(i) <- ip) index;
  List.iter
    (fun (ip, l) -> g.up.(pos ip) <- Array.of_list (List.map pos l))
    !ups;
  (at, roots, g, pos)

let rec junction u v =
  let c = compare (Sosa.gen u) (Sosa.gen v) in
  if c > 0 then junction (Sosa.half u) v
  else if c < 0 then junction u (Sosa.half v)
  else if Sosa.eq u v then u
  else junction (Sosa.half u) (Sosa.half v)

let make_link coefficient base at ip u v =
  let family s =
    Driver.get_parents (Driver.poi base (SosaMap.find (Sosa.half s) at))
  in
  let emit partner =
    let j = junction u v in
    let len s = Sosa.gen s - Sosa.gen j - 1 in
    let rec paternal s =
      if Sosa.gen s = Sosa.gen j + 1 then Sosa.even s
      else paternal (Sosa.half s)
    in
    let len1, len2 = if paternal u then (len u, len v) else (len v, len u) in
    let w_partner =
      match partner with Some b -> 1. +. coefficient b | None -> 0.
    in
    let w = 1. +. coefficient ip +. w_partner in
    let contribution = ldexp w (-(len1 + len2 + 1)) in
    Some
      ( j,
        {
          ancestor = ip;
          partner;
          sosa1 = u;
          sosa2 = v;
          len1;
          len2;
          contribution;
        } )
  in
  match (family u, family v) with
  | Some fu, Some fv when Driver.Ifam.equal fu fv ->
      let fam = Driver.foi base fu in
      let father = Driver.get_father fam in
      if Iper.equal ip father then emit (Some (Driver.get_mother fam)) else None
  | _ -> emit None

let rec fold_pairs f acc = function
  | [] -> acc
  | u :: l -> fold_pairs f (List.fold_left (fun acc v -> f acc u v) acc l) l

let stamp g =
  g.stamp <- g.stamp + 1;
  g.stamp

let rec visit g marks s f i =
  if marks.(i) <> s then (
    marks.(i) <- s;
    f i;
    Array.iter (visit g marks s f) g.up.(i))

let above g origin =
  let s = stamp g in
  let count = ref 0 in
  let edges = ref 0 in
  List.iter
    (visit g g.mark s (fun i ->
         incr count;
         edges := !edges + Array.length g.up.(i)))
    origin;
  let n = List.length origin in
  (!count - n, !edges + n - !count)

let common_ancestors g i =
  match g.up.(i) with
  | [| father; mother |] ->
      let s = stamp g in
      visit g g.mark s ignore father;
      let common = ref [] in
      visit g g.seen (stamp g)
        (fun x -> if g.mark.(x) = s then common := x :: !common)
        mother;
      let a = stamp g in
      List.iter
        (fun x -> Array.iter (fun y -> g.mark.(y) <- a) g.up.(x))
        !common;
      List.filter_map
        (fun x -> if g.mark.(x) = a then None else Some g.ipers.(x))
        !common
  | _ -> []

let linked links =
  List.fold_left
    (fun set l ->
      let set = Iper.Set.add l.ancestor set in
      Option.fold ~none:set ~some:(fun b -> Iper.Set.add b set) l.partner)
    Iper.Set.empty links

let total links = List.fold_left (fun s l -> s +. l.contribution) 0. links

let structure ?(limit = max_int) ~coefficient base g =
  let coefficient ip = Option.value ~default:0. (coefficient ip) in
  let at, roots, graph, pos = walk g in
  let occurrences = Iper.Table.create 256 in
  List.iter
    (fun (ip, s, t) ->
      let l =
        Option.value ~default:[ t ] (Iper.Table.find_opt occurrences ip)
      in
      Iper.Table.replace occurrences ip (s :: l))
    roots;
  Iper.Table.filter_map_inplace
    (fun _ l -> Some (List.sort Sosa.compare l))
    occurrences;
  let found =
    Iper.Table.fold
      (fun ip l acc ->
        fold_pairs
          (fun acc u v ->
            match make_link coefficient base at ip u v with
            | Some (j, link) ->
                SosaMap.update j
                  (fun ls -> Some (link :: Option.value ~default:[] ls))
                  acc
            | None -> acc)
          acc l)
      occurrences SosaMap.empty
  in
  let found =
    SosaMap.union
      (fun _ links _ -> Some links)
      found
      (SosaMap.filter_map
         (fun _ ip -> if coefficient ip > 0. then Some [] else None)
         at)
  in
  let closing = Iper.Table.create 256 in
  SosaMap.iter
    (fun j links ->
      Iper.Set.iter
        (fun ip ->
          Iper.Table.replace closing ip
            (j :: Option.value ~default:[] (Iper.Table.find_opt closing ip)))
        (linked links))
    found;
  let make persons occurrences =
    let ip = List.hd persons in
    {
      persons;
      occurrences;
      closing =
        List.sort_uniq Sosa.compare
          (Option.value ~default:[] (Iper.Table.find_opt closing ip));
      above = lazy (above graph (List.map pos persons));
    }
  in
  let known ip = not (Inbreeding.unknown g ip) in
  let rec pair acc = function
    | (s, f, l) :: (s', m, l') :: rest
      when Sosa.even s
           && Sosa.eq s' (Sosa.inc s 1)
           && List.equal Sosa.eq l' (List.map (fun x -> Sosa.inc x 1) l) ->
        let acc =
          match (known f, known m) with
          | true, true -> make [ f; m ] l :: acc
          | true, false -> make [ f ] l :: acc
          | false, true -> make [ m ] l' :: acc
          | false, false -> acc
        in
        pair acc rest
    | (_, ip, l) :: rest ->
        pair (if known ip then make [ ip ] l :: acc else acc) rest
    | [] -> List.rev acc
  in
  let implexes =
    Iper.Table.fold (fun ip l acc -> (List.hd l, ip, l) :: acc) occurrences []
    |> List.sort (fun (a, _, _) (b, _, _) -> Sosa.compare a b)
    |> pair []
  in
  let count = SosaMap.cardinal found in
  if count > limit then { implexes; junctions = []; clusters = []; count }
  else
    let nested =
      SosaMap.mapi
        (fun j links ->
          let jp = SosaMap.find j at in
          if coefficient jp -. total links > 1e-6 then
            let direct = linked links in
            List.filter
              (fun x -> not (Iper.Set.mem x direct))
              (common_ancestors graph (pos jp))
          else [])
        found
    in
    let parent = Iper.Table.create 256 in
    let rec find ip =
      match Iper.Table.find_opt parent ip with
      | Some p when not (Iper.equal p ip) ->
          let r = find p in
          Iper.Table.replace parent ip r;
          r
      | _ -> ip
    in
    let union a b =
      let ra = find a and rb = find b in
      if not (Iper.equal ra rb) then Iper.Table.replace parent ra rb
    in
    SosaMap.iter
      (fun j links ->
        let jp = SosaMap.find j at in
        Iper.Set.iter (union jp) (linked links);
        List.iter (union jp) (SosaMap.find j nested))
      found;
    let groups = Iper.Table.create 64 in
    SosaMap.iter
      (fun j links ->
        let r = find (SosaMap.find j at) in
        let members, common, size =
          Option.value ~default:([], Iper.Set.empty, 0)
            (Iper.Table.find_opt groups r)
        in
        let common =
          List.fold_left
            (fun set x -> Iper.Set.add x set)
            (Iper.Set.union common (linked links))
            (SosaMap.find j nested)
        in
        Iper.Table.replace groups r
          (j :: members, common, size + List.length links))
      found;
    let ids = Iper.Table.create 64 in
    let clusters =
      Iper.Table.fold (fun r g acc -> (r, g) :: acc) groups []
      |> List.stable_sort (fun (_, (_, _, a)) (_, (_, _, b)) -> compare b a)
      |> List.mapi (fun i (r, (members, common, size)) ->
          Iper.Table.replace ids r (i + 1);
          { id = i + 1; members = List.rev members; common; size })
    in
    let rec enclosing s =
      if Sosa.eq s Sosa.one then None
      else
        let s = Sosa.half s in
        if SosaMap.mem s found then Some s else enclosing s
    in
    let by_sosa a b =
      match Sosa.compare a.sosa1 b.sosa1 with
      | 0 -> Sosa.compare a.sosa2 b.sosa2
      | c -> c
    in
    let junctions =
      SosaMap.fold
        (fun j links acc ->
          let person = SosaMap.find j at in
          {
            sosa = j;
            person;
            links = List.sort by_sosa links;
            direct = total links;
            nested = SosaMap.find j nested;
            enclosing = enclosing j;
            cluster = Iper.Table.find ids (find person);
          }
          :: acc)
        found []
      |> List.rev
    in
    { implexes; junctions; clusters; count }
