module Driver = Geneweb_db.Driver
module Index = Geneweb_db.ConsangIndex
module Iper = Driver.Iper

type t = {
  coefficient : float option;
  implexes : int;
  ancestors : int * int;
  descendants : (int * int) option;
}

type graph = {
  ipers : Driver.iper array;
  father : int array;
  mother : int array;
  unknown : bool array;
  index : int Iper.Table.t;
}

exception Over_budget

let budget = 50_000_000

let is_unknown p =
  Driver.Istr.is_quest (Driver.get_first_name p)
  && Driver.Istr.is_quest (Driver.get_surname p)

let graph base root =
  let index = Iper.Table.create 4096 in
  let rec visit order ip =
    if Iper.Table.mem index ip then order
    else (
      Iper.Table.replace index ip (-1);
      let p = Driver.poi base ip in
      let unknown = is_unknown p in
      match Driver.get_parents p with
      | Some ifam ->
          let fam = Driver.foi base ifam in
          let father = Driver.get_father fam in
          let mother = Driver.get_mother fam in
          (ip, unknown, Some (father, mother))
          :: visit (visit order father) mother
      | None -> (ip, unknown, None) :: order)
  in
  let order = Array.of_list (visit [] root) in
  Array.iteri (fun i (ip, _, _) -> Iper.Table.replace index ip i) order;
  let parent pick =
    Array.map
      (fun (_, _, parents) ->
        match parents with
        | Some parents -> Iper.Table.find index (pick parents)
        | None -> -1)
      order
  in
  {
    ipers = Array.map (fun (ip, _, _) -> ip) order;
    father = parent fst;
    mother = parent snd;
    unknown = Array.map (fun (_, unknown, _) -> unknown) order;
    index;
  }

let root g = g.ipers.(0)

let parents g ip =
  let i = Iper.Table.find g.index ip in
  if g.father.(i) < 0 then []
  else [ g.ipers.(g.father.(i)); g.ipers.(g.mother.(i)) ]

let unknown g ip = g.unknown.(Iper.Table.find g.index ip)

let value base entry ip =
  match entry.Index.consang with
  | Index.Known x -> Some x
  | Index.Outdated | Index.Deferred -> None
  | Index.Unset ->
      let c = Driver.get_consang (Driver.poi base ip) in
      if c = Adef.no_consang then None else Some (Adef.float_of_fix c)

let stored base ip = value base (Driver.consang_index base ip) ip

let rank g =
  let n = Array.length g.ipers in
  let rank = Array.make n 0 in
  for i = 0 to n - 1 do
    let up y = if y >= 0 then rank.(y) <- max rank.(y) (rank.(i) + 1) in
    up g.father.(i);
    up g.mother.(i)
  done;
  rank

let ancestors g =
  let n = ref 0 in
  for i = 1 to Array.length g.ipers - 1 do
    if not g.unknown.(i) then incr n
  done;
  (!n, Array.fold_left max 0 (rank g))

let solver base g =
  let n = Array.length g.ipers in
  let rank = rank g in
  let kin =
    Kinship.create ~father:g.father ~mother:g.mother ~rank
      ~consang:(Float.Array.make n 0.)
  in
  let known = Array.make n 0. in
  let next = ref n in
  let fresh = ref [] in
  let resolve i =
    let ip = g.ipers.(i) in
    let entry = Driver.consang_index base ip in
    let x =
      match value base entry ip with
      | Some x -> x
      | None when g.father.(i) < 0 -> 0.
      | None when entry.Index.consang = Index.Deferred -> raise Over_budget
      | None ->
          if Kinship.visited kin > budget then raise Over_budget;
          let x = Kinship.relationship_index kin g.father.(i) g.mother.(i) in
          fresh := (ip, x) :: !fresh;
          x
    in
    known.(i) <- x;
    Kinship.set_consang_index kin i x
  in
  let coefficient i =
    while !next > i do
      resolve (!next - 1);
      decr next
    done;
    known.(i)
  in
  ((fun i -> try Some (coefficient i) with Over_budget -> None), fresh)

let count g =
  let children = Array.make (Array.length g.ipers) 0 in
  let up y = if y >= 0 then children.(y) <- children.(y) + 1 in
  Array.iteri
    (fun i f ->
      up f;
      up g.mother.(i))
    g.father;
  let total = ref 0 in
  Array.iteri
    (fun i n -> if n >= 2 && not g.unknown.(i) then incr total)
    children;
  !total

let known (ip, x) = (ip, fun e -> { e with Index.consang = Index.Known x })

let store base updates =
  match updates with
  | [] -> ()
  | _ ->
      Driver.cache_consang_index base (fun get set ->
          List.iter (fun (ip, f) -> set ip (f (get ip))) updates)

let of_person base ip =
  let entry = Driver.consang_index base ip in
  let given_up = entry.Index.consang = Index.Deferred in
  let result coefficient (implexes, ancestors) =
    { coefficient; implexes; ancestors; descendants = entry.Index.descendants }
  in
  let lineage =
    match (entry.Index.implexes, entry.Index.ancestors) with
    | Some n, Some a -> Some (n, a)
    | _ -> None
  in
  match (value base entry ip, lineage) with
  | (Some _ as coefficient), Some l -> result coefficient l
  | None, Some l when given_up -> result None l
  | coefficient, lineage ->
      let g = graph base ip in
      let solve, fresh = solver base g in
      let coefficient =
        if given_up || coefficient <> None then coefficient else solve 0
      in
      let updates = List.rev_map known !fresh in
      let updates =
        if given_up || coefficient <> None then updates
        else (ip, fun e -> { e with Index.consang = Index.Deferred }) :: updates
      in
      let l, updates =
        match lineage with
        | Some l -> (l, updates)
        | None ->
            let n, a = (count g, ancestors g) in
            ( (n, a),
              if Array.length g.ipers > 1 then
                ( ip,
                  fun e ->
                    { e with Index.implexes = Some n; ancestors = Some a } )
                :: updates
              else updates )
      in
      store base updates;
      result coefficient l

let of_ancestry base root k =
  let g = graph base root in
  let solve, fresh = solver base g in
  let result =
    k g (fun ip -> Option.bind (Iper.Table.find_opt g.index ip) solve)
  in
  store base (List.rev_map known !fresh);
  result
