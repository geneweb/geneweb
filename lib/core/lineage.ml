module Driver = Geneweb_db.Driver
module Collection = Geneweb_db.Collection

type t = {
  father : int array;
  mother : int array;
  unknown : Bytes.t;
  first : int array;
  children : int array;
  stamp : int array;
  arrivals : Bytes.t;
  stack : int array;
  mutable mark : int;
}

let index = Driver.Iper.hash

let make base =
  let n = Driver.nb_of_persons base in
  let father = Array.make n (-1) in
  let mother = Array.make n (-1) in
  let unknown = Bytes.make n '\000' in
  Collection.iter
    (fun ip ->
      let i = index ip in
      let p = Driver.poi base ip in
      if Inbreeding.is_unknown p then Bytes.set unknown i '\001';
      match Driver.get_parents p with
      | Some ifam ->
          let cpl = Driver.foi base ifam in
          father.(i) <- index (Driver.get_father cpl);
          mother.(i) <- index (Driver.get_mother cpl)
      | None -> ())
    (Driver.ipers base);
  let first = Array.make (n + 1) 0 in
  let count j = if j >= 0 then first.(j + 1) <- first.(j + 1) + 1 in
  for i = 0 to n - 1 do
    count father.(i);
    count mother.(i)
  done;
  for i = 1 to n do
    first.(i) <- first.(i) + first.(i - 1)
  done;
  let children = Array.make first.(n) 0 in
  let fill = Array.sub first 0 n in
  let put j i =
    if j >= 0 then (
      children.(fill.(j)) <- i;
      fill.(j) <- fill.(j) + 1)
  in
  for i = 0 to n - 1 do
    put father.(i) i;
    put mother.(i) i
  done;
  {
    father;
    mother;
    unknown;
    first;
    children;
    stamp = Array.make n 0;
    arrivals = Bytes.make n '\000';
    stack = Array.make n 0;
    mark = 0;
  }

let known l i = Bytes.unsafe_get l.unknown i = '\000'

let start l =
  l.mark <- l.mark + 1;
  l.mark

let ancestors_of_parents l f m =
  let mark = start l in
  let top = ref 0 in
  let count = ref 0 in
  let implexes = ref 0 in
  let arrive y =
    if y >= 0 then
      if l.stamp.(y) <> mark then (
        l.stamp.(y) <- mark;
        Bytes.unsafe_set l.arrivals y '\001';
        if known l y then incr count;
        l.stack.(!top) <- y;
        incr top)
      else if Bytes.unsafe_get l.arrivals y = '\001' then (
        Bytes.unsafe_set l.arrivals y '\002';
        if known l y then incr implexes)
  in
  arrive f;
  arrive m;
  while !top > 0 do
    decr top;
    let u = l.stack.(!top) in
    arrive l.father.(u);
    arrive l.mother.(u)
  done;
  (!count, !implexes)

let ancestors l ip =
  let i = index ip in
  ancestors_of_parents l l.father.(i) l.mother.(i)

let descendants_of l i =
  let mark = start l in
  l.stamp.(i) <- mark;
  let top = ref 0 in
  let count = ref 0 in
  let push u =
    for k = l.first.(u) to l.first.(u + 1) - 1 do
      let c = l.children.(k) in
      if l.stamp.(c) <> mark then (
        l.stamp.(c) <- mark;
        if known l c then incr count;
        l.stack.(!top) <- c;
        incr top)
    done
  in
  push i;
  while !top > 0 do
    decr top;
    push l.stack.(!top)
  done;
  !count

let descendants l ip = descendants_of l (index ip)

(* Generations of the longest line, memoized; -1: not computed yet, -2: being
   computed, which a loop of ancestors would reach (counted as 0). *)
let generations next n =
  let memo = Array.make n (-1) in
  let rec gen i =
    match memo.(i) with
    | -2 -> 0
    | -1 ->
        memo.(i) <- -2;
        let g = next i (fun j -> 1 + gen j) in
        memo.(i) <- g;
        g
    | g -> g
  in
  gen

type record = Driver.iper * int * int

type records = {
  ancestors : record list;
  descendants : record list;
  line : Driver.iper * Driver.iper * int;
  ancestor_sizes : int array;
  descendant_sizes : int array;
}

let sizes l count =
  let t = Array.make 10 0 in
  Array.iteri
    (fun i c ->
      if c > 0 && known l i then (
        let k = ref 0 and x = ref c in
        while !x >= 10 do
          x := !x / 10;
          incr k
        done;
        t.(!k) <- t.(!k) + 1))
    count;
  t

let walk l up i f =
  let mark = start l in
  let top = ref 0 in
  let push y =
    if y >= 0 && l.stamp.(y) <> mark then (
      l.stamp.(y) <- mark;
      f y;
      l.stack.(!top) <- y;
      incr top)
  in
  push i;
  while !top > 0 do
    decr top;
    let u = l.stack.(!top) in
    if up then (
      push l.father.(u);
      push l.mother.(u))
    else
      for k = l.first.(u) to l.first.(u + 1) - 1 do
        push l.children.(k)
      done
  done

let leaders l ipers count gen =
  let n = Array.length count in
  let order = Array.init n Fun.id in
  Array.sort (fun a b -> compare count.(b) count.(a)) order;
  let related = Bytes.make n '\000' in
  let mark j = Bytes.unsafe_set related j '\001' in
  let rec pick k left acc =
    if k = n || left = 0 || count.(order.(k)) = 0 then List.rev acc
    else
      let i = order.(k) in
      if Bytes.get related i = '\001' || not (known l i) then
        pick (k + 1) left acc
      else (
        walk l true i mark;
        walk l false i mark;
        pick (k + 1) (left - 1) ((ipers.(i), count.(i), gen i) :: acc))
  in
  pick 0 10 []

let compute ?progress base =
  let l = make base in
  let n = Array.length l.father in
  let up =
    generations
      (fun i gen ->
        if l.father.(i) < 0 then 0
        else max (gen l.father.(i)) (gen l.mother.(i)))
      n
  in
  let down =
    generations
      (fun i gen ->
        let g = ref 0 in
        for k = l.first.(i) to l.first.(i + 1) - 1 do
          g := max !g (gen l.children.(k))
        done;
        !g)
      n
  in
  let ipers = Array.make n Driver.Iper.dummy in
  let anc = Array.make n 0 in
  let desc = Array.make n 0 in
  let families = Driver.ifams base in
  let total = Driver.nb_of_families base + n in
  let done_ = ref 0 in
  let step () =
    incr done_;
    match progress with Some f -> f !done_ total | None -> ()
  in
  Driver.update_consang_index ~counts:true base @@ fun get set _ ->
  let set ip f = set ip (f (get ip)) in
  Collection.iter
    (fun ifam ->
      step ();
      let fam = Driver.foi base ifam in
      let children = Driver.get_children fam in
      if Array.length children > 0 then
        let i = index children.(0) in
        let a, implexes = ancestors_of_parents l l.father.(i) l.mother.(i) in
        let g = up i in
        Array.iter
          (fun ip ->
            anc.(index ip) <- a;
            set ip (fun e ->
                {
                  e with
                  Geneweb_db.ConsangIndex.implexes = Some implexes;
                  ancestors = Some (a, g);
                }))
          children)
    families;
  Collection.iter
    (fun ip ->
      step ();
      let i = index ip in
      let d = descendants_of l i in
      ipers.(i) <- ip;
      desc.(i) <- d;
      set ip (fun e ->
          let e =
            if l.father.(i) < 0 then
              {
                e with
                Geneweb_db.ConsangIndex.implexes = Some 0;
                ancestors = Some (0, 0);
              }
            else e
          in
          { e with Geneweb_db.ConsangIndex.descendants = Some (d, down i) }))
    (Driver.ipers base);
  let top = ref 0 in
  for i = 1 to n - 1 do
    if known l i && down i > down !top then top := i
  done;
  let rec bottom i =
    let next = ref (-1) in
    for k = l.first.(i) to l.first.(i + 1) - 1 do
      let c = l.children.(k) in
      if 1 + down c = down i then next := c
    done;
    if !next < 0 then i else bottom !next
  in
  {
    ancestors = leaders l ipers anc up;
    descendants = leaders l ipers desc down;
    line = (ipers.(!top), ipers.(bottom !top), down !top);
    ancestor_sizes = sizes l anc;
    descendant_sizes = sizes l desc;
  }
