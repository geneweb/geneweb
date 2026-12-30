(* Copyright (c) 1998-2007 INRIA *)
open Config
open Def
open Util
module StrSet = Mutil.StrSet
module Driver = Geneweb_db.Driver
module Gutil = Geneweb_db.Gutil
module Iper = Driver.Iper

(* ========================================================================= *)
(* Section 1: Module setup and configuration utilities                       *)
(* ========================================================================= *)
let src = Logs.Src.create ~doc:"Some" "SOME"

module Log = (val Logs.src_log src : Logs.LOG)

module AliasCache = struct
  type t = (Driver.Iper.t, string option) Hashtbl.t

  let create () : t = Hashtbl.create 200

  (* Never downgrade: a person already recorded with an alias keeps it.
     Several passes (permutations, phonetic classification) register the
     same persons again as direct and used to erase the [alias] tag. *)
  let add_direct (cache : t) iper =
    if not (Hashtbl.mem cache iper) then Hashtbl.replace cache iper None

  let add_alias (cache : t) iper alias_str =
    Hashtbl.replace cache iper (Some alias_str)

  let get_alias (cache : t) iper =
    match Hashtbl.find_opt cache iper with Some (Some s) -> Some s | _ -> None
end

let get_extra_surnames conf =
  let rec loop i acc =
    match p_getenv conf.env ("v" ^ string_of_int i) with
    | Some s when s <> "" -> loop (i + 1) (s :: acc)
    | _ -> List.rev acc
  in
  loop 1 []

let extra_surname_url_params conf =
  let rec loop i buf =
    match p_getenv conf.env ("v" ^ string_of_int i) with
    | Some s when s <> "" ->
        Buffer.add_string buf "&v";
        Buffer.add_string buf (string_of_int i);
        Buffer.add_char buf '=';
        Buffer.add_string buf (Mutil.encode s :> string);
        loop (i + 1) buf
    | _ -> Buffer.contents buf
  in
  loop 1 (Buffer.create 64)

(* TODO: generic functions, expose in perso.ml? *)
let url_excluding conf exclude_keys =
  let add_keys set kvs =
    List.fold_left (fun acc (k, _) -> StrSet.add k acc) set kvs
  in
  let header_keys = add_keys (add_keys StrSet.empty conf.henv) conf.senv in
  let suffix =
    List.filter_map
      (fun (k, v) ->
        if k = "" || StrSet.mem k header_keys || List.mem k exclude_keys then
          None
        else Some (k ^ "=" ^ Adef.as_string v))
      conf.env
    |> String.concat "&"
  in
  (commd conf :> string) ^ suffix

let url_removing_extra conf remove_index =
  let extras = get_extra_surnames conf in
  (* List.filteri requires OCaml >= 4.12 *)
  let remaining =
    extras
    |> List.mapi (fun i x -> (i, x))
    |> List.filter (fun (i, _) -> i <> remove_index)
    |> List.map snd
  in
  let all_vi_keys =
    List.init (List.length extras) (fun i -> "v" ^ string_of_int (i + 1))
  in
  let base_url = url_excluding conf all_vi_keys in
  let buf = Buffer.create 128 in
  Buffer.add_string buf base_url;
  List.iteri
    (fun i sn ->
      Buffer.add_string buf "&v";
      Buffer.add_string buf (string_of_int (i + 1));
      Buffer.add_char buf '=';
      Buffer.add_string buf (Mutil.encode sn :> string))
    remaining;
  Buffer.contents buf

let name_unaccent s =
  let rec copy i len =
    if i = String.length s then Buff.get len
    else
      let t, j = Name.unaccent_utf_8 false s i in
      copy j (Buff.mstore len t)
  in
  copy 0 0

let not_found conf txt x =
  let title _ =
    Output.print_sstring conf (Utf8.capitalize_fst txt);
    Output.print_sstring conf (transl conf ":");
    Output.print_sstring conf {| "|};
    Output.print_string conf (Util.escape_html x);
    Output.print_sstring conf {|"|}
  in
  Hutil.header ~error:true conf title;
  Hutil.trailer conf

let surname_not_found conf = not_found conf (transl conf "surname not found")

let mk_specify_title conf kw n _ =
  Output.print_sstring conf (Utf8.capitalize_fst kw);
  Output.print_sstring conf {| "|};
  Output.print_string conf (escape_html n);
  Output.print_sstring conf {|"|};
  Output.print_sstring conf (transl conf ":");
  Output.print_sstring conf {| |};
  Output.print_sstring conf (transl conf "specify")

(* ========================================================================= *)
(* Section 2: Variant controls and navigation UI helpers                     *)
(* ========================================================================= *)
let print_variant_controls conf suggestions =
  let extra = get_extra_surnames conf in
  Output.print_sstring conf
    {|<input type="text" list="sn-var-dl" id="sn-var-in"
  class="form-control form-control-sm ms-3" style="width:10em"
  autocomplete="off">
<button type="button" id="sn-var-btn"
  class="btn btn-outline-secondary btn-sm mx-0"
  title="Add surname variant">
<i class="fa fa-plus"></i></button><div class="col flex-wrap px-1">|};
  List.iteri
    (fun i sn ->
      Output.printf conf
        {|<a href="%s"
 class="badge text-bg-primary me-1 mb-1"
>%s <i class="fa fa-xmark ms-1"></i></a>|}
        (url_removing_extra conf i)
        (Util.escape_html sn :> string))
    extra;
  (* datalist *)
  Output.print_sstring conf {|<datalist id="sn-var-dl">|};
  List.iter
    (fun sn ->
      Output.printf conf {|<option value="%s">|} (Util.escape_html sn :> string))
    suggestions;
  Output.print_sstring conf
    {|</datalist></div>
<script>
(function(){
 var b=document.getElementById("sn-var-btn"),
     i=document.getElementById("sn-var-in");
 if(!b||!i)return;
 function go(){
  var v=i.value.trim();if(!v)return;
  var u=new URL(location.href),vl=v.toLowerCase();
  if(u.searchParams.get("v")&&
     u.searchParams.get("v").toLowerCase()===vl)
    {i.value="";return;}
  var n=1;
  while(u.searchParams.has("v"+n)){
   if(u.searchParams.get("v"+n).toLowerCase()===vl)
     {i.value="";return;}
   n++;}
  u.searchParams.set("v"+n,v);
  location.href=u.toString();}
 b.addEventListener("click",go);
 i.addEventListener("keydown",function(e){
  if(e.key==="Enter"){e.preventDefault();go();}});
})();
</script>|}

let other_names_notif conf pn =
  let query = String.map (function '/' -> ' ' | c -> c) pn |> String.trim in
  Notif.info ~mode:Notif.Dismissible
    ~title:(Utf8.capitalize_fst (transl conf "NOTIF_TT other possibilities"))
    (Printf.sprintf
       {|<a href="%sm=S&pn=%s&other_names=on" rel="nofollow">%s</a>|}
       (commd conf :> string)
       (Mutil.encode pn :> string)
       (Printf.sprintf
          (ftransl conf "NOTIF all results for %s")
          (escape_html query :> string)));
  Notif.inject_pending conf

let print_nav_variant_bar conf suggestions ~current_mode ~name ?branch_count ()
    =
  let display_by =
    Utf8.capitalize_fst (transl_nth conf "display by/branch/alphabetic order" 0)
  in
  let branch_l = transl_nth conf "display by/branch/alphabetic order" 1 in
  let alpha_l = transl_nth conf "display by/branch/alphabetic order" 2 in
  let branch_url =
    Util.url_set_aux conf
      (Util.commd conf :> string)
      [ "m"; "pn"; "p"; "n"; "o"; "v" ]
      [ "N"; ""; ""; ""; ""; name ]
  in
  let alpha_url =
    Util.url_set_aux conf
      (Util.commd conf :> string)
      [ "m"; "pn"; "p"; "n"; "o"; "v" ]
      [ "N"; ""; ""; ""; "i"; name ]
  in
  Output.printf conf
    {|<div class="d-flex align-items-center flex-wrap mb-3">
<div>%s|}
    display_by;
  (match current_mode with
  | `Branch ->
      Output.printf conf {|<i class="fa fa-code-fork ms-3 me-1"></i>%s|}
        branch_l;
      (match branch_count with
      | Some n -> Output.printf conf " (%d)" n
      | None -> ());
      Output.printf conf
        {|<i class="fa fa-arrow-down-a-z ms-3 me-1"></i><a href="%s"
rel="nofollow">%s</a>|}
        alpha_url alpha_l
  | `Alphabetic ->
      Output.printf conf
        {|<i class="fa fa-code-fork ms-3 me-1"></i><a href="%s"
rel="nofollow">%s</a>|}
        branch_url branch_l;
      Output.printf conf {|<i class="fa fa-arrow-down-a-z ms-3 me-1"></i>%s|}
        alpha_l);
  Output.print_sstring conf {|</div>|};
  print_variant_controls conf suggestions;
  Output.print_sstring conf {|</div>|}

let print_firstname_variants conf ?(filter = true) variants_set =
  if not (StrSet.is_empty variants_set) then
    (* The first name queried: p=, or the part before '/' of pn=fn/
       (the main-box first-name search), or v=. *)
    let query =
      let pn_fn () =
        match p_getenv conf.env "pn" with
        | Some pn -> (
            match String.index_opt pn '/' with
            | Some i -> Some (String.trim (String.sub pn 0 i))
            | None -> None)
        | None -> None
      in
      match p_getenv conf.env "p" with
      | Some q -> Name.lower q
      | None -> (
          match pn_fn () with
          | Some q -> Name.lower q
          | None -> (
              match p_getenv conf.env "v" with
              | Some q -> Name.lower q
              | None -> ""))
    in
    let filtered_variants =
      if filter && query <> "" then
        StrSet.filter
          (fun fn ->
            let fn_lower = Name.lower fn in
            Mutil.contains fn_lower query)
          variants_set
      else variants_set
    in
    if not (StrSet.is_empty filtered_variants) then (
      Output.print_sstring conf {|<div class="fw-bold mb-3">|};
      let title = Utf8.capitalize_fst (transl conf "search exact") in
      Mutil.list_iter_first
        (fun first fn ->
          if not first then Output.print_sstring conf ", ";
          Output.printf conf {|<a href="%sm=S&p=%s&t=A" title="%s">%s</a>|}
            (commd conf :> string)
            (Mutil.encode fn :> string)
            title
            (escape_html fn :> string))
        (StrSet.elements filtered_variants);
      Output.print_sstring conf "</div>\n")

(* ========================================================================= *)
(* Section 3: Person matching and absolute search primitives                 *)
(* ========================================================================= *)
let persons_of_fsname conf base base_strings_of_fsname find proj x =
  let istrl = base_strings_of_fsname base x in
  let x_crushed = Name.crush_lower x in
  let x_lower = Name.lower x in
  let x_stripped = Name.strip_lower x in
  let particles = Driver.base_particles base in
  let l =
    List.fold_right
      (fun istr l ->
        let str = Mutil.nominative (Driver.sou base istr) in
        if
          Name.crush_lower str = x_crushed
          || List.mem x_crushed
               (List.map Name.crush_lower (Mutil.surnames_pieces str))
          || List.mem x_crushed
               (List.map Name.crush_lower
                  (Mutil.surname_components particles str))
        then
          let iperl = find istr in
          let iperl =
            List.fold_left
              (fun iperl iper ->
                if Driver.Istr.equal (proj (pget conf base iper)) istr then
                  iper :: iperl
                else iperl)
              [] iperl
          in
          if iperl = [] then l else (str, istr, iperl) :: l
        else l)
      istrl []
  in
  let l, name_inj =
    match List.filter (fun (str, _, _) -> x_lower = Name.lower str) l with
    | _ :: _ as l1 -> (l1, Name.lower)
    | [] -> (
        match
          List.filter (fun (str, _, _) -> x_stripped = Name.strip_lower str) l
        with
        | _ :: _ as l1 -> (l1, Name.strip_lower)
        | [] -> (l, Name.crush_lower))
  in
  (l, name_inj)

let persons_of_absolute base_strings_of persons_of get_field conf base x =
  let istrl = base_strings_of base x in
  List.fold_right
    (fun istr l ->
      let str = Mutil.nominative (Driver.sou base istr) in
      if str = x then
        let iperl = Driver.spi_find (persons_of base) istr in
        let iperl =
          List.fold_left
            (fun iperl iper ->
              let p = pget conf base iper in
              if
                Driver.Istr.equal (get_field p) istr
                && GWPARAM.p_auth_sp conf base p
              then iper :: iperl
              else iperl)
            [] iperl
        in
        if iperl = [] then l else (str, istr, iperl) :: l
      else l)
    istrl []

let persons_of_absolute_surname =
  persons_of_absolute Driver.base_strings_of_surname Driver.persons_of_surname
    Driver.get_surname

let has_children_with_that_name conf base des names =
  let absolute = p_getenv conf.env "t" = Some "A" in
  let norm = if absolute then Fun.id else Name.lower in
  let targets =
    List.fold_left (fun acc s -> StrSet.add (norm s) acc) StrSet.empty names
  in
  Array.exists
    (fun ip ->
      StrSet.mem (norm (Driver.p_surname base (pget conf base ip))) targets)
    (Driver.get_children des)

let collect_surname_suggestions conf base iperl known =
  let norm = Name.lower in
  let known_set =
    List.fold_left (fun acc s -> StrSet.add (norm s) acc) StrSet.empty known
  in
  let suggestions = Hashtbl.create 64 in
  let try_add sn =
    let k = norm sn in
    if
      sn <> "?" && k <> ""
      && (not (StrSet.mem k known_set))
      && not (Hashtbl.mem suggestions k)
    then Hashtbl.replace suggestions k sn
  in
  List.iter
    (fun ip ->
      let p = pget conf base ip in
      if GWPARAM.p_auth_sp conf base p then begin
        List.iter
          (fun istr -> try_add (Driver.sou base istr))
          (Driver.get_surnames_aliases p);
        Array.iter
          (fun ifam ->
            Array.iter
              (fun cip -> try_add (Driver.p_surname base (pget conf base cip)))
              (Driver.get_children (Driver.foi base ifam)))
          (Driver.get_family p)
      end)
    iperl;
  let raw = Hashtbl.fold (fun _ v acc -> v :: acc) suggestions [] in
  let first_lower s =
    if s = "" then ""
    else
      let len = Utf8.next s 0 in
      Name.lower (String.sub s 0 len)
  in
  let initials =
    List.filter_map
      (fun s ->
        let fl = first_lower s in
        if fl = "" then None else Some fl)
      known
    |> List.sort_uniq String.compare
  in
  let starts_like s = List.mem (first_lower s) initials in
  let pri, rest = List.partition starts_like raw in
  List.sort Gutil.alphabetic_order pri @ List.sort Gutil.alphabetic_order rest

let search_surname_list conf base x =
  let raw, name_inj =
    if p_getenv conf.env "t" = Some "A" then
      (persons_of_absolute_surname conf base x, fun x -> x)
    else if x = "" then ([], fun _ -> assert false)
    else
      persons_of_fsname conf base Driver.base_strings_of_surname
        (Driver.spi_find (Driver.persons_of_surname base))
        Driver.get_surname x
  in
  (* Aggregate raw entries by Name.lower str:
     - merge StrSet of original strings sharing the same lower form
     - accumulate iperl (using rev_append to avoid quadratic @)
     A single Hashtbl pass replaces the former
     [List.fold_right merge_insert] which was O(N^2).
     The trailing fold collecting iperl is folded in here too. *)
  let groups : (string, StrSet.t * Driver.iper list) Hashtbl.t =
    Hashtbl.create (List.length raw)
  in
  let all_iperl = ref Iper.Set.empty in
  List.iter
    (fun (str, _, iperl) ->
      let key = Name.lower str in
      let strl, prev_iperl =
        match Hashtbl.find_opt groups key with
        | Some (s, ipl) -> (StrSet.add str s, List.rev_append iperl ipl)
        | None -> (StrSet.singleton str, iperl)
      in
      Hashtbl.replace groups key (strl, prev_iperl);
      List.iter (fun ip -> all_iperl := Iper.Set.add ip !all_iperl) iperl)
    raw;
  let list =
    Hashtbl.fold (fun k v acc -> (k, v) :: acc) groups []
    |> List.sort (fun (k1, _) (k2, _) -> String.compare k1 k2)
  in
  (list, Iper.Set.elements !all_iperl, name_inj)

(* ========================================================================= *)
(* Section 4: Sorting and titles processing for specify                      *)
(* ========================================================================= *)
let process_titles conf base n p =
  let n_crushed = Name.crush_lower n in
  let tl = ref [] in
  let add_title t =
    tl :=
      let rec add_rec = function
        | t1 :: tl1 ->
            if
              Driver.Istr.equal t1.t_ident t.t_ident
              && Driver.Istr.equal t1.t_place t.t_place
            then t1 :: tl1
            else t1 :: add_rec tl1
        | [] -> [ t ]
      in
      add_rec !tl
  in
  let compare_and_add t pn =
    let pn = Driver.sou base pn in
    if Name.crush_lower pn = n_crushed then add_title t
    else
      match Driver.get_qualifiers p with
      | nn :: _ ->
          let nn = Driver.sou base nn in
          if Name.crush_lower (pn ^ " " ^ nn) = n_crushed then add_title t
      | _ -> ()
  in
  List.iter
    (fun t ->
      match (t.t_name, Driver.get_public_name p) with
      | Tname s, _ -> compare_and_add t s
      | _, pn when Driver.sou base pn <> "" -> compare_and_add t pn
      | _ -> ())
    (nobtit conf base p);
  !tl

let sort_by_birth_date persons_with_titles =
  let with_dates =
    List.rev_map
      (fun (p, tl) ->
        let bi = Driver.get_birth p in
        let bi = if bi = Date.cdate_None then Driver.get_baptism p else bi in
        (p, tl, Date.cdate_to_dmy_opt bi))
      persons_with_titles
  in
  List.sort
    (fun (_, _, dmy1) (_, _, dmy2) -> Option.compare Date.compare_dmy dmy2 dmy1)
    with_dates
  |> List.rev_map (fun (p, tl, _) -> (p, tl))

let sort_by_first_name base persons_with_titles =
  let with_fn =
    List.rev_map
      (fun (p, tl) ->
        let fn = Driver.get_first_name p in
        (p, tl, fn))
      persons_with_titles
  in
  List.sort
    (fun (_, _, fn1) (_, _, fn2) ->
      Geneweb_db.Dutil.compare_fnames
        (name_unaccent (Driver.sou base fn1))
        (name_unaccent (Driver.sou base fn2)))
    with_fn
  |> List.map (fun (p, tl, _) -> (p, tl))

(* Sort by first-name exact match first (score 0), then by birth (or baptism) date within
   each tier.  Used for spouse lists so that e.g. "Annie" appears before "Anne"
   when the query is "annie vivier", regardless of birth-date ordering. *)
let first_name_matches base query =
  let query_lower = Name.lower query in
  fun p -> Name.lower (Driver.sou base (Driver.get_first_name p)) = query_lower

(* Edit distance between two strings, byte by byte. *)
let edit_distance a b =
  let la = String.length a and lb = String.length b in
  let prev = Array.init (lb + 1) Fun.id and cur = Array.make (lb + 1) 0 in
  for i = 1 to la do
    cur.(0) <- i;
    for j = 1 to lb do
      let cost = if a.[i - 1] = b.[j - 1] then 0 else 1 in
      cur.(j) <- min (min (prev.(j) + 1) (cur.(j - 1) + 1)) (prev.(j - 1) + cost)
    done;
    Array.blit cur 0 prev 0 (lb + 1)
  done;
  prev.(lb)

(* Closeness of the surname of [p] to the queried surname [query]: the
   smallest edit distance between Name.lower of the query and of the
   surname, one of its pieces or one of its components.  0 for the queried
   surname itself. *)
let surname_distance base query =
  let q = Name.lower query in
  let particles = Driver.base_particles base in
  fun p ->
    let sn = Driver.p_surname base p in
    List.fold_left
      (fun d s -> min d (edit_distance q (Name.lower s)))
      max_int
      ((sn :: Mutil.surnames_pieces sn) @ Mutil.surname_components particles sn)

(* Stable sort of [persons_with_titles] by closeness of their surname to
   [query]: the order given (birth date or first name) is kept among
   persons at the same distance. *)
let sort_by_surname_distance base query persons_with_titles =
  let dist = surname_distance base query in
  persons_with_titles
  |> List.map (fun ((p, _) as pt) -> (dist p, pt))
  |> List.stable_sort (fun (d1, _) (d2, _) -> compare d1 d2)
  |> List.map snd

let sort_by_fn_relevance_then_date base query persons_with_titles =
  let first_name_matches_query = first_name_matches base query in
  let birth_or_baptism_dmy p =
    let b = Driver.get_birth p in
    let b = if b = Date.cdate_None then Driver.get_baptism p else b in
    Date.cdate_to_dmy_opt b
  in
  (* Decorate: compute each sort key once — the accessors are costly. *)
  persons_with_titles
  |> List.map (fun ((p, _) as pt) ->
      (first_name_matches_query p, birth_or_baptism_dmy p, pt))
  |> List.sort (fun (m1, d1, _) (m2, d2, _) ->
      let c = Bool.compare m2 m1 in
      (* note the arguments order *)
      if c <> 0 then c else Option.compare Date.compare_dmy d1 d2)
  |> List.map (fun (_, _, pt) -> pt)

(* ========================================================================= *)
(* Section 5: Result list rendering primitives                               *)
(* ========================================================================= *)
let first_char s =
  (* Si la personne n'a pas de prénom/nom, on renvoie '?' *)
  if s = "" then "?"
  else
    let len = Utf8.next s 0 in
    if len < String.length s then String.sub s 0 len else s

let print_elem conf base ~lives alias_cache is_surname ?(rev = false) (p, xl) =
  Mutil.list_iter_first
    (fun first x ->
      let iper = Driver.get_iper x in
      if not first then
        Output.print_sstring conf "</span></li><li><span class=\"fa-li\">";
      let sosa_num = SosaCache.get_sosa_person x in
      if Geneweb_sosa.gt sosa_num Geneweb_sosa.zero then
        SosaCache.print_sosa conf base x true
      else Output.print_sstring conf {|<span class="bullet">•</span>|};
      Output.print_sstring conf "</span>";
      let buf = Buffer.create 512 in
      Printf.bprintf buf {|<a href="%s%s" id="i%s">|}
        (commd conf :> string)
        (acces conf base x :> string)
        (Driver.Iper.to_string iper :> string);
      if is_surname then
        let fn = escape_html @@ Driver.p_first_name base x in
        let sn_particle =
          if rev then
            escape_html @@ surname_particle base (Driver.p_surname base x)
          else escape_html @@ surname_particle base p
        in
        let sn_without =
          if rev then
            escape_html
            @@ surname_without_particle base (Driver.p_surname base x)
          else escape_html @@ surname_without_particle base p
        in
        if rev then (
          Buffer.add_string buf (fn :> string);
          Buffer.add_string buf " ";
          Buffer.add_string buf (sn_without :> string);
          Buffer.add_string buf (sn_particle :> string))
        else (
          Buffer.add_string buf (sn_without :> string);
          Buffer.add_string buf (sn_particle :> string);
          Buffer.add_string buf " ";
          Buffer.add_string buf (fn :> string))
      else
        Buffer.add_string buf
          (if p = "" then (Adef.escaped "?" :> string)
           else (escape_html p :> string));
      Buffer.add_string buf "</a>";
      (match AliasCache.get_alias alias_cache (Driver.get_iper x) with
      | Some alias -> Printf.bprintf buf " [%s]" (escape_html alias :> string)
      | None -> ());
      Buffer.add_string buf
        (DateDisplay.short_dates_text ~lives conf base x :> string);
      Output.print_sstring conf (Buffer.contents buf);
      specify_homonymous conf base x true)
    xl

let print_person_list ?(mention = fun _ -> None) conf base ~lives alias_cache
    query title_opt persons_with_titles =
  match persons_with_titles with
  | [] -> ()
  | _ ->
      (match title_opt with
      | Some title ->
          Output.print_sstring conf title;
          Output.print_sstring conf "\n"
      | None -> ());
      Output.print_sstring conf {|<ul class="fa-ul">|};
      Output.print_sstring conf "\n";
      List.iter
        (fun (p, _titles) ->
          Output.print_sstring conf {|<li><span class="fa-li">|};
          Output.print_sstring conf "\n";
          let sosa_num = SosaCache.get_sosa_person p in
          if Geneweb_sosa.gt sosa_num Geneweb_sosa.zero then
            SosaCache.print_sosa conf base p true
          else Output.print_sstring conf {|<span class="bullet">•</span>|};
          Output.print_sstring conf "</span>";
          let alias = AliasCache.get_alias alias_cache (Driver.get_iper p) in
          let snalias =
            Driver.get_surnames_aliases p |> List.map (Driver.sou base)
          in
          let snalias =
            match mention p with
            | Some _ as m -> m
            | None when snalias = [] -> None
            | None -> (
                try Some (List.find (fun al -> Name.lower al = query) snalias)
                with Not_found -> None)
          in
          Update.print_person_parents_and_spouses ~lives conf base ~alias
            ~snalias p;
          Output.print_sstring conf "</li>\n")
        persons_with_titles;
      Output.print_sstring conf "</ul>\n"

let print_alphabetic_index conf list extract_name count_persons threshold =
  let letter_groups =
    let group_by_letter items =
      List.fold_left
        (fun acc item ->
          let name = extract_name item in
          let first_letter =
            if String.length name > 0 then
              String.uppercase_ascii (String.sub name 0 1)
            else "?"
          in
          match acc with
          | (letter, entries) :: rest when letter = first_letter ->
              (letter, item :: entries) :: rest
          | _ -> (first_letter, [ item ]) :: acc)
        [] items
      |> List.rev_map (fun (letter, entries) -> (letter, List.rev entries))
    in
    group_by_letter list
  in
  if List.length letter_groups > threshold then (
    Output.printf conf {|<div class="mb-2 ms-3">|};
    List.iter
      (fun (letter, entries) ->
        let total_entries = List.length entries in
        let total_persons =
          List.fold_left (fun acc item -> acc + count_persons item) 0 entries
        in
        Output.printf conf
          {|<a href="#%s" class="btn btn-outline-secondary btn-sm me-1 mb-1" title="%d %s, %d %s">%s</a>|}
          letter total_entries
          (transl_nth conf "surname/surnames"
             (if total_entries = 1 then 0 else 1))
          total_persons
          (transl_nth conf "person/persons"
             (if total_persons = 1 then 0 else 1))
          letter)
      letter_groups;
    Output.printf conf {|</div>|};
    true)
  else false

let bullet_sel_txt = Adef.safe "o"
let bullet_unsel_txt = Adef.safe "+"
let bullet_nosel_txt = Adef.safe "o"

let print_selection_bullet conf = function
  | Some (txt, sel) ->
      let req : Adef.encoded_string =
        List.fold_left
          (fun (req : Adef.encoded_string) (k, (v : Adef.encoded_string)) ->
            if (not sel) && k = "u" && v = txt then req
            else
              let s : Adef.encoded_string = Adef.encoded k ^^^ "=" ^<^ v in
              if (req :> string) = "" then s else req ^^^ "&" ^<^ s)
          (Adef.encoded "") conf.env
      in
      Output.print_sstring conf {|<a id="if|};
      Output.print_string conf txt;
      Output.print_sstring conf {|" href="|};
      Output.print_string conf (prefix_base conf);
      Output.print_string conf req;
      if sel then Output.print_string conf ("&u=" ^<^ txt);
      if sel || List.mem_assoc "u" conf.env then
        Output.print_string conf ("#if" ^<^ txt);
      Output.print_sstring conf {|" rel="nofollow">|};
      Output.print_string conf
        (if sel then bullet_sel_txt else bullet_unsel_txt);
      Output.print_sstring conf "</a>\n"
  | None ->
      Output.print_string conf bullet_nosel_txt;
      Output.print_sstring conf "\n"

let unselected_bullets conf =
  List.fold_left
    (fun sl (k, v) ->
      try if k = "u" then Driver.Ifam.of_string (Mutil.decode v) :: sl else sl
      with Failure _ -> sl)
    [] conf.env

let alphabetic1 n1 n2 = Gutil.alphabetic_utf_8 n1 n2

type 'a branch_head = { bh_ancestor : 'a; bh_well_named_ancestors : 'a list }

(* Receives the names_set and primary_set already computed
   by the caller to avoid rebuilding them on each branch traversal.
   names_set and primary_set are Sets of Name.lower-normalized strings. *)
let print_branch conf base ~lives psn ~names_set ~primary_set names =
  let unsel_list = unselected_bullets conf in
  let absolute = p_getenv conf.env "t" = Some "A" in
  let strict_names_set =
    if absolute then
      List.fold_left (fun s x -> StrSet.add x s) StrSet.empty names
    else StrSet.empty
  in
  let child_keeps_name p =
    if absolute then StrSet.mem (Driver.p_surname base p) strict_names_set
    else true
  in
  let rec loop p =
    let u = pget conf base (Driver.get_iper p) in
    let family_list =
      Array.map
        (fun ifam ->
          let fam = Driver.foi base ifam in
          let c = Gutil.spouse (Driver.get_iper p) fam in
          let c = pget conf base c in
          let down = has_children_with_that_name conf base fam names in
          let down =
            if
              Driver.get_sex p = Female
              && StrSet.mem (Name.lower (Driver.p_surname base c)) names_set
            then false
            else down
          in
          let i = ifam in
          let sel = not (List.mem i unsel_list) in
          ( fam,
            c,
            if down then Some (Mutil.encode @@ Driver.Ifam.to_string i, sel)
            else None ))
        (Driver.get_family u)
    in
    let first_select =
      if family_list = [||] then None
      else (fun (_, _, s) -> s) (Array.unsafe_get family_list 0)
    in
    let print_elem p with_link with_id with_sn =
      let render p =
        if with_link then
          if with_id then Util.reference conf base p
          else Util.reference_noid conf base p
        else fun s -> s
      in
      SosaCache.print_sosa conf base p with_link;
      let open_tag, close_tag =
        if with_link then ("<strong>", "</strong>") else ("<em>", "</em>")
      in
      Output.print_sstring conf open_tag;
      Output.print_string conf
        (render p
           (if
              (not psn) && (not with_sn)
              && StrSet.mem (Name.lower (Driver.p_surname base p)) primary_set
            then gen_person_text ~sn:false conf base p
            else gen_person_text conf base p));
      Output.print_sstring conf close_tag;
      Output.print_string conf (DateDisplay.short_dates_text ~lives conf base p);
      Output.print_sstring conf "\n"
    in
    Output.print_sstring conf "<li>";
    print_selection_bullet conf first_select;
    print_elem p true true false;
    let has_family = Array.length (Driver.get_family u) <> 0 in
    if has_family then
      ignore
      @@ Array.fold_left
           (fun first (fam, sp, select) ->
             if not first then (
               Output.print_sstring conf "<li>";
               print_selection_bullet conf select;
               print_elem p false true false);
             Output.print_sstring conf " &amp;";
             Output.print_string conf
               (DateDisplay.short_marriage_date_text conf base fam p sp);
             Output.print_sstring conf "\n";
             print_elem sp true false true;
             let children = Driver.get_children fam in
             (match select with
             | Some (_, true) ->
                 Output.print_sstring conf "<ul>";
                 Array.iter
                   (fun e ->
                     let cp = pget conf base e in
                     if child_keeps_name cp then loop cp)
                   children;
                 Output.print_sstring conf "</ul>"
             | Some (_, false) -> ()
             | None ->
                 if Array.length children <> 0 then
                   Output.print_sstring conf {|<ul><li>...</li></ul>|});
             Output.print_sstring conf "</li>";
             false)
           true family_list
    else Output.print_sstring conf "</li>"
  in
  loop

(* Internal helper: receives pre-computed name sets to avoid rebuilding
   them per branch traversal. *)
let print_one_branch conf base ~lives bh psn ~names_set ~primary_set names =
  Output.print_sstring conf "<ul>";
  let p = bh.bh_ancestor in
  if bh.bh_well_named_ancestors = [] then
    print_branch conf base ~lives psn ~names_set ~primary_set names p
  else (
    Output.print_sstring conf "<li>";
    if is_hidden p then Output.print_sstring conf "&lt;&lt;"
    else
      wprint_geneweb_link conf (Util.acces conf base p) (Adef.safe "&lt;&lt;");
    Output.print_sstring conf "<ul>";
    List.iter
      (fun p ->
        print_branch conf base ~lives psn ~names_set ~primary_set names p)
      bh.bh_well_named_ancestors;
    Output.print_sstring conf "</ul></li>");
  Output.print_sstring conf "</ul>"

let insert_at_position_in_family children ip ipl =
  let rec loop child_list ipl =
    match (child_list, ipl) with
    | ip1 :: ipl1, ip2 :: ipl2 ->
        if ip1 = ip2 then if ip = ip1 then ipl else ip2 :: loop ipl1 ipl2
        else if ip = ip1 then ip1 :: ipl
        else loop ipl1 ipl
    | _ :: _, [] -> [ ip ]
    | [], _ -> assert false
  in
  loop (Array.to_list children) ipl

(* In absolute mode (t=A), is_known compares stored surnames strictly,
   without Name.lower normalisation. Otherwise the search is case-
   insensitive and apostrophe-typography-insensitive via Name.lower. *)
let select_ancestors conf base names ipl =
  let absolute = p_getenv conf.env "t" = Some "A" in
  let is_known p =
    let stored = Driver.p_surname base p in
    if absolute then List.mem stored names
    else List.mem (Name.lower stored) names
  in
  List.fold_left
    (fun bhl ip ->
      let p = pget conf base ip in
      match Driver.get_parents p with
      | Some ifam ->
          let fam = Driver.foi base ifam in
          let ifath = Driver.get_father fam in
          let imoth = Driver.get_mother fam in
          let fath = pget conf base ifath in
          let moth = pget conf base imoth in
          if (not (is_known fath)) && not (is_known moth) then
            let rec loop = function
              | bh :: bhl ->
                  if bh.bh_ancestor = ifath || bh.bh_ancestor = imoth then
                    let bh =
                      {
                        bh with
                        bh_well_named_ancestors =
                          insert_at_position_in_family (Driver.get_children fam)
                            ip bh.bh_well_named_ancestors;
                      }
                    in
                    bh :: bhl
                  else bh :: loop bhl
              | [] ->
                  [ { bh_ancestor = ifath; bh_well_named_ancestors = [ ip ] } ]
            in
            loop bhl
          else bhl
      | _ ->
          let bh = { bh_ancestor = ip; bh_well_named_ancestors = [] } in
          bh :: bhl)
    [] ipl

(* ========================================================================= *)
(* Section 6: Top-level page renderers (specify pages)                       *)
(* ========================================================================= *)
let specify conf base alias_cache n pl1 pl2 pl3 pl4 mention =
  let title _ =
    Output.printf conf "%s%s %s"
      (Util.escape_html n :> string)
      (transl conf ":") (transl conf "specify")
  in
  let n = Name.lower n in
  (* Extract just the first-name part of the query for relevance scoring of
     pl3.  "annie vivier" -> "annie", so fn_score compares against "annie"
     not the full query string. *)
  let query_fn =
    (* search_fn is set by SearchName.handle_search_results from the parsed
       query; the pn re-parsing below is kept for a query without a parsed
       first name. *)
    match p_getenv conf.env "search_fn" with
    | Some fn when fn <> "" -> Name.lower fn
    | _ -> (
        match p_getenv conf.env "pn" with
        | Some pn -> (
            let pn = Name.lower (Mutil.strip_all_trailing_spaces pn) in
            match String.index pn ' ' with
            | i -> String.sub pn 0 i
            | exception Not_found -> pn)
        | None -> (
            match String.index n ' ' with
            | i -> String.sub n 0 i
            | exception Not_found -> n))
  in
  let split_pl n pl =
    List.fold_left
      (fun (acc1, acc2) p ->
        let aliases =
          Driver.get_aliases p
          |> List.map (Driver.sou base)
          |> List.map Name.lower
        in
        if List.mem n aliases then (p :: acc1, acc2) else (acc1, p :: acc2))
      ([], []) pl
  in
  Hutil.header conf title;
  Util.print_tips_relationship conf;
  let with_fn = p_getenv conf.env "sort_fn" = Some "on" in
  SosaCache.build_sosa_ht conf base;
  let sort = if with_fn then sort_by_first_name base else sort_by_birth_date in
  let process_list pl =
    pl |> List.map (fun p -> (p, process_titles conf base n p)) |> sort
  in
  (* identify alias matches in pl1 and pl2 *)
  let pl11, pl12 = split_pl n pl1 in
  let pl21, pl22 = split_pl n pl2 in
  let ptll3 =
    pl3
    |> List.map (fun p -> (p, process_titles conf base n p))
    |> sort_by_fn_relevance_then_date base query_fn
  in
  (* Sections in display order: exact results (split into aliases and
     surnames when some exact or partial result matches by alias), with
     the name of an estate, with spouse name, other possibilities.  Each
     one is (anchor, title, lists): the persons with the queried first name
     come first in the spouse section, set apart from the others. *)
  let capitalized key = Utf8.capitalize_fst (transl conf key) in
  let exact_sections =
    if pl11 @ pl21 <> [] then
      [
        ( "sn-alias",
          capitalized "alias",
          [ process_list pl11 @ process_list pl21 ] );
        ( "sn-surname",
          Utf8.capitalize_fst (transl_nth conf "surname/surnames" 0),
          [ process_list pl12 ] );
      ]
    else [ ("sn-exact", capitalized "exact results", [ process_list pl1 ]) ]
  in
  let titled_section =
    ( "sn-title",
      capitalized "with estate name",
      [ sort (List.map (fun p -> (p, [])) pl4) ] )
  in
  let spouse_section =
    let fn_ok = first_name_matches base query_fn in
    let same_fn, others = List.partition (fun (p, _) -> fn_ok p) ptll3 in
    ("sn-spouse", capitalized "with spouse name", [ same_fn; others ])
  in
  (* The other possibilities, closest surnames first ("flichy": Flichy,
     Fliche, Flèche... before Falk or Fiolka). *)
  let other_section =
    let ptll22 =
      match p_getenv conf.env "search_sn" with
      | Some sn when sn <> "" ->
          sort_by_surname_distance base sn (process_list pl22)
      | Some _ | None -> process_list pl22
    in
    ("sn-other", capitalized "other possibilities", [ ptll22 ])
  in
  let count (_, _, lists) =
    List.fold_left (fun n l -> n + List.length l) 0 lists
  in
  let sections =
    List.filter
      (fun sec -> count sec > 0)
      (exact_sections @ [ titled_section; spouse_section; other_section ])
  in
  let several = List.length sections > 1 in
  if several then (
    Output.print_sstring conf {|<div class="mb-3">|};
    List.iter
      (fun ((anchor, title, _) as sec) ->
        Output.printf conf
          {|<a href="#%s" class="btn btn-sm btn-outline-primary me-2 mb-1"><i class="fa fa-arrow-down me-1"></i>%s<span class="badge text-bg-light ms-2">%d</span></a>|}
          anchor title (count sec))
      sections;
    Output.print_sstring conf "</div>\n");
  let lives = DateDisplay.lives conf base in
  List.iter
    (fun ((anchor, title, lists) as sec) ->
      (* A single section of exact results keeps its former look: no title. *)
      if several || anchor <> "sn-exact" then
        Output.printf conf {|<h2 class="h4 mt-3 mb-2" id="%s">%s (%d)</h2>|}
          anchor title (count sec);
      let mention =
        if anchor = "sn-title" || anchor = "sn-other" then mention
        else fun _ -> None
      in
      List.iter
        (print_person_list ~mention conf base ~lives alias_cache n None)
        lists)
    sections;
  Hutil.trailer conf

let first_name_print_sections conf base alias_cache listes ~rev =
  let group_persons l =
    (* The folds below only merge a person into the group at the head of
       the accumulator, so the input must be sorted by the grouping key:
       otherwise two Duponts separated by a Martin give two "Dupont"
       groups.  Stable sort keeps the incoming order within a group. *)
    let key x =
      if rev then Driver.p_first_name base x else Driver.p_surname base x
    in
    let l =
      List.map (fun x -> (key x, x)) l
      |> List.stable_sort (fun (k1, _) (k2, _) -> Gutil.alphabetic k1 k2)
      |> List.map snd
    in
    if rev then
      (* Grouper par prénom *)
      List.fold_left
        (fun l x ->
          let px = Driver.p_first_name base x in
          match l with
          | (p, l1) :: l when Gutil.alphabetic px p = 0 -> (p, x :: l1) :: l
          | _ -> (px, [ x ]) :: l)
        [] l
    else
      (* Grouper par patronyme *)
      List.fold_left
        (fun l x ->
          let px = Driver.p_surname base x in
          match l with
          | (p, l1) :: l when Gutil.alphabetic px p = 0 -> (p, x :: l1) :: l
          | _ -> (px, [ x ]) :: l)
        [] l
  in
  Util.print_tips_relationship conf;
  let lives = DateDisplay.lives conf base in
  List.iter
    (fun (str, liste) ->
      if liste <> [] then (
        let list = group_persons liste in
        let list =
          List.rev_map
            (fun (sn, ipl) ->
              let txt =
                if rev then sn
                else
                  Util.surname_without_particle base sn
                  ^ Util.surname_particle base sn
              in
              let ord = name_unaccent txt in
              (ord, txt, ipl))
            list
        in
        let list = List.sort compare list in
        if str <> "" then (
          Output.print_sstring conf {|<h1 class="h3 mt-4">|};
          Output.print_sstring conf str;
          Output.print_sstring conf "</h1>\n");
        let prefix = if rev then "v-" else "" in
        print_alphab_list conf ~prefix
          (fun (ord, _, _) -> first_char ord)
          (fun (_, txt, ipl) ->
            print_elem conf base ~lives alias_cache true ~rev (txt, ipl))
          list))
    listes

let first_name_print_list_multi conf base alias_cache x1 sections_groups =
  let print_section_header id title count =
    Output.printf conf {|<h2 class="h3 mt-4 mb-2" id="%s">%s (%d)</h2>|} id
      title count
  in
  let get_section_count section_id =
    match
      List.find_opt (fun (id, _, _, _) -> id = section_id) sections_groups
    with
    | Some (_, sections, _, _) ->
        List.fold_left
          (fun acc (_, persons) -> acc + List.length persons)
          0 sections
    | None -> 0
  in
  let main_count = get_section_count 0 in
  let alias_count = get_section_count 1 in
  let included_count = get_section_count 2 in
  let phonetic_count = get_section_count 3 in
  let permuted_count = get_section_count 4 in
  let query_words = Util.cut_words (Name.lower x1) in
  let nb_words = List.length query_words in
  let can_permute = nb_words > 1 && nb_words < 5 in
  let include_aliases = p_getenv conf.env "fna" <> None in
  let p_exact_on = p_getenv conf.env "p_exact" <> Some "off" in
  let p_order_on = p_getenv conf.env "p_order" = Some "on" in
  let is_absolute = p_getenv conf.env "t" = Some "A" in
  let make_btn_grp anchor count url is_active label =
    let cnt =
      if not is_active then ""
      else
        Printf.sprintf {|<span class="badge text-bg-light ms-2">%d</span>|}
          count
    in
    let tt = if is_active then "delete" else "add" in
    let title = Utf8.capitalize_fst (transl conf tt) in
    let btn_cls = if is_active then "primary" else "outline-primary" in
    let anc =
      if (not is_active) || count = 0 then ""
      else
        (Printf.sprintf
           {|<a href="#%s" class="btn btn-outline-primary">
            <i class="fa fa-arrow-down"></i>
          </a>|})
          anchor
    in
    Printf.sprintf
      {|<div class="btn-group btn-group-sm me-2" role="group">
          %s
          <a href="%s" class="btn btn-%s" title="%s">%s%s</a>
        </div>|}
      anc url btn_cls title label cnt
  in
  let make_dual_btn_grp anc1 cnt1 anc2 cnt2 tt tt2 label1 label2 url is_active =
    let anchor1 =
      if is_active && cnt1 > 0 then
        Printf.sprintf
          {|<a href="#%s" class="btn btn-outline-primary">
            <i class="fa fa-arrow-down"></i></a>|}
          anc1
      else ""
    in
    let anchor2 =
      if is_active && cnt2 > 0 then
        Printf.sprintf
          {|<a href="#%s" class="btn btn-outline-primary">
            <i class="fa fa-arrow-down"></i></a>|}
          anc2
      else ""
    in
    let badge1 =
      if not is_active then " / "
      else
        Printf.sprintf {|<span class="badge text-bg-light mx-2">%d</span>|} cnt1
    in
    let badge2 =
      if not is_active then ""
      else
        Printf.sprintf {|<span class="badge text-bg-light ms-2">%d</span>|} cnt2
    in
    let btn_cls = if is_active then "primary" else "outline-primary" in
    Printf.sprintf
      {|<div class="btn-group btn-group-sm" role="group">
          %s
          <a href="%s" class="btn btn-%s" title="%s %s">%s%s%s%s</a>
          %s
        </div>|}
      anchor1 url btn_cls tt tt2 label1 badge1 label2 badge2 anchor2
  in
  let fna_url =
    Util.url_set_aux conf
      (Util.commd conf :> string)
      [ "fna" ]
      [ (if include_aliases then "" else "1") ]
  in
  let order_url =
    Util.url_set_aux conf
      (Util.commd conf :> string)
      [ "p_order" ]
      [ (if p_order_on then "" else "on") ]
  in
  let exact_url =
    Util.url_set_aux conf
      (Util.commd conf :> string)
      [ "p_exact" ]
      [ (if p_exact_on then "off" else "") ]
  in
  Hutil.header_without_title conf;
  let title_key =
    if is_absolute then "search by exact first names"
    else "search by first names"
  in
  Output.printf conf {|<h1>%s%s "|}
    (Utf8.capitalize_fst (transl conf title_key))
    (transl conf ":");
  let split_with_seps s =
    let rec loop acc current i =
      if i >= String.length s then
        if current = "" then List.rev acc else List.rev (current :: acc)
      else
        match s.[i] with
        | (' ' | '-') as sep ->
            let new_acc = if current = "" then acc else current :: acc in
            loop (String.make 1 sep :: new_acc) "" (i + 1)
        | c -> loop acc (current ^ String.make 1 c) (i + 1)
    in
    loop [] "" 0
  in
  let parts = split_with_seps x1 in
  if List.length parts > 1 then
    List.iter
      (fun part ->
        if part = " " || part = "-" then Output.print_sstring conf part
        else
          Output.printf conf {|<a href="%sm=S&p=%s">%s</a>|}
            (commd conf :> string)
            (Mutil.encode part :> string)
            (escape_html part :> string))
      parts
  else Output.print_string conf (escape_html x1);
  Output.print_sstring conf {|"</h1>|};
  Output.print_sstring conf {|<div class="d-flex flex-column">|};
  Output.print_sstring conf {|<div class="mb-2">|};
  if is_absolute then
    let url =
      Util.url_set_aux conf (Util.commd conf :> string) [ "t" ] [ "" ]
    in
    Output.printf conf
      {|<a href="%s" class="btn btn-primary btn-sm">
          <i class="fa fa-search-plus me-1"></i>%s
        </a>|}
      url
      (Utf8.capitalize_fst (transl conf "searching all"))
  else (
    Output.print_sstring conf
      (make_btn_grp "alias" alias_count fna_url include_aliases
         (transl_nth conf "first name alias" 1 |> Utf8.capitalize_fst));
    if can_permute then
      Output.print_sstring conf
        (make_btn_grp "permuted-variants" permuted_count order_url p_order_on
           (transl_nth conf "first names exact/included/permuted" 2
           |> Utf8.capitalize_fst));
    Log.debug (fun k ->
        k "first_name_print_list_multi: query crush = %s" (Name.crush_lower x1));
    Output.print_sstring conf
      (make_dual_btn_grp "included-variants" included_count "phonetic-variants"
         phonetic_count
         (transl conf "first names included" |> Utf8.capitalize_fst)
         (transl conf "not exact hlp")
         (transl_nth conf "first names exact/included/permuted" 1
         |> Utf8.capitalize_fst)
         (transl conf "phonetic variants" |> Utf8.capitalize_fst)
         exact_url (not p_exact_on)));
  Output.print_sstring conf "</div>";
  Output.printf conf {|<div><h2 class="h3 my-2">%s (%d)</h2>|}
    (transl_nth conf "first names exact/included/permuted" 0
    |> Utf8.capitalize_fst)
    main_count;
  List.iter
    (fun (section_id, sections, rev, variants_set) ->
      let section_count =
        List.fold_left
          (fun acc (_, persons) -> acc + List.length persons)
          0 sections
      in
      match section_id with
      | 0 ->
          if main_count > 1 && not (StrSet.is_empty variants_set) then
            print_firstname_variants conf variants_set;
          first_name_print_sections conf base alias_cache sections ~rev
      | 1 when include_aliases && section_count > 0 ->
          print_section_header "alias"
            (transl_nth conf "first name alias" 1 |> Utf8.capitalize_fst)
            section_count;
          if not (StrSet.is_empty variants_set) then
            print_firstname_variants conf ~filter:false variants_set;
          first_name_print_sections conf base alias_cache sections ~rev
      | 4 when p_order_on && section_count > 0 ->
          print_section_header "permuted-variants"
            (transl_nth conf "first names exact/included/permuted" 2
            |> Utf8.capitalize_fst)
            section_count;
          if not (StrSet.is_empty variants_set) then
            print_firstname_variants conf ~filter:false variants_set;
          first_name_print_sections conf base alias_cache sections ~rev
      | 2 when (not p_exact_on) && section_count > 0 ->
          print_section_header "included-variants"
            (transl_nth conf "first names exact/included/permuted" 1
            |> Utf8.capitalize_fst)
            section_count;
          if not (StrSet.is_empty variants_set) then
            print_firstname_variants conf variants_set;
          first_name_print_sections conf base alias_cache sections ~rev
      | 3 when (not p_exact_on) && section_count > 0 ->
          let title =
            if nb_words > 1 then
              Printf.sprintf "%s %s %s"
                (transl conf "disordered firstnames" |> Utf8.capitalize_fst)
                (transl conf "and")
                (transl conf "phonetic variants")
            else transl conf "phonetic variants" |> Utf8.capitalize_fst
          in
          Output.printf conf
            {|<h2 class="h3 mt-4 mb-2" id="phonetic-variants">%s (%d)</h2>|}
            title section_count;
          print_firstname_variants conf ~filter:false variants_set;
          first_name_print_sections conf base alias_cache sections ~rev
      | _ -> ())
    sections_groups;
  Output.print_sstring conf "</div></div>";
  Hutil.trailer conf

let print_several_possible_surnames x conf base _alias_cache (_, surname_groups)
    =
  let fx = x in
  let title = mk_specify_title conf (transl_nth conf "surname/surnames" 0) fx in
  let surname_count = List.length surname_groups in
  Hutil.header_with_title ~fluid:(surname_count > 160) conf title;
  (* TODO: implement Sosa for surnames | SosaCache.build_sosa_ht conf base; *)
  let search_surname_aliases query =
    let query_lower = Name.lower query in
    let all_misc = Gutil.person_not_a_key_find_all base query in
    List.fold_left
      (fun acc ip ->
        let p = Driver.poi base ip in
        if not (Util.visible_in_search conf base p) then acc
        else
          let aliases = Driver.get_surnames_aliases p in
          match
            List.find_opt
              (fun alias_istr ->
                let alias_str = Driver.sou base alias_istr in
                Name.lower alias_str = query_lower)
              aliases
          with
          | Some alias_istr ->
              let alias_str = Driver.sou base alias_istr in
              (ip, alias_str) :: acc
          | None -> acc)
      [] all_misc
  in
  let alias_matches = search_surname_aliases x in
  let alias_groups =
    List.fold_left
      (fun acc (ip, alias) ->
        let p = Driver.poi base ip in
        try
          let existing = List.assoc alias acc in
          (alias, p :: existing) :: List.remove_assoc alias acc
        with Not_found -> (alias, [ p ]) :: acc)
      [] alias_matches
  in
  let process_surname (sn, persons) =
    let txt =
      Util.surname_without_particle base sn ^ Util.surname_particle base sn
    in
    let ord = name_unaccent txt in
    let count = List.length persons in
    (ord, txt, sn, count, false)
    (* false = pas un alias *)
  in
  let process_alias (alias, persons) =
    let txt =
      Util.surname_without_particle base alias
      ^ Util.surname_particle base alias
    in
    let ord = name_unaccent txt in
    let count = List.length persons in
    (ord, txt ^ " [alias]", alias, count, true)
    (* true = alias *)
  in
  let surname_list =
    List.map process_surname surname_groups
    @ List.map process_alias alias_groups
    |> List.sort (fun (ord1, _, _, _, _) (ord2, _, _, _, _) ->
        String.compare ord1 ord2)
  in
  ignore
    (print_alphabetic_index conf surname_list
       (fun (ord, _, _, _, _) -> ord)
       (fun (_, _, _, count, _) -> count)
       2);
  let order (ord, _, _, _, _) = ord in
  let wprint_elem (_, txt, sn, count, is_alias) =
    if is_alias then
      Output.printf conf "<em class='text-body-secondary'>%s</em> [%d]"
        (escape_html txt :> string)
        count
    else
      Output.printf conf "<a href=\"%sm=N&v=%s&t=N\">%s</a> [%d]"
        (commd conf :> string)
        (Mutil.encode sn :> string)
        (escape_html txt :> string)
        count
  in
  wprint_in_columns conf order wprint_elem surname_list;
  Output.printf conf
    {|
  <div class="d-flex justify-content-center">
    <div class="d-flex justify-content-center align-items-center p-3 bg-info-subtle border-start border-4 border-info rounded-1">
      <div class="flex-grow-1">
        <strong>%s</strong><br>
        <small class="text-body-secondary">%s</small>
      </div>
      <a href="%sm=SN&n=%s" class="btn btn-info btn-sm ms-3">
        <i class="fa fa-list-ul me-1"></i>%s
      </a>
    </div>
  </div>|}
    (Utf8.capitalize_fst (transl_nth conf "surname details" 0) :> string)
    (Utf8.capitalize_fst (transl_nth conf "surname details" 2) :> string)
    (commd conf :> string)
    (Mutil.encode fx :> string)
    (Utf8.capitalize_fst (transl_nth conf "surname details" 1) :> string);
  Hutil.trailer conf

let print_family_alphabetic ?(extra_names = []) ~suggestions x conf base
    alias_cache liste =
  let homonymes =
    let list =
      List.fold_left
        (fun list p ->
          if List.exists (Driver.Istr.equal (Driver.get_surname p)) list then
            list
          else Driver.get_surname p :: list)
        [] liste
    in
    let set =
      List.fold_left
        (fun set istr -> StrSet.add (Driver.sou base istr) set)
        StrSet.empty list
    in
    List.sort compare (StrSet.elements set)
  in
  let extra = get_extra_surnames conf in
  let extra_lower = List.map Name.lower extra_names in
  (* FIX 7a: grouping key includes surname for extras *)
  let liste =
    let l =
      List.sort
        (fun x1 x2 ->
          match
            alphabetic1
              (Driver.p_first_name base x2)
              (Driver.p_first_name base x1)
          with
          | 0 -> compare (Driver.get_occ x1) (Driver.get_occ x2)
          | n -> n)
        liste
    in
    List.fold_left
      (fun l x ->
        let px = Driver.p_first_name base x in
        let sn = Driver.p_surname base x in
        let key =
          if extra_lower <> [] && List.mem (Name.lower sn) extra_lower then
            px ^ " " ^ sn
          else px
        in
        match l with
        | (p, l1) :: l when alphabetic1 key p = 0 -> (p, x :: l1) :: l
        | _ -> (key, [ x ]) :: l)
      [] l
  in
  match liste with
  | [] -> surname_not_found conf x
  | _ ->
      (* FIX 7b: title "primary | extra1, extra2" *)
      let title h =
        let access s =
          if h || List.length homonymes = 1 then
            (Util.escape_html s :> Adef.safe_string)
          else
            geneweb_link conf
              ("m=N&o=i&v=" ^<^ Mutil.encode s ^>^ "&t=A"
                :> Adef.escaped_string)
              (escape_html s :> Adef.safe_string)
        in
        Mutil.list_iter_first
          (fun first s ->
            if not first then Output.print_sstring conf ", ";
            Output.print_string conf (access s))
          homonymes;
        if extra <> [] then begin
          Output.print_sstring conf " | ";
          Mutil.list_iter_first
            (fun first sn ->
              if not first then Output.print_sstring conf ", ";
              Output.print_string conf (access sn))
            extra
        end
      in
      Hutil.header conf title;
      Util.print_tips_relationship conf;
      print_nav_variant_bar conf suggestions ~current_mode:`Alphabetic ~name:x
        ();
      print_alphab_list conf
        (fun (p, _) -> first_char p)
        (print_elem conf base
           ~lives:(DateDisplay.lives conf base)
           alias_cache false)
        liste;
      Hutil.trailer conf

let print_one_surname_by_branch conf base x xl ~extra_names ~suggestions
    (bhl, str) =
  let ancestors =
    match p_getenv conf.env "order" with
    | Some "d" ->
        let born_before p1 p2 =
          match
            ( Date.od_of_cdate (Driver.get_birth p1),
              Date.od_of_cdate (Driver.get_birth p2) )
          with
          | Some d1, Some d2 -> Date.compare_date d1 d2
          | _, None -> -1
          | None, _ -> 1
        in
        List.sort (fun a b -> born_before a.bh_ancestor b.bh_ancestor) bhl
    | _ ->
        List.sort
          (fun a b ->
            alphabetic1
              (Driver.p_first_name base a.bh_ancestor)
              (Driver.p_first_name base b.bh_ancestor))
          bhl
  in
  let len = List.length ancestors in
  let psn =
    match p_getenv conf.env "alwsurn" with
    | Some x -> x = "yes"
    | None -> (
        try List.assoc "always_surname" conf.base_env = "yes"
        with Not_found -> false)
  in
  let extra = get_extra_surnames conf in
  let primary = StrSet.elements xl in
  let names = List.sort_uniq String.compare (primary @ extra_names) in
  let extra_params = extra_surname_url_params conf in
  let br = p_getint conf.env "br" in
  let title h =
    let esc s = (escape_html s :> string) in
    let link s =
      Output.printf conf {|<a href="%sm=N&t=A&v=%s">%s</a>|}
        (commd conf :> string)
        (Mutil.encode s :> string)
        (esc s)
    in
    let primaries = if primary = [] then [ x ] else primary in
    let render =
      if h || p_getenv conf.env "t" = Some "A" then fun s ->
        Output.print_sstring conf (esc s)
      else fun s -> link s
    in
    let print_list l =
      Mutil.list_iter_first
        (fun first s ->
          if not first then Output.print_sstring conf ", ";
          render s)
        l
    in
    print_list primaries;
    if extra <> [] then begin
      Output.print_sstring conf " | ";
      print_list extra
    end
  in
  Hutil.header conf title;
  Util.print_tips_relationship conf;
  print_nav_variant_bar conf suggestions ~current_mode:`Branch ~name:x
    ~branch_count:len ();
  let names_set =
    List.fold_left
      (fun acc s -> StrSet.add (Name.lower s) acc)
      StrSet.empty names
  in
  let primary_set =
    List.fold_left
      (fun acc s -> StrSet.add (Name.lower s) acc)
      StrSet.empty primary
  in
  (* -- Branch listing -- *)
  let lives = DateDisplay.lives conf base in
  Output.print_sstring conf {|<div id="surname_by_branch">|};
  if len > 1 && br = None then begin
    Output.print_sstring conf "<dl>";
    ignore
    @@ List.fold_left
         (fun n bh ->
           Output.printf conf
             {|<dt><a href="%sm=N&v=%s%s&br=%d"
 rel="nofollow">%d.</a></dt><dd>|}
             (commd conf :> string)
             (Mutil.encode str :> string)
             extra_params n n;
           print_one_branch conf base ~lives bh psn ~names_set ~primary_set
             names;
           Output.print_sstring conf "</dd>";
           n + 1)
         1 ancestors;
    Output.print_sstring conf "</dl>"
  end
  else
    ignore
    @@ List.fold_left
         (fun n bh ->
           if br = None || br = Some n then
             print_one_branch conf base ~lives bh psn ~names_set ~primary_set
               names;
           n + 1)
         1 ancestors;
  Output.print_sstring conf "</div>";
  Hutil.trailer conf

let print_surname_details conf base _alias_cache query_string surnames_groups =
  let title_text =
    Printf.sprintf "%s \"%s\": %s"
      (Utf8.capitalize_fst (transl_nth conf "surname/surnames" 0))
      (query_string |> Util.escape_html :> string)
      (transl conf "specify")
  in
  let include_aliases = p_getenv conf.env "sna" <> None in
  let lives = DateDisplay.lives conf base in
  Hutil.header_without_title conf;
  evar_buttons conf query_string
    [ { evar = "sna"; text = "surname alias" } ]
    title_text;
  SosaCache.build_sosa_ht conf base;
  let find_surname_aliases =
    if not include_aliases then fun _ -> []
    else fun surname ->
      let all_misc = Gutil.person_not_a_key_find_all base surname in
      let is_person_visible p = GWPARAM.p_auth_sp conf base p in
      let rec build_alias_list acc = function
        | [] -> acc
        | ip :: rest ->
            let p = Driver.poi base ip in
            if is_person_visible p then
              let aliases = Driver.get_surnames_aliases p in
              let actual_surname = Driver.sou base (Driver.get_surname p) in
              if Name.lower actual_surname = Name.lower surname then
                build_alias_list acc rest
              else
                let rec check_aliases acc_inner = function
                  | [] -> acc_inner
                  | alias_istr :: alias_rest ->
                      let alias_str = Driver.sou base alias_istr in
                      if Name.lower alias_str = Name.lower surname then
                        (p, alias_str) :: acc_inner
                      else check_aliases acc_inner alias_rest
                in
                let new_acc = check_aliases acc aliases in
                build_alias_list new_acc rest
            else build_alias_list acc rest
      in
      build_alias_list [] all_misc
  in
  let query_in_surnames =
    List.exists
      (fun (sn, _) -> Name.lower sn = Name.lower query_string)
      surnames_groups
  in
  let query_only_aliases =
    if include_aliases && not query_in_surnames then
      find_surname_aliases query_string
    else []
  in
  let all_surnames_unsorted =
    if query_only_aliases <> [] then
      let query_as_persons = List.map fst query_only_aliases in
      (query_string, query_as_persons) :: surnames_groups
    else surnames_groups
  in
  let all_surnames =
    List.sort
      (fun (sn1, _) (sn2, _) ->
        match
          Gutil.alphabetic_order
            (Util.surname_without_particle base sn1)
            (Util.surname_without_particle base sn2)
        with
        | 0 ->
            Gutil.alphabetic_order
              (Util.surname_particle base sn1)
              (Util.surname_particle base sn2)
        | x -> x)
      all_surnames_unsorted
  in
  ignore
    (print_alphabetic_index conf all_surnames
       (fun (sn, _) -> Util.surname_without_particle base sn)
       (fun (_, persons) -> List.length persons)
       2);
  let _ =
    List.fold_left
      (fun prev_letter (sn, persons) ->
        let is_query_alias = sn = query_string && query_only_aliases <> [] in
        let alias_persons_for_sn =
          if is_query_alias then query_only_aliases else find_surname_aliases sn
        in
        let display_surname =
          if is_query_alias && query_only_aliases <> [] then
            let _, first_alias = List.hd query_only_aliases in
            first_alias
          else sn
        in
        let sort_key = Util.surname_without_particle base display_surname in
        let letter =
          if String.length sort_key > 0 then
            String.uppercase_ascii (String.sub sort_key 0 1)
          else "?"
        in
        let id_attr =
          if letter <> prev_letter then Printf.sprintf " id=\"%s\"" letter
          else ""
        in
        let particle = Util.surname_particle base display_surname in
        let without = Util.surname_without_particle base display_surname in
        let display_name =
          if particle = "" then without
          else Printf.sprintf "%s%s" without particle
        in
        let person_count = List.length persons in
        let alias_count = List.length alias_persons_for_sn in
        let person_text =
          transl_nth conf "person/persons" (if person_count = 1 then 0 else 1)
        in
        let alias_text =
          transl_nth conf "alias/aliases" (if alias_count = 1 then 0 else 1)
        in
        let tooltip_text =
          if is_query_alias then Printf.sprintf "%d %s" alias_count alias_text
          else
            let alias_txt =
              if include_aliases && alias_count > 0 then
                Printf.sprintf " (%d %s)" alias_count alias_text
              else ""
            in
            Printf.sprintf "%d %s%s" person_count person_text alias_txt
        in
        if is_query_alias then
          Output.printf conf
            {|<h2%s class="h4 mt-3" title="%s"><strong>%s</strong></h2>|}
            id_attr tooltip_text
            (Util.escape_html display_name :> string)
        else
          Output.printf conf
            {|<h2%s class="h4 mt-3"><a href="%sm=N&v=%s" title="%s"><strong>%s</strong></a></h2>|}
            id_attr
            (commd conf :> string)
            (Mutil.encode sn :> string)
            tooltip_text
            (Util.escape_html display_name :> string);
        Output.print_sstring conf "<ul class=\"fa-ul\">\n";
        let all_persons =
          if is_query_alias then
            List.map (fun (p, alias) -> (p, Some alias)) alias_persons_for_sn
          else if include_aliases && alias_persons_for_sn <> [] then
            List.map (fun p -> (p, None)) persons
            @ List.map (fun (p, alias) -> (p, Some alias)) alias_persons_for_sn
          else List.map (fun p -> (p, None)) persons
        in
        let sorted_all_persons =
          List.sort
            (fun (p1, _) (p2, _) ->
              match
                ( Date.od_of_cdate (Driver.get_birth p1),
                  Date.od_of_cdate (Driver.get_birth p2) )
              with
              | Some d1, Some d2 -> Date.compare_date d1 d2
              | None, Some _ -> 1
              | Some _, None -> -1
              | None, None ->
                  Gutil.alphabetic_order
                    (Driver.p_first_name base p1)
                    (Driver.p_first_name base p2))
            all_persons
        in
        List.iter
          (fun (p, snalias_opt) ->
            Output.print_sstring conf {|<li><span class="fa-li">|};
            Output.print_sstring conf "\n";
            let sosa_num = SosaCache.get_sosa_person p in
            if Geneweb_sosa.gt sosa_num Geneweb_sosa.zero then
              SosaCache.print_sosa conf base p true
            else Output.print_sstring conf {|<span class="bullet">•</span>|};
            Output.print_sstring conf "</span>";
            Update.print_person_parents_and_spouses ~lives conf base
              ~snalias:snalias_opt p;
            Output.print_sstring conf "</li>\n")
          sorted_all_persons;
        Output.print_sstring conf "</ul>\n";
        letter)
      "" all_surnames
  in
  Hutil.trailer conf

let search_surname_print conf base alias_cache not_found_fun x =
  let extra = get_extra_surnames conf in
  let list0, iperl0, _name_inj = search_surname_list conf base x in
  (* For alternates given via v1, v2, ..., match strictly: accept only
     strip_lower equality with the query, suppressing the crush_lower
     phonetic fallback of [persons_of_fsname]. Unlike the primary query
     [x], these variants are explicit user selections (typically picked
     from suggestions) and must not bring in unrelated surnames that
     merely share a phonetic key. *)
  let extra_results =
    List.map
      (fun q ->
        let l, _, _ = search_surname_list conf base q in
        let qs = Name.strip_lower q in
        List.filter
          (fun (_, (strl, _)) ->
            StrSet.exists (fun s -> Name.strip_lower s = qs) strl)
          l)
      extra
  in
  let extra_names =
    List.concat_map
      (fun l -> List.concat_map (fun (_, (strl, _)) -> StrSet.elements strl) l)
      extra_results
  in
  let extra_iperl =
    List.fold_left
      (fun acc l ->
        List.fold_left
          (fun acc (_, (_, il)) ->
            List.fold_left (fun s i -> Iper.Set.add i s) acc il)
          acc l)
      Iper.Set.empty extra_results
  in
  let primary_strl =
    List.fold_left
      (fun acc (_, (strl, _)) -> StrSet.union acc strl)
      StrSet.empty list0
  in
  let all_names =
    List.sort_uniq String.compare
      ((x :: extra) @ StrSet.elements primary_strl @ extra_names)
  in
  let suggestions = collect_surname_suggestions conf base iperl0 all_names in
  let names =
    let raw = StrSet.elements primary_strl @ extra_names in
    if p_getenv conf.env "t" = Some "A" then List.sort_uniq String.compare raw
    else List.map Name.lower raw |> List.sort_uniq String.compare
  in
  let queries_lower =
    List.map Name.lower (x :: extra) |> List.sort_uniq String.compare
  in
  let () = SosaCache.build_sosa_ht conf base in
  match p_getenv conf.env "o" with
  | Some "i" ->
      let iperl_set =
        List.fold_left (fun s i -> Iper.Set.add i s) extra_iperl iperl0
      in
      let iperl = Iper.Set.elements iperl_set in
      let pl =
        List.fold_right
          (fun ip acc ->
            let p = pget conf base ip in
            if
              GWPARAM.p_auth_sp conf base p
              && List.mem (Name.lower (Driver.p_surname base p)) queries_lower
            then p :: acc
            else acc)
          iperl []
      in
      print_family_alphabetic ~extra_names ~suggestions x conf base alias_cache
        pl
  | _ -> (
      let all_iperl =
        List.fold_left (fun s i -> Iper.Set.add i s) extra_iperl iperl0
        |> Iper.Set.elements
      in
      let bhl = select_ancestors conf base names all_iperl in
      let bhl =
        List.map
          (fun bh ->
            {
              bh_ancestor = pget conf base bh.bh_ancestor;
              bh_well_named_ancestors =
                List.map (pget conf base) bh.bh_well_named_ancestors;
            })
          bhl
      in
      match bhl with
      | [] ->
          if extra = [] then not_found_fun conf x
          else SrcfileDisplay.print_welcome conf base
      | _ ->
          let canonical_str =
            match StrSet.choose_opt primary_strl with Some s -> s | None -> x
          in
          print_one_surname_by_branch conf base x primary_strl ~extra_names
            ~suggestions (bhl, canonical_str))
