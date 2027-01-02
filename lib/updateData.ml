open Config
open Def
open Util
module Driver = Geneweb_db.Driver
module Gutil = Geneweb_db.Gutil
module Dict = Geneweb_db.Dict

module PersSet = Set.Make (struct
  type t = Driver.person

  let compare p1 p2 = compare (Driver.get_iper p1) (Driver.get_iper p2)
end)

(* if env parameter "all" is "on", then we should search for places
   without suburb.
   Later, we should update places values while keeping the suburb value.
*)

let dict conf = Option.bind (p_getenv conf.env "data") Dict.of_string

let is_half_unknown d istr =
  Driver.Istr.is_quest istr && (d = Dict.First_name || d = Dict.Surname)

let entry_count base d istr =
  if is_half_unknown d istr then List.length (Driver.half_unknown base d)
  else Driver.dict_count base d istr

let get_person_from_data conf base =
  let istr = Driver.Istr.of_string @@ (List.assoc "key" conf.env :> string) in
  match dict conf with
  | None -> []
  | Some d ->
      let ipers, ifams =
        if is_half_unknown d istr then (Driver.half_unknown base d, [])
        else Driver.dict_records base d istr
      in
      let add acc ip = PersSet.add (pget conf base ip) acc in
      let acc =
        List.fold_left
          (fun acc ifam ->
            let f = Driver.foi base ifam in
            add (add acc (Driver.get_father f)) (Driver.get_mother f))
          (List.fold_left add PersSet.empty ipers)
          ifams
      in
      if PersSet.is_empty acc then [] else [ (istr, PersSet.elements acc) ]

(* The book of places ordered from the last term ("France, Manche,
   Granville"), asked by [o=r]. It reads the section
   [Dict.Place_last] of the index; an index written before it has none, and
   the book stays in the alphabetic order until "gwc -reindex" writes it. *)
let rev_param conf = p_getenv conf.env "o" = Some "r"

(* The entries grouped by character, É, E, é and e apart, no longer by letter,
   asked by [split=on] *)
let split_param conf = p_getenv conf.env "split" <> None

let rev_order conf base =
  p_getenv conf.env "data" = Some "place"
  && rev_param conf
  && Driver.dict_has base Dict.Place_last

(* The text of an entry the navigation by 1, 2... letters runs on: a surname or
   an estate without its particle, a place without its suburb or read from its
   last term *)
let nav_text conf base s =
  match p_getenv conf.env "data" with
  | Some ("sn" | "domain") -> Util.surname_without_particle base s
  | Some "place" ->
      if rev_order conf base then Dict.last_key s else Place.without_suburb s
  | Some _ | None -> s

(* The characters of [s] from the byte [i], cut as the index cuts them *)
let rec chars s i =
  if i >= String.length s then []
  else
    let n = Uchar.utf_decode_length (String.get_utf_8_uchar s i) in
    String.sub s i n :: chars s (i + n)

(* The letters of [s], those of the alphabet of the language: É is E. With
   [split], its characters. *)
let letters conf s = if split_param conf then chars s 0 else Collation.letters s

(* The same, a text of invisible characters, which has no letter, being one of
   its own *)
let nav_letters conf s =
  match letters conf s with [] when s <> "" -> [ s ] | l -> l

let of_letters conf l =
  if split_param conf then String.concat "" l else Collation.of_letters l

(* The beginning [x] of the entries given in the URL (s, from, to), written as
   in the groups: "Et" for "ét" *)
let book_param conf x =
  p_getenv_notrim conf.env x
  |> Option.map (fun s -> of_letters conf (nav_letters conf s))

let book_prefix conf = Option.value ~default:"" (book_param conf "s")

let asked_letters conf =
  nav_letters conf (Option.value ~default:"" (p_getenv_notrim conf.env "s"))

(* The dictionary of the index a book is read from *)
let book_dict conf base =
  match dict conf with
  | Some Dict.Place when rev_order conf base -> Some Dict.Place_last
  | (Some _ | None) as d -> d

let rec compare_terms l1 l2 =
  match (l1, l2) with
  | [], [] -> 0
  | [], _ :: _ -> -1
  | _ :: _, [] -> 1
  | t1 :: l1, t2 :: l2 ->
      let c = Gutil.alphabetic_order t1 t2 in
      if c <> 0 then c else compare_terms l1 l2

type next = Letter of string | Shorter | Other

(* What comes in [l] after the letters [prefix]: [Shorter] when [l] ends before
   or with them, [Other] when it does not begin with them *)
let rec next_letter prefix l =
  match (prefix, l) with
  | _, [] -> Shorter
  | [], c :: _ -> Letter c
  | c1 :: prefix, c2 :: l ->
      if String.equal c1 c2 then next_letter prefix l else Other

let append prefix c = List.rev (c :: List.rev prefix)

(* The group of an entry of letters [l] in the book of the prefix [prefix]: its
   next letter, "" for an entry without any other letter, [None] when it is not
   in this book *)
let group_of prefix l =
  if l = prefix then Some ""
  else
    match next_letter prefix l with
    | Letter c -> Some c
    | Shorter | Other -> None

(* The entries of the dictionary [d] beginning with the letters [prefix], by
   group ([group_of]): their number and the prefixes of the index they are read
   from, each with whether it is the entry displayed as this prefix only and its
   number of entries. The index tells É, é, e from E: each of them is followed,
   from the prefixes [from], those of a group of a shorter prefix or [root], as
   far as the next letter is not known. With [split], the groups are those of
   the index. *)
let letter_groups conf base d prefix from =
  let groups = Hashtbl.create 64 in
  let add ((_, _, n) as p) c =
    let n', l = Option.value ~default:(0, []) (Hashtbl.find_opt groups c) in
    Hashtbl.replace groups c (n + n', p :: l)
  in
  let next s = next_letter prefix (letters conf s) in
  let rec walk ((p, exact, _) as x) =
    if exact then Option.iter (add x) (group_of prefix (nav_letters conf p))
    else
      let l = List.map next (p :: Collation.completions p) in
      match List.sort_uniq Stdlib.compare l with
      | [ Letter c ] -> add x c
      | [ Other ] -> ()
      | [ Shorter ] | _ :: _ :: _ | [] ->
          List.iter
            (fun (g, n) -> walk (g, g = p, n))
            (Driver.dict_groups base d p)
  in
  List.iter walk from;
  groups

let root = ("", false, 0)

(* ************************************************************************** *)
(* [Fonc] update_person : conf -> base -> string -> string -> person ->
                            gen_person iper istr *)

(* ************************************************************************** *)

(** [Description] : Met à jour le/les champ(s) de la personne. [Args] :
    - conf : configuration de la base
    - base : base de donnée
    - old : l'ancien contenu
    - new_input : le nouveau contenu
    - p : person [Retour] :
    - gen_person iper istr : gen_person avec les champs modifiés [Rem] : Non
      exporté en clair hors de ce module. *)
let update_person conf base old new_input p =
  match p_getenv conf.env "data" with
  | Some "occu" ->
      let new_istr = Driver.insert_string base (only_printable new_input) in
      let occupation = Driver.get_occupation p in
      let s_occupation = Driver.sou base occupation in
      let occupation = if old = s_occupation then new_istr else occupation in
      { (Driver.gen_person_of_person p) with occupation }
  | Some "place" ->
      let new_istr = Driver.insert_string base (only_printable new_input) in
      let pl_bi = Driver.get_birth_place p in
      let s_bi = Driver.sou base pl_bi in
      let pl_bp = Driver.get_baptism_place p in
      let s_bp = Driver.sou base pl_bp in
      let pl_de = Driver.get_death_place p in
      let s_de = Driver.sou base pl_de in
      let pl_bu = Driver.get_burial_place p in
      let s_bu = Driver.sou base pl_bu in
      let birth_place = if old = s_bi then new_istr else pl_bi in
      let baptism_place = if old = s_bp then new_istr else pl_bp in
      let death_place = if old = s_de then new_istr else pl_de in
      let burial_place = if old = s_bu then new_istr else pl_bu in
      let pevents =
        List.map
          (fun evt ->
            let pl_evt = evt.epers_place in
            let s_evt = Driver.sou base pl_evt in
            let place = if old = s_evt then new_istr else pl_evt in
            { evt with epers_place = place })
          (Driver.get_pevents p)
      in
      {
        (Driver.gen_person_of_person p) with
        birth_place;
        baptism_place;
        death_place;
        burial_place;
        pevents;
      }
  | Some "src" ->
      let new_istr = Driver.insert_string base (only_printable new_input) in
      let src_bi = Driver.get_birth_src p in
      let s_bi = Driver.sou base src_bi in
      let src_bp = Driver.get_baptism_src p in
      let s_bp = Driver.sou base src_bp in
      let src_de = Driver.get_death_src p in
      let s_de = Driver.sou base src_de in
      let src_bu = Driver.get_burial_src p in
      let s_bu = Driver.sou base src_bu in
      let src_p = Driver.get_psources p in
      let s_p = Driver.sou base src_p in
      let birth_src = if old = s_bi then new_istr else src_bi in
      let baptism_src = if old = s_bp then new_istr else src_bp in
      let death_src = if old = s_de then new_istr else src_de in
      let burial_src = if old = s_bu then new_istr else src_bu in
      let psources_src = if old = s_p then new_istr else src_p in
      let pevents =
        List.map
          (fun evt ->
            let src_evt = evt.epers_src in
            let s_evt = Driver.sou base src_evt in
            let src = if old = s_evt then new_istr else src_evt in
            { evt with epers_src = src })
          (Driver.get_pevents p)
      in
      {
        (Driver.gen_person_of_person p) with
        birth_src;
        baptism_src;
        death_src;
        burial_src;
        psources = psources_src;
        pevents;
      }
  | Some "fn" ->
      let new_istr = Driver.insert_string base (only_printable new_input) in
      let first_name = Driver.get_first_name p in
      let s_first_name = Driver.sou base first_name in
      let s_first_name_lower = Name.lower s_first_name in
      let new_input_lower = Name.lower new_input in
      let first_name, occ =
        if new_input_lower = s_first_name_lower then (new_istr, Driver.get_occ p)
        else if old = s_first_name then
          ( new_istr,
            Gutil.find_free_occ base (Driver.sou base new_istr)
              (Driver.sou base (Driver.get_surname p)) )
        else (first_name, Driver.get_occ p)
      in
      let first_names_aliases = Driver.get_first_names_aliases p in
      let first_names_aliases =
        if
          p_getenv conf.env "first_name_aliases" = Some "yes"
          && not (Driver.Istr.is_quest (Driver.get_first_name p))
        then
          let has_first_name_alias =
            List.fold_left
              (fun has_first_name alias ->
                has_first_name
                || s_first_name_lower = Name.lower (Driver.sou base alias))
              false first_names_aliases
          in
          if has_first_name_alias then first_names_aliases
          else Driver.get_first_name p :: first_names_aliases
        else first_names_aliases
      in
      {
        (Driver.gen_person_of_person p) with
        first_name;
        occ;
        first_names_aliases;
      }
  | Some "sn" ->
      let new_istr = Driver.insert_string base (only_printable new_input) in
      let surname = Driver.get_surname p in
      let s_surname = Driver.sou base surname in
      let s_surname_lower = Name.lower s_surname in
      let new_input_lower = Name.lower new_input in
      let surname, occ =
        if new_input_lower = s_surname_lower then (new_istr, Driver.get_occ p)
        else if old = s_surname then
          ( new_istr,
            Gutil.find_free_occ base
              (Driver.sou base (Driver.get_first_name p))
              (Driver.sou base new_istr) )
        else (surname, Driver.get_occ p)
      in
      let surnames_aliases = Driver.get_surnames_aliases p in
      let surnames_aliases =
        if
          p_getenv conf.env "surname_aliases" = Some "yes"
          && not (Driver.Istr.is_quest (Driver.get_surname p))
        then
          let has_surname_alias =
            List.fold_left
              (fun has_surname alias ->
                has_surname
                || s_surname_lower = Name.lower (Driver.sou base alias))
              false surnames_aliases
          in
          if has_surname_alias then surnames_aliases
          else Driver.get_surname p :: surnames_aliases
        else surnames_aliases
      in
      { (Driver.gen_person_of_person p) with surname; occ; surnames_aliases }
  | Some "fna" ->
      let new_istr = Driver.insert_string base (only_printable new_input) in
      let old_fna = Driver.get_first_names_aliases p in
      let first_names_aliases =
        List.fold_left
          (fun acc a ->
            if old = Driver.sou base a then new_istr :: acc else a :: acc)
          [] old_fna
      in
      { (Driver.gen_person_of_person p) with first_names_aliases }
  | Some "sna" ->
      let new_istr = Driver.insert_string base (only_printable new_input) in
      let old_sna = Driver.get_surnames_aliases p in
      let surnames_aliases =
        List.fold_left
          (fun acc a ->
            if old = Driver.sou base a then new_istr :: acc else a :: acc)
          [] old_sna
      in
      { (Driver.gen_person_of_person p) with surnames_aliases }
  | Some "alias" ->
      let new_istr = Driver.insert_string base (only_printable new_input) in
      let old_aliases = Driver.get_aliases p in
      let aliases =
        List.fold_left
          (fun acc a ->
            if old = Driver.sou base a then new_istr :: acc else a :: acc)
          [] old_aliases
      in
      { (Driver.gen_person_of_person p) with aliases }
  | Some "pubn" ->
      let new_istr = Driver.insert_string base (only_printable new_input) in
      let public_name = new_istr in
      { (Driver.gen_person_of_person p) with public_name }
  | Some "qual" ->
      let new_istr = Driver.insert_string base (only_printable new_input) in
      let old_qualifiers = Driver.get_qualifiers p in
      let qualifiers =
        List.map
          (fun q -> if old = Driver.sou base q then new_istr else q)
          old_qualifiers
      in
      { (Driver.gen_person_of_person p) with qualifiers }
  | Some "title" ->
      let new_istr = Driver.insert_string base (only_printable new_input) in
      let old_titles = Driver.get_titles p in
      let titles =
        List.map
          (fun t ->
            if old = Driver.sou base t.t_ident then
              { t with t_ident = new_istr }
            else t)
          old_titles
      in
      { (Driver.gen_person_of_person p) with titles }
  | Some "domain" ->
      let new_istr = Driver.insert_string base (only_printable new_input) in
      let old_titles = Driver.get_titles p in
      let titles =
        List.map
          (fun t ->
            if old = Driver.sou base t.t_place then
              { t with t_place = new_istr }
            else t)
          old_titles
      in
      { (Driver.gen_person_of_person p) with titles }
  | _ -> Driver.gen_person_of_person p

(* ************************************************************************** *)
(* [Fonc] update_family : conf -> base -> string -> string -> person ->
                            gen_family ifam istr *)

(* ************************************************************************** *)

(** [Description] : Met à jour le/les champ(s) de la famille. [Args] :
    - conf : configuration de la base
    - base : base de donnée
    - old : l'ancien contenu
    - new_input : le nouveau contenu
    - fam : family [Retour] :
    - gen_family ifam istr : gen_family avec les champs modifiés [Rem] : Non
      exporté en clair hors de ce module. *)
let update_family conf base old new_istr fam =
  match p_getenv conf.env "data" with
  | Some "place" ->
      let new_istr = Driver.insert_string base (only_printable new_istr) in
      let p_ma = Driver.get_marriage_place fam in
      let s_ma = Driver.sou base p_ma in
      let marriage_place = if old = s_ma then new_istr else p_ma in
      let fevents =
        List.map
          (fun evt ->
            let pl_evt = evt.efam_place in
            let s_evt = Driver.sou base pl_evt in
            let place = if old = s_evt then new_istr else pl_evt in
            { evt with efam_place = place })
          (Driver.get_fevents fam)
      in
      { (Driver.gen_family_of_family fam) with marriage_place; fevents }
  | Some "src" ->
      let new_istr = Driver.insert_string base (only_printable new_istr) in
      let src_ma = Driver.get_marriage_src fam in
      let s_ma = Driver.sou base src_ma in
      let src_f = Driver.get_fsources fam in
      let s_f = Driver.sou base src_f in
      let marriage_src = if old = s_ma then new_istr else src_ma in
      let fsources = if old = s_f then new_istr else src_f in
      let fevents =
        List.map
          (fun evt ->
            let src_evt = evt.efam_src in
            let s_evt = Driver.sou base src_evt in
            let src = if old = s_evt then new_istr else src_evt in
            { evt with efam_src = src })
          (Driver.get_fevents fam)
      in
      { (Driver.gen_family_of_family fam) with marriage_src; fsources; fevents }
  | _ -> Driver.gen_family_of_family fam

(** [lost_consents conf base new_input] lists the semi-public persons whose
    consent is no longer recognized ({!Update.loses_consent}) once the first
    name or the surname [key] of the book [data] is changed to [new_input]. The
    persons are only read on a base with a semi-public access. *)
let lost_consents conf base new_input =
  let lost key =
    get_person_from_data conf base
    |> List.concat_map snd
    |> List.filter (fun p -> Update.loses_consent conf base p (key p))
  in
  match p_getenv conf.env "data" with
  | Some "fn" when conf.semi_public ->
      lost (fun p -> (new_input, Driver.p_surname base p, Driver.get_occ p))
  | Some "sn" when conf.semi_public ->
      lost (fun p -> (Driver.p_first_name base p, new_input, Driver.get_occ p))
  | _ -> []

let lost_consents_text conf persons =
  Printf.sprintf
    (ftransl conf "semi-public keys changed %d")
    (List.length persons)
  |> Utf8.capitalize_fst

(* ********************************************************************** *)
(* [Fonc] update_person_list :
            config -> base -> string -> (string * person list) list -> int *)

(* ********************************************************************** *)

(** [Description] : [Args] :
    - conf : configuration
    - base : base
    - new_input : le nouveau contenu
    - list : la liste des (clé, person list) [Retour] :
    - le nombre de personnes mises à jour *)
let update_person_list conf base new_input list =
  let test_family =
    Option.fold ~none:false ~some:Dict.has_family_fields (dict conf)
  in
  let action =
    match p_getenv conf.env "data" with
    | Some "occu" -> "mo"
    | Some "place" -> "mq"
    | Some "src" -> "ms"
    | Some "fn" -> "fn"
    | Some "sn" -> "sn"
    | Some "alias" -> "ma"
    | Some "pubn" -> "mu"
    | Some "qual" -> "mx"
    | Some "title" -> "mt"
    | Some "domain" -> "md"
    | Some "fna" -> "fa"
    | Some "sna" -> "sa"
    | _ -> ""
  in
  let cnt = ref 0 in
  let changes = ref [] in
  List.iter
    (fun (old, perl) ->
      (* Mise à jour de toutes les personnes concernées. *)
      List.iter
        (fun p ->
          incr cnt;
          let gp = Driver.gen_person_of_person p in
          let o_p = Util.string_gen_person base gp in
          let np = update_person conf base old new_input p in
          if action = "fn" || action = "sn" then
            Image.rename_portrait_and_blason conf base p
              (Driver.sou base np.first_name, Driver.sou base np.surname, np.occ);
          if np <> gp then Driver.patch_person base np.key_index np;
          if test_family then
            Array.iter
              (fun ifam ->
                let fam = Driver.foi base ifam in
                let nfam = update_family conf base old new_input fam in
                if nfam <> Driver.gen_family_of_family fam then
                  Driver.patch_family base nfam.fam_index nfam)
              (Driver.get_family p);
          if not (Util.is_empty_name p) then
            changes := U_Multi (o_p, Util.string_gen_person base np) :: !changes)
        perl)
    list;
  History.record_multi conf base (List.rev !changes) action;
  Util.commit_patches conf base;
  (* On appelle explicitement notify_change car la base est modifiée.  *)
  (* On fait cet appel à la fin de chaque mise à jour de la liste des  *)
  (* personnes, car si l'administrateur de la base ne modifie pas tous *)
  (* les évènements liés à cette donnée, on ne sera pas mis au courant *)
  (* que la base à été mise à jour.                                    *)
  History.notify conf base action;
  !cnt

let move_particle base s =
  Util.surname_without_particle base s ^ Util.surname_particle base s

(* An entry as its book shows it: the particle after the name *)
let book_entry conf base istr =
  let s = Driver.sou base istr in
  match p_getenv conf.env "data" with
  | Some ("sn" | "domain") -> move_particle base s
  | Some _ | None -> s

type book = {
  count : int;
  groups : (string * int * (Driver.istr * string) list) list;
  records : (Driver.istr, int) Hashtbl.t;
}

let book_max_results conf =
  match
    Option.bind
      (List.assoc_opt "book_max_results" conf.base_env)
      int_of_string_opt
  with
  | Some n when n > 0 -> n
  | Some _ | None -> 500

let book_bulk_confirm conf =
  match
    Option.bind
      (List.assoc_opt "book_bulk_confirm" conf.base_env)
      int_of_string_opt
  with
  | Some n when n > 0 -> n
  | Some _ | None -> 150

(* [from] and [to]: a page of the index of the prefix [s], the groups from
   [from] to [to] listed together *)
let book_range conf =
  match (book_param conf "from", book_param conf "to") with
  | Some a, Some b -> Some (a, b)
  | _ -> None

(* The groups of an index cut into the pages listed by one click: groups of
   less than [book_max_results] entries in all, in order. A group of more
   entries is a page of its own, which opens its own index, left out of the
   page around it. *)
let book_pages conf groups =
  let max = book_max_results conf in
  let close cur acc = if cur = [] then acc else List.rev cur :: acc in
  let rec loop acc cur sum = function
    | [] -> List.rev (close cur acc)
    | ((_, n, _) as g) :: l ->
        if n >= max then loop ([ g ] :: acc) cur sum l
        else if sum + n >= max then loop (close cur acc) [ g ] n l
        else loop acc (g :: cur) (sum + n) l
  in
  loop [] [] 0 groups

(* The way to the page asked, from its first letter: the beginnings which leave
   a choice of the next letter, then the one of the page. The entries of an
   index may all go on with the same letter: with nothing to choose from, its
   page is the one of the longer beginning, as far as there is a choice. A page
   which lists its entries, or a part of an index ([book_range]), stays the one
   asked. *)
let book_path conf base =
  let asked = asked_letters conf in
  match book_dict conf base with
  | Some d when asked <> [] ->
      let max = book_max_results conf in
      let whole = Option.is_none (book_range conf) in
      let rec follow steps prefix from asked =
        let groups = letter_groups conf base d prefix from in
        match asked with
        | c :: asked ->
            let steps =
              if prefix <> [] && Hashtbl.length groups > 1 then prefix :: steps
              else steps
            in
            let from =
              Option.fold ~none:[] ~some:snd (Hashtbl.find_opt groups c)
            in
            follow steps (append prefix c) from asked
        | [] -> (
            match List.of_seq (Hashtbl.to_seq groups) with
            | [ (c, (n, from)) ] when c <> "" && n >= max && whole ->
                follow steps (append prefix c) from []
            | _ :: _ | [] -> (steps, prefix))
      in
      let steps, prefix = follow [] [] [ root ] asked in
      (List.rev_map (of_letters conf) steps, of_letters conf prefix)
  | Some _ | None -> ([], book_prefix conf)

let book conf base =
  match book_dict conf base with
  | None -> { count = 0; groups = []; records = Hashtbl.create 1 }
  | Some d -> (
      let prefix = asked_letters conf in
      let quest = lazy (entry_count base d Driver.Istr.quest) in
      let hidden =
        match d with
        | Dict.First_name | Dict.Surname ->
            List.filter_map
              (fun istr ->
                match
                  group_of prefix (nav_letters conf (Driver.sou base istr))
                with
                | Some c
                  when fst (Driver.dict_records base d istr) <> []
                       && (Driver.Istr.is_empty istr || Lazy.force quest = 0) ->
                    Some c
                | Some _ | None -> None)
              [ Driver.Istr.empty; Driver.Istr.quest ]
        | Dict.(
            ( First_name_alias | Surname_alias | Public_name | Qualifier | Alias
            | Occupation | Place | Source | Title | Domain | Place_last
            | Surname_search )) ->
            []
      in
      let label c =
        of_letters conf (if c = "" then prefix else append prefix c)
      in
      let groups =
        Hashtbl.fold
          (fun c (n, l) acc ->
            let n = if List.mem c hidden then n - 1 else n in
            if n > 0 then (label c, n, l) :: acc else acc)
          (letter_groups conf base d prefix [ root ])
          []
        |> List.sort (fun (g1, _, _) (g2, _, _) -> Gutil.alphabetic_order g1 g2)
      in
      let size groups =
        List.fold_left (fun acc (_, n, _) -> acc + n) 0 groups
      in
      let listed groups =
        let records = Hashtbl.create 256 in
        let entry (istr, n) =
          let n = if Driver.Istr.is_quest istr then Lazy.force quest else n in
          if Driver.Istr.is_empty istr || n = 0 then None
          else (
            Hashtbl.replace records istr n;
            Some (istr, book_entry conf base istr))
        in
        let entries (p, exact, _) =
          if exact then Driver.dict_exact_count base d p
          else Driver.dict_entries_count base d p
        in
        let groups =
          List.filter_map
            (fun (g, _, l) ->
              match List.filter_map entry (List.concat_map entries l) with
              | [] -> None
              | l -> Some (g, List.length l, l))
            groups
        in
        { count = size groups; groups; records }
      in
      let max = book_max_results conf in
      match book_range conf with
      | Some (a, b) ->
          let rec from = function
            | (g, _, _) :: _ as l when g = a -> l
            | _ :: l -> from l
            | [] -> []
          in
          let rec until acc = function
            | ((g, _, _) as x) :: l ->
                if g = b then List.rev (x :: acc) else until (x :: acc) l
            | [] -> List.rev acc
          in
          listed
            (List.filter
               (fun (_, n, _) -> a = b || n < max)
               (until [] (from groups)))
      | None ->
          let count = size groups in
          if count < max then listed groups
          else
            {
              count;
              groups = List.map (fun (g, n, _) -> (g, n, [])) groups;
              records = Hashtbl.create 1;
            })

(* The entries of a group in the order of the page, each with the last term
   heading it in the order from the last term ("" otherwise) *)
let book_order conf base l =
  let alphabetic (_, s1) (_, s2) =
    let rss1 = Place.without_suburb s1 in
    let rss2 = Place.without_suburb s2 in
    if rss1 = rss2 then
      Gutil.alphabetic_order (Place.only_suburb s1) (Place.only_suburb s2)
    else Gutil.alphabetic_order rss1 rss2
  in
  if rev_order conf base then
    List.rev_map (fun ((_, s) as x) -> (Dict.last_terms s, x)) l
    |> List.sort (fun (t1, x1) (t2, x2) ->
        match compare_terms t1 t2 with 0 -> alphabetic x1 x2 | c -> c)
    |> List.map (fun (t, (k, s)) ->
        (k, s, match t with [] -> "" | t :: _ -> t))
  else List.sort alphabetic l |> List.map (fun (k, s) -> (k, s, ""))

(* The place of [istr] in the page: its group, the entry before it in the
   group and its heading; [None] when it is not listed in the page *)
let book_place conf base istr =
  List.find_map
    (fun (ini, _, l) ->
      let rec loop prev = function
        | (k, _, head) :: l ->
            if Driver.Istr.equal k istr then Some (ini, prev, head)
            else loop (Some k) l
        | [] -> None
      in
      loop None (book_order conf base l))
    (book conf base).groups
