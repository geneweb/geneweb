(* $Id: history.ml v7.1 15/10/2026 23:13:10 $ *)
(* Copyright (c) 1998-2007 INRIA *)

open Config
open Def
open Util
module Driver = Geneweb_db.Driver
module Gutil = Geneweb_db.Gutil

let file_name conf = Filename.concat (GWPARAM.bpath conf.bname) "history"

(* Record history when committing updates *)

let ext_flags =
  [ Open_wronly; Open_append; Open_creat; Open_text; Open_nonblock ]

(* ********************************************************************** *)
(*  [Fonc] slash_name_of_key : string -> string -> int -> string          *)

(* ********************************************************************** *)

(** [Description] : Renvoie la clé nom/prénom/occ. [Args] :
    - fn : string
    - sn : string
    - occ : int [Retour] : string [Rem] : Non exporté en clair hors de ce
      module. *)
let slash_name_of_key fn sn occ =
  let space_to_unders = Mutil.tr ' ' '_' in
  let fn = space_to_unders (Name.lower fn) in
  let sn = space_to_unders (Name.lower sn) in
  sn ^ "/" ^ fn ^ "/" ^ string_of_int occ

(* ********************************************************************** *)
(* [Fonc] diff_visibility :
            config -> base -> gen_person -> gen_person -> string array *)

(* ********************************************************************** *)

(** [Description] : Si la visibilité de la personne a changé (entre l'ancienne
    et la nouvelle), alors on revoie un tableau avec la nouvelle visibilité.
    [Args] :
    - conf : configuration de la base
    - base : base de donnée
    - op : la person avant les modifications
    - np : la person après les modifications [Retour] : string array [Rem] : Non
      exporté en clair hors de ce module. *)
let diff_visibility conf base op np =
  let k = slash_name_of_key np.first_name np.surname np.occ in
  let empty_union = { family = [||] } in
  let empty_ascend = { parents = None; consang = Adef.fix (-1) } in
  let op = Futil.map_person_ps (fun p -> p) (Driver.insert_string base) op in
  let np = Futil.map_person_ps (fun p -> p) (Driver.insert_string base) np in
  let o_p =
    Geneweb_db.Driver.person_of_gen_person base (op, empty_ascend, empty_union)
  in
  let n_p =
    Geneweb_db.Driver.person_of_gen_person base (np, empty_ascend, empty_union)
  in
  let tmp_conf = { conf with wizard = false; friend = false } in
  let old_visibility = Util.authorized_age tmp_conf base o_p in
  let new_visibility = Util.authorized_age tmp_conf base n_p in
  if old_visibility <> new_visibility then
    [| "VISIBLE"; k; string_of_bool new_visibility |]
  else [||]

type kind_diff =
  | Diff_person of
      (Driver.iper, Driver.iper, string) gen_person
      * (Driver.iper, Driver.iper, string) gen_person
  | Diff_string of (string * string * int) * (string * string * int)

(* ********************************************************************** *)
(*  [Fonc] diff_key : gen_person -> gen_person -> string array            *)

(* ********************************************************************** *)

(** [Description] : Si la clé de la personne a changé, alors on renvoie un
    tableau avec l'ancienne clé et la nouvelle clé. [Args] :
    - op : la person avant les modifications
    - np : la person après les modifications [Retour] : string array [Rem] : Non
      exporté en clair hors de ce module. *)
let diff_key d =
  match d with
  | Diff_person (op, np) ->
      let o_key = slash_name_of_key op.first_name op.surname op.occ in
      let n_key = slash_name_of_key np.first_name np.surname np.occ in
      if o_key <> n_key then [| "KEY"; o_key; n_key |] else [||]
  | Diff_string ((ofn, osn, oocc), (fn, sn, occ)) ->
      let o_key = slash_name_of_key ofn osn oocc in
      let n_key = slash_name_of_key fn sn occ in
      if o_key <> n_key then [| "KEY"; o_key; n_key |] else [||]

(* ********************************************************************** *)
(* [Fonc] diff_person :
            config -> base -> gen_person -> gen_person -> string array *)

(* ********************************************************************** *)

(** [Description] : Fonction qui ajouté des paramètres passés dans la ligne de
    commande de notify_change. Elle permet de savoir quelle genre de
    modifications ont été faites. [Args] :
    - conf : configuration de la base
    - base : base de donnée
    - op : la person avant les modifications
    - np : la person après les modifications [Retour] : string array [Rem] : Non
      exporté en clair hors de ce module. *)
let diff_person conf base changed =
  match changed with
  | U_Add_person _ | U_Delete_person _ -> [||]
  | U_Modify_person (o, n) ->
      Array.append
        (diff_key (Diff_person (o, n)))
        (diff_visibility conf base o n)
  | U_Merge_person (p1, p2, p) ->
      let args_p1 =
        Array.append
          (diff_key (Diff_person (p1, p)))
          (diff_visibility conf base p1 p)
      in
      let args_p2 =
        Array.append
          (diff_key (Diff_person (p2, p)))
          (diff_visibility conf base p2 p)
      in
      Array.append args_p1 args_p2
  | U_Send_image _ | U_Delete_image _
  | U_Add_family (_, _)
  | U_Modify_family (_, _, _)
  | U_Delete_family (_, _)
  | U_Invert_family (_, _)
  | U_Merge_family (_, _, _, _)
  | U_Add_parent (_, _) ->
      [||]
  | U_Change_children_name (_, l) ->
      List.fold_left
        (fun accu ((ofn, osn, oocc, _), (fn, sn, occ, _)) ->
          Array.append accu
            (diff_key (Diff_string ((ofn, osn, oocc), (fn, sn, occ)))))
        [||] l
  | U_Multi (o, n) -> diff_key (Diff_person (o, n))
  | U_Notes (_, _) | U_Kill_ancestors _ -> [||]

(* ************************************************************************ *)
(*  [Fonc] notify_change : config -> base -> base_changed -> string -> unit *)

(* ************************************************************************ *)

(** [Description] : Appel le script défini par la variable notify_change du
    fichier gwf. [Args] :
    - conf : configuration de la base
    - base : base de donnée
    - changed : le type de modification (voir def.mli)
    - action : le code du type de modification [Retour] : Néant [Rem] : Non
      exporté en clair hors de ce module. *)
let notify_change conf base changed action =
  if Sys.unix then
    match List.assoc_opt "notify_change" conf.base_env with
    | Some comm -> (
        let base_args =
          match changed with
          | U_Add_person p
          | U_Modify_person (_, p)
          | U_Delete_person p
          | U_Merge_person (_, _, p)
          | U_Send_image p
          | U_Delete_image p
          | U_Add_family (p, _)
          | U_Modify_family (p, _, _)
          | U_Delete_family (p, _)
          | U_Invert_family (p, _)
          | U_Merge_family (p, _, _, _)
          | U_Add_parent (p, _)
          | U_Kill_ancestors p
          | U_Change_children_name (p, _)
          | U_Multi (_, p) ->
              let key = slash_name_of_key p.first_name p.surname p.occ in
              [| key; Driver.Iper.to_string p.key_index |]
          | U_Notes (Some num, file) -> [| file; string_of_int num |]
          | U_Notes (None, file) -> [| file |]
        in
        let optional_args = diff_person conf base changed in
        let args = Array.append base_args optional_args in
        let args =
          Array.append [| comm; conf.bname; conf.user; action |] args
        in
        match Unix.fork () with
        | 0 ->
            if Unix.fork () <> 0 then exit 0
            else (
              (try Unix.execvp comm args with _ -> ());
              exit 0)
        | id -> ignore (Unix.waitpid [] id))
    | None -> ()

let history_item = function
  | U_Add_person p
  | U_Modify_person (_, p)
  | U_Delete_person p
  | U_Merge_person (_, _, p)
  | U_Send_image p
  | U_Delete_image p
  | U_Add_family (p, _)
  | U_Modify_family (p, _, _)
  | U_Delete_family (p, _)
  | U_Invert_family (p, _)
  | U_Merge_family (p, _, _, _)
  | U_Add_parent (p, _)
  | U_Kill_ancestors p
  | U_Change_children_name (p, _)
  | U_Multi (_, p) ->
      "(" ^ p.first_name ^ "." ^ string_of_int p.occ ^ " " ^ p.surname ^ ")"
  | U_Notes (Some num, file) ->
      let s = string_of_int num in
      if file = "" then s else file ^ "/" ^ s
  | U_Notes (None, file) -> file

let write_history_lines conf changes action =
  match List.assoc_opt "history" conf.base_env with
  | Some "yes" when not conf.manitou -> (
      match
        try Some (Secure.open_out_gen ext_flags 0o644 (file_name conf))
        with Sys_error _ -> None
      with
      | Some oc ->
          let today = (Util.sprintf_today conf :> string) in
          List.iter
            (fun changed ->
              Printf.fprintf oc "%s [%s] %s %s\n" today conf.user action
                (history_item changed))
            changes;
          close_out oc
      | None -> ())
  | _ -> ()

(* ************************************************************************ *)
(*  [Fonc] gen_record : config -> base -> base_changed -> string -> unit    *)

(* ************************************************************************ *)

(** [Description] : Enregistre dans le fichier historique si la variable
    "hitory" du fichier gwf est valorisée à "yes". Le fait qu'on ait des
    gen_person, nous permet de pouvoir faire un diff entre avant et après la
    modification d'une personne. [Args] :
    - conf : configuration de la base
    - base : base de donnée
    - changed : le type de modification (voir def.mli)
    - action : le code du type de modification [Retour] : Néant [Rem] : Non
      exporté en clair hors de ce module. *)
let gen_record conf base changed action =
  write_history_lines conf [ changed ] action;
  HistoryDiff.record_diff conf base changed;
  (* Effet de bord des modifications en masse : on peut facilement  *)
  (* créer 5000 nouveaux processus à chaque mise à jour.            *)
  (* Pour éviter cela, on n'appelle jamais notify_change lors de la *)
  (* mise à jour de l'historique.                                   *)
  match changed with
  | U_Multi _ -> ()
  | _ -> notify_change conf base changed action

(* ************************************************************************ *)
(*  [Fonc] record : config -> base -> base_changed -> string -> unit        *)

(* ************************************************************************ *)

(** [Description] : Suite à la mise à jour de la base, on réalise les
    traitements suivant :
    - mise à jour (si nécessaire) du fichier gwf pour le sosa_ref
    - mise à jour du fichier historique
    - appel du script notify_change [Args] :
    - conf : configuration de la base
    - base : base de donnée
    - changed : le type de modification (voir def.mli)
    - action : le code du type de modification [Retour] : Néant [Rem] : Non
      exporté en clair hors de ce module. *)
let record conf base changed action =
  (* Mise à jour du fichier gwf si le sosa_ref a changé. *)
  (match changed with
  | U_Modify_person (_, p) ->
      let fn, sn, occ, ip = (p.first_name, p.surname, p.occ, p.key_index) in
      update_gwf_sosa conf base (ip, (fn, sn, occ))
  | U_Merge_person (p1, _, p) ->
      let fn, sn, occ, ip = (p1.first_name, p1.surname, p1.occ, p1.key_index) in
      update_gwf_sosa conf base (ip, (fn, sn, occ));
      (* On n'a pas besoin de faire un update sur "p2" *)
      (* parce qu'on le fait sur p dans tous les cas.  *)
      let fn, sn, occ, ip = (p.first_name, p.surname, p.occ, p.key_index) in
      update_gwf_sosa conf base (ip, (fn, sn, occ))
  | U_Change_children_name (_, l) ->
      List.iter
        (fun (_, (fn, sn, occ, ip)) ->
          update_gwf_sosa conf base (ip, (fn, sn, occ)))
        l
  | _ -> ());
  (* Mise à jour du fichier historique et appel de notify_change. *)
  gen_record conf base changed action

let record_multi conf base changes action =
  write_history_lines conf changes action;
  List.iter (HistoryDiff.record_diff conf base) changes

(* ************************************************************************ *)
(*  [Fonc] notify : config -> base -> string -> unit                        *)

(* ************************************************************************ *)

(** [Description] : Appel explicite de notify_change suite à une modification de
    masse de la base (typiquement, le dico des lieux). On évite comme ça la
    création de 5000 processus. [Args] :
    - conf : configuration de la base
    - base : base de donnée
    - action : le code du type de modification [Retour] : Néant [Rem] : Non
      exporté en clair hors de ce module. *)
let notify conf base action =
  let empty_person = Driver.empty_person base Driver.Iper.dummy in
  let empty_person =
    Util.string_gen_person base (Driver.gen_person_of_person empty_person)
  in
  notify_change conf base (U_Multi (empty_person, empty_person)) action

(* Request for history printing *)

let line_tpl = "0000-00-00 00:00:00 xx ."

let line_fields line =
  if String.length line > String.length line_tpl then
    let time = String.sub line 0 19 in
    let user, i =
      match (line.[20], String.index_opt line ']') with
      | '[', Some i ->
          let user = String.sub line 21 (i - 21) in
          (user, i + 2)
      | _ -> ("", 20)
    in
    let action = String.sub line i 2 in
    let key =
      let i = i + 3 in
      if i >= String.length line then None
      else Some (String.sub line i (String.length line - i))
    in
    Some (time, user, action, key)
  else None

type hist_item =
  | HI_notes of string * int option
  | HI_ind of Driver.person
  | HI_none

(* Recherche dans l'historique : "aaa bbb ccc"
   - chaque mot doit être présent dans la ligne (ET logique) ;
   - sauf avec c=on, la ligne et les mots passent par Name.lower avant
     la comparaison (accents, majuscules, ponctuation) ;
   - si aaa est une date (AAAA, AAAA-MM, AAAA-MM-JJ), éventuellement
     suivie d'une heure (HH, HH:MM, HH:MM:SS), on se place directement
     sur la période par dichotomie dans le fichier, et on s'arrête dès
     qu'on la quitte. *)
type search = {
  case_sens : bool;
  words : string list; (* mots tels que saisis, pour le surlignage *)
  norm_words : string list; (* mots normalisés, pour la comparaison *)
  date_prefix : string option; (* "2026-12-04 19", "2019-01"… *)
}

type 'a env =
  | Vinfo of string * string * string * hist_item * string
  | Vpos of int ref
  | Vsearch of search
  | Vother of 'a
  | Vnone

let get_env v env = try Templ.Env.find v env with Not_found -> Vnone
let get_vother = function Vother x -> Some x | _ -> None
let set_vother x = Vother x
let all_digits s = s <> "" && String.for_all (fun c -> c >= '0' && c <= '9') s

let is_date_word w =
  let n k x = String.length x = k && all_digits x in
  match String.split_on_char '-' w with
  | [ y ] -> n 4 y
  | [ y; m ] -> n 4 y && n 2 m
  | [ y; m; d ] -> n 4 y && n 2 m && n 2 d
  | _ -> false

let is_time_word w =
  let l = String.split_on_char ':' w in
  List.length l <= 3
  && List.for_all (fun x -> String.length x = 2 && all_digits x) l

let make_search case_sens s =
  let words = String.split_on_char ' ' s |> List.filter (( <> ) "") in
  let norm = if case_sens then Fun.id else Name.lower in
  let norm_words = List.map norm words |> List.filter (( <> ) "") in
  let date_prefix =
    match words with
    | d :: t :: _ when String.length d = 10 && is_date_word d && is_time_word t
      ->
        Some (d ^ " " ^ t)
    | d :: _ when is_date_word d -> Some d
    | _ -> None
  in
  { case_sens; words; norm_words; date_prefix }

let contains_sub s sub =
  let n = String.length s and m = String.length sub in
  let rec matches i j = j = m || (s.[i + j] = sub.[j] && matches i (j + 1)) in
  let rec loop i = i + m <= n && (matches i 0 || loop (i + 1)) in
  m = 0 || loop 0

let line_matches sr line =
  let line = if sr.case_sens then line else Name.lower line in
  List.for_all (contains_sub line) sr.norm_words

(* Une ligne d'historique bien formée commence par "AAAA-MM-JJ HH:MM:SS". *)
let is_date_line l =
  String.length l >= 19
  && l.[4] = '-'
  && l.[7] = '-'
  && l.[10] = ' '
  && l.[13] = ':'
  && l.[16] = ':'
  && all_digits (String.sub l 0 4)

let possibly_highlight env s =
  match get_env "search" env with
  | Vsearch sr ->
      List.fold_left
        (fun s w ->
          if in_text sr.case_sens w s then html_highlight sr.case_sens w s
          else s)
        s sr.words
  | _ -> s

let safe_val (s : Adef.safe_string) = Templ.VVstring (s :> string)

let rec eval_var conf base env _ _ = function
  | [ "first_name" ] -> (
      match get_env "info" env with
      | Vinfo (_, _, _, HI_ind p, _) ->
          Templ.VVstring (Driver.p_first_name base p)
      | _ -> VVstring "")
  | [ "is_note" ] -> (
      match get_env "info" env with
      | Vinfo (_, _, _, HI_notes (_, _), _) -> VVbool true
      | _ -> VVbool false)
  | [ "is_person" ] -> (
      match get_env "info" env with
      | Vinfo (_, _, _, HI_ind _p, _) -> VVbool true
      | _ -> VVbool false)
  | [ "key" ] -> (
      match get_env "info" env with
      | Vinfo (_, _, _, _, s) -> VVstring (possibly_highlight env s)
      | _ -> raise Not_found)
  | "note" :: "page" :: sl -> (
      match get_env "info" env with
      | Vinfo (_, _, _, HI_notes (s, _), _) ->
          let s =
            match sl with
            | [ "v" ] -> s
            | [] -> possibly_highlight env s
            | _ -> raise Not_found
          in
          VVstring s
      | _ -> raise Not_found)
  | [ "note"; "part" ] -> (
      match get_env "info" env with
      | Vinfo (_, _, _, HI_notes (_, Some x), _) -> VVstring (string_of_int x)
      | Vinfo (_, _, _, HI_notes (_, None), _) -> VVstring ""
      | _ -> raise Not_found)
  | [ "permalink" ] ->
      VVstring (Permalink.script conf (Permalink.query conf base) :> string)
  | "person" :: sl -> (
      match get_env "info" env with
      | Vinfo (_, _, _, HI_ind p, _) -> eval_person_field_var conf base env p sl
      | _ -> raise Not_found)
  | [ "pos" ] -> (
      match get_env "pos" env with
      | Vpos r -> VVstring (string_of_int !r)
      | _ -> raise Not_found)
  | [ "time" ] -> (
      match get_env "info" env with
      | Vinfo (s, _, _, _, _) -> VVstring (possibly_highlight env s)
      | _ -> raise Not_found)
  | [ "time_epoch" ] -> (
      match get_env "info" env with
      | Vinfo (s, _, _, _, _) ->
          VVstring
            (Option.fold ~none:"" ~some:string_of_int (Mutil.epoch_of_date s))
      | _ -> VVstring "")
  | "update" :: sl -> (
      match get_env "info" env with
      | Vinfo (_, u, _, _, _) -> eval_string u sl
      | _ -> raise Not_found)
  | "user" :: sl -> (
      match get_env "info" env with
      | Vinfo (_, _, s, _, _) ->
          let s =
            match sl with
            | [ "v" ] -> s
            | [] -> possibly_highlight env s
            | _ -> raise Not_found
          in
          VVstring s
      | _ -> raise Not_found)
  | _ -> raise Not_found

and eval_string s = function
  | [ "var" ] -> VVother (eval_string s)
  | [] -> VVstring s
  | _ -> raise Not_found

and eval_person_field_var conf base env p = function
  | [ "access" ] -> safe_val (Util.acces conf base p :> Adef.safe_string)
  | [ "dates" ] -> safe_val (DateDisplay.short_dates_text conf base p)
  | [ "has_history" ] ->
      let fn = Driver.sou base (Driver.get_first_name p) in
      let sn = Driver.sou base (Driver.get_surname p) in
      let occ = Driver.get_occ p in
      let person_file = HistoryDiff.history_file fn sn occ in
      VVbool (Sys.file_exists (HistoryDiff.history_path conf person_file))
  | [ "history_file" ] ->
      let fn = Driver.sou base (Driver.get_first_name p) in
      let sn = Driver.sou base (Driver.get_surname p) in
      let occ = Driver.get_occ p in
      VVstring (HistoryDiff.history_file fn sn occ)
  | [ "index" ] -> Templ.VVstring (Driver.Iper.to_string (Driver.get_iper p))
  | [ "is_public" ] -> VVbool (Driver.get_access p = Public)
  | [ "is_semi_public" ] -> VVbool (Driver.get_access p = SemiPublic)
  | [ "is_private" ] -> VVbool (Driver.get_access p = Private)
  | [ "has_titles" ] -> VVbool (Driver.get_titles p <> [])
  | [ "title" ] -> safe_val (person_title conf base p)
  | [] ->
      VVstring
        (possibly_highlight env
           (person_text_with_occ conf base env p : Adef.safe_string :> string))
  | _ -> VVstring "person..."

(* Quand un mot de la recherche correspond au prénom, on affiche le prénom
   suivi de son numéro d'occurrence, comme dans la clé (Juliette.1 Viguier),
   pour distinguer les homonymes. "juliette" et "juliette.1" conviennent tous
   les deux, puisqu'on compare avec "prénom.occ". *)
and person_text_with_occ conf base env p =
  let fn_occ base p =
    Driver.p_first_name base p ^ "." ^ string_of_int (Driver.get_occ p)
  in
  let first_name_matches =
    match get_env "search" env with
    | Vsearch sr ->
        let fn = fn_occ base p in
        let fn = if sr.case_sens then fn else Name.lower fn in
        List.exists (contains_sub fn) sr.norm_words
    | _ -> false
  in
  if first_name_matches then gen_person_text ~p_first_name:fn_occ conf base p
  else simple_person_text conf base p

and simple_person_text conf base p =
  match main_title conf base p with
  | Some t -> titled_person_text conf base p t
  | None -> gen_person_text conf base p

(* Temps maximal de parcours une fois au moins un résultat affiché. *)
let max_scan_time = 3.0

(* Nombre de lignes consécutives antérieures à la période cherchée au-delà
   duquel on considère qu'on l'a quittée (tolère quelques lignes mal
   placées dans le fichier). *)
let max_past_lines = 100

(* Position du début de la première ligne dont la date est postérieure au
   préfixe [p] ("2019-01", "2026-12-04 19"…), par dichotomie : le fichier
   history est trié par date. Les lignes qui ne commencent pas par une date
   (lignes abîmées, caractères NUL) sont ignorées. Renvoie la longueur du
   fichier si aucune ligne n'est postérieure à [p]. *)
let date_upper_bound ic p =
  let len = String.length p in
  let after l = String.sub l 0 len > p in
  let rec read_date_line () =
    let start = pos_in ic in
    match input_line ic with
    | l -> if is_date_line l then Some (start, l) else read_date_line ()
    | exception End_of_file -> None
  in
  (* première ligne datée commençant à [off] ou après *)
  let line_at off =
    seek_in ic off;
    (if off > 0 then try ignore (input_line ic) with End_of_file -> ());
    read_date_line ()
  in
  let rec bsearch lo hi =
    if hi - lo <= 65536 then lo
    else
      let mid = lo + ((hi - lo) / 2) in
      match line_at mid with
      | Some (_, l) when not (after l) -> bsearch mid hi
      | _ -> bsearch lo mid
  in
  let lo = bsearch 0 (in_channel_length ic) in
  (* fin linéaire sur au plus ~64 Ko *)
  let rec scan = function
    | Some (start, l) -> if after l then start else scan (read_date_line ())
    | None -> in_channel_length ic
  in
  scan (line_at lo)

let print_foreach conf base print_ast eval_expr =
  let eval_int_expr env ep e =
    let s = eval_expr env ep e in
    try int_of_string s with Failure _ -> raise Not_found
  in
  let rec print_foreach env xx _ s sl el al =
    match (s, sl) with
    | "history_line", [] -> print_foreach_history_line env xx el al
    | _, _ -> raise Not_found
  and print_foreach_history_line env xx el al =
    match
      try Some (Secure.open_in_bin (file_name conf)) with Sys_error _ -> None
    with
    | Some ic -> (
        try
          let date_prefix =
            match get_env "search" env with
            | Vsearch { date_prefix = Some p; _ } -> Some p
            | _ -> None
          in
          (* première page d'une recherche par date : on se place
             directement à la fin de la période *)
          let start_pos () =
            match date_prefix with
            | Some p -> date_upper_bound ic p
            | None -> in_channel_length ic
          in
          let k, pos, wiz =
            match el with
            | [ [ e1 ]; [ e2 ]; [ e3 ] ] ->
                let k = eval_int_expr env xx e1 in
                let pos =
                  try eval_int_expr env xx e2 with Not_found -> start_pos ()
                in
                let wiz = eval_expr env xx e3 in
                (k, pos, wiz)
            | [] -> (3, start_pos (), "")
            | _ -> raise Not_found
          in
          let pos =
            let vv = (ref (Bytes.create 0), ref 0) in
            let t0 = Unix.gettimeofday () in
            let rec loop pos i n past_n =
              if
                i > 0
                && n land 1023 = 0
                && Unix.gettimeofday () -. t0 > max_scan_time
              then pos (* au moins un résultat : "suite" reprendra à pos *)
              else
                match
                  try Some (Mutil.rev_input_line ic pos vv)
                  with End_of_file -> None
                with
                | None -> 0
                | Some (line, pos') -> (
                    let past_n =
                      match date_prefix with
                      | Some p when is_date_line line ->
                          if String.sub line 0 (String.length p) < p then
                            past_n + 1
                          else 0
                      | _ -> past_n
                    in
                    if past_n >= max_past_lines then 0
                      (* période quittée : plus aucun résultat possible *)
                    else
                      match history_info env line wiz with
                      | None -> loop pos' i (n + 1) past_n
                      | Some _ when i >= k -> pos
                      | Some info ->
                          List.iter
                            (print_ast (Templ.Env.add "info" info env) xx)
                            al;
                          loop pos' (i + 1) (n + 1) past_n)
            in
            loop pos 0 0 0
          in
          (match get_env "pos" env with Vpos r -> r := pos | _ -> ());
          close_in ic
        with e ->
          close_in ic;
          raise e)
    | None -> ()
  and history_info env line wiz =
    match line_fields line with
    | Some (time, user, action, keyo) ->
        let key = Option.value ~default:"" keyo in
        (* filtre magicien d'abord : il est bien moins coûteux *)
        let found () =
          match get_env "search" env with
          | Vsearch sr -> line_matches sr line
          | _ -> true
        in
        if (wiz = "" || user = wiz) && found () then
          let hist_item =
            match keyo with
            | Some key -> (
                match action with
                | "mn" -> (
                    let i, j =
                      try
                        let i = String.rindex key '/' in
                        (i, i + 1)
                      with Not_found -> (0, 0)
                    in
                    let pg = String.sub key 0 i in
                    let s = String.sub key j (String.length key - j) in
                    try HI_notes (pg, Some (int_of_string s))
                    with Failure _ -> HI_notes (key, None))
                | _ -> (
                    match Gutil.person_ht_find_all base key with
                    | [ ip ] -> HI_ind (pget conf base ip)
                    | _ -> HI_none))
            | None -> HI_none
          in
          let not_displayed =
            match hist_item with
            | HI_ind p ->
                is_hidden p
                || (is_hide_names conf p && not (authorized_age conf base p))
            | _ -> false
          in
          if not_displayed then None
          else Some (Vinfo (time, action, user, hist_item, key))
        else None
    | None -> None
  in
  print_foreach

let print conf base =
  let env = Templ.Env.add "pos" (Vpos (ref 0)) Templ.Env.empty in
  let env =
    match p_getenv_notrim conf.env "s" with
    | Some s when String.trim s <> "" ->
        let case_sens = p_getenv conf.env "c" = Some "on" in
        Templ.Env.add "search" (Vsearch (make_search case_sens s)) env
    | _ -> env
  in
  let ifun =
    Templ.
      {
        eval_var = eval_var conf base;
        eval_transl = (fun _ -> Templ.eval_transl conf);
        eval_predefined_apply = (fun _ -> raise Not_found);
        get_vother;
        set_vother;
        print_foreach = print_foreach conf base;
      }
  in
  Templ.output conf ifun env () "updhist"
