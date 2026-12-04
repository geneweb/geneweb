(* $Id: history.ml,v 5.14 2007-09-12 09:58:44 ddr Exp $ *)
(* Copyright (c) 1998-2007 INRIA *)

(* S: Fail if conf.bname is undefined? *)
let file_name conf =
  let bname =
    if Filename.check_suffix conf.Config.bname ".gwb" then conf.bname
    else conf.bname ^ ".gwb"
  in
  Filename.concat (GWPARAM.bpath bname) "history"

(* Record history when committing updates *)

let ext_flags =
  [ Open_wronly; Open_append; Open_creat; Open_text; Open_nonblock ]

(* ********************************************************************** *)
(*  [Fonc] slash_name_of_key : string -> string -> int -> string          *)

(* ********************************************************************** *)

(** [Description] : Renvoie la clé nom/prénom/occ.
    [Args] :
      - fn  : string
      - sn  : string
      - occ : int
    [Retour] : string
    [Rem] : Non exporté en clair hors de ce module.                       *)
let slash_name_of_key fn sn occ =
  let space_to_unders = Ext_string.tr ' ' '_' in
  let fn = space_to_unders (Name.lower fn) in
  let sn = space_to_unders (Name.lower sn) in
  sn ^ "/" ^ fn ^ "/" ^ string_of_int occ

(* ********************************************************************** *)
(* [Fonc] diff_visibility :
            config -> base -> gen_person -> gen_person -> string array *)

(* ********************************************************************** *)

(** [Description] : Si la visibilité de la personne a changé (entre
                    l'ancienne et la nouvelle), alors on revoie un tableau
                    avec la nouvelle visibilité.
    [Args] :
      - conf : configuration de la base
      - base : base de donnée
      - op   : la person avant les modifications
      - np   : la person après les modifications
    [Retour] : string array
    [Rem] : Non exporté en clair hors de ce module.                       *)
let diff_visibility conf base op np =
  let k =
    slash_name_of_key
      (Gwdb.sou base np.Def.first_name)
      (Gwdb.sou base np.surname) np.occ
  in
  let empty_union = { Def.family = [||] } in
  let empty_ascend = { Def.parents = None; consang = Adef.fix (-1) } in
  let o_p = Gwdb.person_of_gen_person base (op, empty_ascend, empty_union) in
  let n_p = Gwdb.person_of_gen_person base (np, empty_ascend, empty_union) in
  let tmp_conf = { conf with Config.wizard = false; friend = false } in
  let old_visibility = Person.is_visible tmp_conf base o_p in
  let new_visibility = Person.is_visible tmp_conf base n_p in
  if old_visibility <> new_visibility then
    [| "VISIBLE"; k; string_of_bool new_visibility |]
  else [||]

type kind_diff =
  | Diff_person of
      Gwdb.base
      * (Gwdb.iper, Gwdb.iper, Gwdb.istr) Def.gen_person
      * (Gwdb.iper, Gwdb.iper, Gwdb.istr) Def.gen_person
  | Diff_string of (string * string * int) * (string * string * int)

(* ********************************************************************** *)
(*  [Fonc] diff_key : gen_person -> gen_person -> string array            *)

(* ********************************************************************** *)

(** [Description] : Si la clé de la personne a changé, alors on renvoie un
                    tableau avec l'ancienne clé et la nouvelle clé.
    [Args] :
      - op   : la person avant les modifications
      - np   : la person après les modifications
    [Retour] : string array
    [Rem] : Non exporté en clair hors de ce module.                       *)
let diff_key d =
  match d with
  | Diff_person (base, op, np) ->
      let o_key =
        slash_name_of_key
          (Gwdb.sou base op.first_name)
          (Gwdb.sou base op.surname) op.occ
      in
      let n_key =
        slash_name_of_key
          (Gwdb.sou base np.first_name)
          (Gwdb.sou base np.surname) np.occ
      in
      if o_key <> n_key then [| "KEY"; o_key; n_key |] else [||]
  | Diff_string ((ofn, osn, oocc), (fn, sn, occ)) ->
      let o_key = slash_name_of_key ofn osn oocc in
      let n_key = slash_name_of_key fn sn occ in
      if o_key <> n_key then [| "KEY"; o_key; n_key |] else [||]

(* ********************************************************************** *)
(* [Fonc] diff_person :
            config -> base -> gen_person -> gen_person -> string array *)

(* ********************************************************************** *)

(** [Description] : Fonction qui ajouté des paramètres passés dans la
                    ligne de commande de notify_change. Elle permet de
                    savoir quelle genre de modifications ont été faites.
    [Args] :
      - conf : configuration de la base
      - base : base de donnée
      - op   : la person avant les modifications
      - np   : la person après les modifications
    [Retour] : string array
    [Rem] : Non exporté en clair hors de ce module.                       *)
let diff_person conf base changed =
  match changed with
  | Def.U_Add_person _ | U_Delete_person _ -> [||]
  | U_Modify_person (o, n) ->
      Array.append
        (diff_key (Diff_person (base, o, n)))
        (diff_visibility conf base o n)
  | U_Merge_person (p1, p2, p) ->
      let args_p1 =
        Array.append
          (diff_key (Diff_person (base, p1, p)))
          (diff_visibility conf base p1 p)
      in
      let args_p2 =
        Array.append
          (diff_key (Diff_person (base, p2, p)))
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
        (fun accu (old_person, new_person) ->
          Array.append accu
            (diff_key
               (Diff_string
                  ( ( Gwdb.sou base old_person.Def.first_name,
                      Gwdb.sou base old_person.Def.surname,
                      old_person.Def.occ ),
                    ( Gwdb.sou base new_person.Def.first_name,
                      Gwdb.sou base new_person.Def.surname,
                      new_person.Def.occ ) ))))
        [||] l
  | U_Multi (o, n, _) -> diff_key (Diff_person (base, o, n))
  | U_Notes (_, _) | U_Kill_ancestors _ -> [||]

(* ************************************************************************ *)
(*  [Fonc] notify_change : config -> base -> base_changed -> string -> unit *)

(* ************************************************************************ *)

(** [Description] : Appel le script défini par la variable notify_change du
                    fichier gwf.
    [Args] :
      - conf : configuration de la base
      - base : base de donnée
      - changed : le type de modification (voir def.mli)
      - action : le code du type de modification
    [Retour] : Néant
    [Rem] : Non exporté en clair hors de ce module.                         *)
let notify_change conf base changed action =
  let notify_change =
    if Option.is_some conf.Config.notify_change then conf.notify_change
    else List.assoc_opt "notify_change" conf.base_env
  in
  match notify_change with
  | Some comm -> (
      let base_args =
        match changed with
        | Def.U_Add_person p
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
        | U_Multi (_, p, _) ->
            let key =
              slash_name_of_key
                (Gwdb.sou base p.first_name)
                (Gwdb.sou base p.surname) p.occ
            in
            [| key; Gwdb.string_of_iper p.key_index |]
        | U_Notes (Some num, file) -> [| file; string_of_int num |]
        | U_Notes (None, file) -> [| file |]
      in
      let optional_args = diff_person conf base changed in
      let args = Array.append base_args optional_args in
      let args = Array.append [| comm; conf.bname; conf.user; action |] args in
      match Unix.fork () with
      | 0 ->
          if Unix.fork () <> 0 then exit 0
          else (
            (try Unix.execvp comm args with _ -> ());
            exit 0)
      | id -> ignore (Unix.waitpid [] id))
  | None -> ()

(* ************************************************************************ *)
(*  [Fonc] gen_record : config -> base -> base_changed -> string -> unit    *)

(* ************************************************************************ *)

(** [Description] : Enregistre dans le fichier historique si la variable
      "hitory" du fichier gwf est valorisée à "yes". Le fait qu'on ait des
      gen_person, nous permet de pouvoir faire un diff entre avant et après
      la modification d'une personne.
    [Args] :
      - conf : configuration de la base
      - base : base de donnée
      - changed : le type de modification (voir def.mli)
      - action : le code du type de modification
    [Retour] : Néant
    [Rem] : Non exporté en clair hors de ce module.                         *)
let gen_record conf base changed action =
  (match List.assoc_opt "history" conf.Config.base_env with
  | Some "yes" when not conf.manitou -> (
      let item =
        match changed with
        | Def.U_Add_person p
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
        | U_Multi (_, p, _) ->
            Gwdb.sou base p.first_name ^ "." ^ string_of_int p.occ ^ " "
            ^ Gwdb.sou base p.surname
        | U_Notes (Some num, file) ->
            let s = string_of_int num in
            if file = "" then s else file ^ "/" ^ s
        | U_Notes (None, file) -> file
      in
      let fname = file_name conf in
      match
        try Some (Secure.open_out_gen ext_flags 0o644 fname)
        with Sys_error _ -> None
      with
      | Some oc ->
          Printf.fprintf oc "%s [%s] %s %s\n" (Util.sprintf_today conf)
            conf.user action item;
          close_out oc
      | None -> ())
  | _ -> ());
  HistoryDiff.record_diff conf base changed;
  (* Effet de bord des modifications en masse : on peut facilement  *)
  (* créer 5000 nouveaux processus à chaque mise à jour.            *)
  (* Pour éviter cela, on n'appelle jamais notify_change lors de la *)
  (* mise à jour de l'historique.                                   *)
  match changed with
  | U_Multi (_, _, _) -> ()
  | _ -> notify_change conf base changed action

(* ************************************************************************ *)
(*  [Fonc] record : config -> base -> base_changed -> string -> unit        *)

(* ************************************************************************ *)

(** [Description] : Suite à la mise à jour de la base, on réalise les
      traitements suivant :
        - mise à jour (si nécessaire) du fichier gwf pour le sosa_ref
        - mise à jour du fichier historique
        - appel du script notify_change
    [Args] :
      - conf : configuration de la base
      - base : base de donnée
      - changed : le type de modification (voir def.mli)
      - action : le code du type de modification
    [Retour] : Néant
    [Rem] : Non exporté en clair hors de ce module.                         *)
let record conf base changed action =
  (* Mise à jour du fichier gwf si le sosa_ref a changé. *)
  (match changed with
  | Def.U_Modify_person (_, p) -> Util.update_gwf_sosa conf base p
  | U_Merge_person (p1, _, p) ->
      Util.update_gwf_sosa conf base p1;
      (* On n'a pas besoin de faire un update sur "p2" *)
      (* parce qu'on le fait sur p dans tous les cas.  *)
      Util.update_gwf_sosa conf base p
  | U_Change_children_name (_, l) ->
      List.iter (fun (_, person) -> Util.update_gwf_sosa conf base person) l
  | _ -> ());
  (* Mise à jour du fichier historique et appel de notify_change. *)
  gen_record conf base changed action

(* ************************************************************************ *)
(*  [Fonc] notify : config -> base -> string -> unit                        *)

(* ************************************************************************ *)

(** [Description] : Appel explicite de notify_change suite à une modification
                    de masse de la base (typiquement, le dico des lieux).
                    On évite comme ça la création de 5000 processus.
    [Args] :
      - conf : configuration de la base
      - base : base de donnée
      - action : le code du type de modification
    [Retour] : Néant
    [Rem] : Non exporté en clair hors de ce module.                         *)
let notify conf base action =
  let empty_person = Gwdb.empty_person base Gwdb.dummy_iper in
  let empty_person = Gwdb.gen_person_of_person empty_person in
  notify_change conf base (U_Multi (empty_person, empty_person, false)) action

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

let filter_map_history ~conf ~skip ~n ~filter ~f =
  match Secure.open_in_bin (file_name conf) with
  | exception Sys_error _ -> []
  | ic ->
      let rbuf = ref (Bytes.create 0) in
      let rpos = ref 0 in
      let pos = in_channel_length ic in
      let rec loop skip' n' pos res =
        if n' = n then res
        else
          match Mutil.rev_input_line ic pos (rbuf, rpos) with
          | line, fpos -> (
              match line_fields line with
              | None -> loop skip' n' fpos res
              | Some (time, user, action, keyo)
                when not (filter ~time ~user ~action ~keyo) ->
                  loop skip' n' fpos res
              | Some _ when skip' < skip -> loop (succ skip') n' fpos res
              | Some (time, user, action, keyo) ->
                  loop skip' (succ n') fpos (f ~time ~user ~action ~keyo :: res)
              )
          | exception End_of_file -> res
      in
      let res = List.rev (loop 0 0 pos []) in
      close_in ic;
      res

let total_entries ~conf ~filter =
  match Secure.open_in_bin (file_name conf) with
  | exception Sys_error _ -> 0
  | ic ->
      let rec loop n =
        match line_fields @@ input_line ic with
        | Some (time, user, action, keyo) when filter ~time ~user ~action ~keyo
          ->
            loop (succ n)
        | Some _ | None -> loop n
        | exception End_of_file -> n
      in
      let res = loop 0 in
      close_in ic;
      res
