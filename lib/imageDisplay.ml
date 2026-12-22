(* $Id: image.ml,v 5.8 2009-03-11 09:22:39 ddr Exp $ *)
(* Copyright (c) 1998-2007 INRIA *)

open Config

let src = Logs.Src.create ~doc:"ImageDisplay" "IMG "

module Log = (val Logs.src_log src : Logs.LOG)
module Driver = Geneweb_db.Driver
module Code = Geneweb_http.Code

(* ************************************************************************** *)
(*  [Fonc] content : string -> int -> string -> unit                          *)
(* ************************************************************************** *)

(** [Description] : Envoie les en-têtes de contenu et de cache pour un fichier
    image, pdf ou html sur le flux HTTP sortant de Wserver. [Args] :
    - ct : le content_type MIME du fichier, par exemple "image/png",
      "image/jpeg" ou "application/pdf"
    - len : la taille en octet du fichier
    - fname : le nom du fichier [Retour] : aucun [Rem] : Ne pas utiliser en
      dehors de ce module. *)
let content conf ~inline ct len fname =
  Output.status conf Code.OK;
  Output.header conf "Content-type: %s" ct;
  Output.header conf "Content-length: %d" len;
  if inline then
    Output.header conf "Content-disposition: inline; filename=%s"
      (Filename.basename fname)
  else
    Output.header conf {|Content-disposition: attachment; filename="%s"|}
      (Filename.basename fname);
  (* TODO: Utiliser un cache public pour les images non personelles. *)
  Output.header conf "Cache-control: private, max-age=%d" (60 * 60 * 24 * 365);
  Output.header conf "Connection: close";
  Output.flush conf

let allowed_extensions =
  [
    (".png", "image/png", true);
    (".jpg", "image/jpeg", true);
    (".jpeg", "image/jpeg", true);
    (".pjpeg", "image/jpeg", true);
    (".gif", "image/gif", true);
    (".pdf", "application/pdf", true);
    (".htm", "text/html", true);
    (".html", "text/html", true);
    ( ".docx",
      "application/vnd.openxmlformats-officedocument.wordprocessingml.document",
      false );
    (".odt", "application/vnd.oasis.opendocument.text", false);
    (".txt", "text/plain; charset=utf-8", false);
  ]

let error fmt = Format.kasprintf (fun s -> Error s) fmt

let print_image_file conf fname =
  let res =
    List.find_opt
      (fun (suff, _ctype, _inline) ->
        Filename.check_suffix fname suff
        || Filename.check_suffix fname (String.uppercase_ascii suff))
      allowed_extensions
  in
  match res with
  | None -> error "cannot find MIME type from extension of file %s" fname
  | Some (_suff, ctype, inline) -> (
      try
        Secure.with_open_in_bin fname @@ fun ic ->
        let buf = Bytes.create 1024 in
        let len = in_channel_length ic in
        content conf ~inline ctype len fname;
        let rec loop len =
          if len = 0 then ()
          else
            let olen = min (Bytes.length buf) len in
            really_input ic buf 0 olen;
            Output.print_sstring conf (Bytes.sub_string buf 0 olen);
            loop (len - olen)
        in
        loop len;
        Ok ()
      with Sys_error e -> error "cannot print image file %s: %s" fname e)

let print_folder_images_json conf folder =
  let files =
    match Option.bind folder Image.safe_subpath with
    | Some segments ->
        let dir =
          List.fold_left Filename.concat (Layout.albums conf.layout) segments
        in
        let f = String.concat "/" segments in
        List.filter_map
          (fun (file : MediaDir.file) ->
            let ext = String.lowercase_ascii (Filename.extension file.name) in
            if Array.mem ext Image.ext_list_1 then
              Some (String.concat "/" [ "albums"; f; file.name ])
            else None)
          (MediaDir.read dir).files
    | None -> []
  in
  let json =
    Yojson.Basic.to_string (`List (List.map (fun s -> `String s) files))
  in
  Output.status conf Code.OK;
  Output.header conf "Content-type: application/json; charset=utf-8";
  Output.header conf "Connection: close";
  Output.print_sstring conf json;
  Output.flush conf

let print_album_image conf =
  match Util.p_getenv conf.env "s" with
  | Some f when f <> "" ->
      let fname =
        if f.[0] = '/' then String.sub f 1 (String.length f - 1) else f
      in
      if Mutil.contains fname ".." || String.contains fname '\\' then
        Hutil.incorrect_request conf
      else
        let fname = Filename.concat (Layout.albums conf.layout) fname in
        if Image.is_not_private_img conf fname then
          Result.fold ~ok:ignore
            ~error:(fun _ -> Hutil.incorrect_request conf)
            (print_image_file conf fname)
        else Hutil.incorrect_request conf
  | _ -> Hutil.incorrect_request conf

(* ************************************************************************** *)
(*  [Fonc] print_portrait : Config.config -> Geneweb_db.Driver.base -> Geneweb_db.Driver.person -> unit *)
(* ************************************************************************** *)

(** [Description] : Affiche l'image d'une personne en réponse HTTP. [Args] :
    - conf : configuration de la requête
    - base : base de donnée sélectionnée
    - p : personne dans la base dont il faut afficher l'image [Retour] : aucun
      [Rem] : Ne pas utiliser en dehors de ce module. *)
let print_portrait conf base p =
  match Image.get_portrait conf base p with
  | Some (`Path path) ->
      Result.fold ~ok:ignore
        ~error:(fun e ->
          Log.err (fun k -> k "%s" e);
          Hutil.incorrect_request conf
            ~comment:"print_image_file failed (portrait)")
        (print_image_file conf path)
  | Some (`Url url) ->
      Util.html conf;
      Output.print_sstring conf "<head><title>";
      Output.print_sstring conf (Util.transl_nth conf "image/images" 0);
      Output.print_sstring conf "</title></head><body>";
      Output.print_sstring conf
        (Printf.sprintf {|<img src="%s">|} (Util.escape_html url :> string));
      Output.print_sstring conf "</body></html>"
  | None -> Hutil.incorrect_request conf

(* ********************************************************************************* *)
(*  [Fonc] print_blason : Config.config -> Gwdb.base -> Gwdb.person -> unit *)
(* ********************************************************************************* *)

(** [Description] : Affiche l'image de la famille d'une personne en réponse
    HTTP. [Args] :
    - conf : configuration de la requête
    - base : base de donnée sélectionnée
    - p : personne dans la base dont il faut afficher l'image de la famille
      [Retour] : aucun [Rem] : Ne pas utiliser en dehors de ce module. *)
let print_blason_aux conf base p =
  match Image.get_blason conf base p false with
  | Some (`Path path) ->
      Result.fold ~ok:ignore
        ~error:(fun e ->
          Log.err (fun k -> k "%s" e);
          Hutil.incorrect_request conf)
        (print_image_file conf path)
  | Some (`Url url) ->
      Util.html conf;
      Output.print_sstring conf "<head><title>";
      Output.print_sstring conf (Util.transl_nth conf "image/images" 0);
      Output.print_sstring conf "</title></head><body>";
      Output.print_sstring conf
        (Printf.sprintf {|<img src="%s">|} (Util.escape_html url :> string));
      Output.print_sstring conf "</body></html>"
  | None -> Hutil.incorrect_request conf

(* [None] if [dir] is not a key [first_name.occ.surname], [Some None] if no
   person has this key. *)
let person_of_dir base dir =
  let len = String.length dir in
  let name i j =
    String.map (fun c -> if c = '_' then ' ' else c) (String.sub dir i (j - i))
  in
  let rec digits i =
    if i < len && dir.[i] >= '0' && dir.[i] <= '9' then digits (i + 1) else i
  in
  let rec loop i =
    match String.index_from_opt dir i '.' with
    | Some i ->
        let j = digits (i + 1) in
        if j > i + 1 && j < len && dir.[j] = '.' then
          Some
            (Option.bind
               (int_of_string_opt (String.sub dir (i + 1) (j - i - 1)))
               (Driver.person_of_key base (name 0 i) (name (j + 1) len)))
        else loop (i + 1)
    | None -> None
  in
  Option.map (Option.map (Driver.poi base)) (loop 0)

let path_components f =
  String.map (fun c -> if c = '\\' then '/' else c) f
  |> String.split_on_char '/'
  |> List.filter (fun s -> s <> "" && s <> Filename.current_dir_name)

let has_access_to_file conf base f =
  Image.is_not_private_img conf f
  &&
  match path_components f with
  | dir :: _ :: _ -> (
      match person_of_dir base dir with
      | Some (Some p) -> Image.has_access_to_carrousel conf base p
      | Some None -> conf.wizard || conf.friend
      | None -> true)
  | [ _ ] | [] -> true

let has_access_to_source conf base f =
  match path_components f with
  | dir :: (_ :: _ as l) when String.lowercase_ascii dir = "images" ->
      has_access_to_file conf base (String.concat "/" l)
  | _ -> Image.is_not_private_img conf f

let print_source conf base f =
  if has_access_to_file conf base f then
    Result.fold ~ok:ignore
      ~error:(fun e ->
        Log.err (fun k -> k "%s" e);
        Hutil.incorrect_request conf)
      (print_image_file conf (Filename.concat (Layout.images conf.layout) f))
  else Hutil.incorrect_request conf

let print conf base =
  match Util.p_getenv conf.env "s" with
  | Some f -> print_source conf base f
  | None -> (
      match Util.find_person_in_env conf base "" with
      | Some p -> print_portrait conf base p
      | None -> Hutil.incorrect_request conf)

let print_blason conf base =
  match Util.p_getenv conf.env "s" with
  | Some f -> print_source conf base f
  | None -> (
      match Util.find_person_in_env conf base "" with
      | Some p -> print_blason_aux conf base p
      | None -> Hutil.incorrect_request conf)

let print_html conf =
  let ext =
    match Util.p_getenv conf.env "s" with
    | Some f -> Filename.extension f
    | _ -> ""
  in
  match ext with
  | ".htm" | ".html" | ".pdf" ->
      let title _ = Output.print_sstring conf "Error" in
      Hutil.header conf title;
      Output.print_sstring conf
        "<body><ul><li>DOCH not available for html and pdf.";
      Hutil.trailer conf
  | _ ->
      Util.html conf;
      Output.print_sstring conf "<head><title>";
      Output.print_sstring conf (Util.transl_nth conf "image/images" 0);
      Output.print_sstring conf "</title></head><body><img src=\"";
      Output.print_string conf (Util.commd conf);
      Mutil.list_iter_first
        (fun first (k, v) ->
          let v = if k = "m" then Adef.encoded "IM" else v in
          if not first then Output.print_sstring conf "&";
          Output.print_sstring conf k;
          Output.print_sstring conf "=";
          Output.print_string conf v)
        conf.env;
      Output.print_sstring conf "\"></body></html>"
