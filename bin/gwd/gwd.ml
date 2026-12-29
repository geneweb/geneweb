(* Copyright (c) 1998-2007 INRIA *)

open Geneweb
open Config
open Def
open Util
open Gwd_lib
module StrSet = Mutil.StrSet
module Driver = Geneweb_db.Driver
module Gutil = Geneweb_db.Gutil
module Dirs = Geneweb_dirs
module Registration = Geneweb_register.Registration
module Server = Geneweb_http.Server
module Connection = Geneweb_http.Connection
module Code = Geneweb_http.Code
module Header = Geneweb_http.Header
module Compat = Geneweb_compat
open Cmd_legacy

let src = Logs.Src.create ~doc:"Gwd" "GWD "

module Log = (val Logs.src_log src : Logs.LOG)

let pp_exception ~predictable_mode ppf (exn, bt) =
  let pp_header ppf () =
    if predictable_mode then Fmt.pf ppf "Uncaught exception: "
    else Fmt.pf ppf "Uncaught exception in process %d:" (Unix.getpid ())
  in
  let pp_header = Fmt.(styled (`Fg `Red) pp_header) in
  let exn = Printexc.to_string exn in
  let bt = Printexc.raw_backtrace_to_string bt in
  Fmt.pf ppf "%a@ %s@ %a" pp_header () exn Fmt.lines bt

let timestamp = Logs.Tag.(empty |> add Server.timestamp_tag ())
let gzip_min_size = 1024

let client_accepts_encoding request encoding =
  let accept =
    String.lowercase_ascii
      (Header.extract_param "accept-encoding: " '\n' request)
  in
  if not (Mutil.contains accept encoding) then false
  else
    let dominated_by_zero part =
      let dominated s =
        Mutil.contains s "q=0" && not (Mutil.contains s "q=0.")
      in
      let p = String.trim part in
      Mutil.contains p encoding
      && dominated (String.concat "" (String.split_on_char ' ' p))
    in
    not (List.exists dominated_by_zero (String.split_on_char ',' accept))

let make_gzip_output_conf ~cgi ~level conn request =
  if not (client_accepts_encoding request "gzip") then None
  else
    let body_buf = Buffer.create 65536 in
    let headers_buf = Buffer.create 1024 in
    let status_ref = ref Code.OK in
    let flushed = ref false in
    let is_compressible = ref false in
    Some
      {
        status = (fun st -> status_ref := st);
        header =
          (fun s ->
            if not !is_compressible then begin
              let s_lc = String.lowercase_ascii s in
              if
                String.length s_lc >= 13
                && String.sub s_lc 0 13 = "content-type:"
              then
                is_compressible :=
                  Mutil.contains s_lc "text/html"
                  || Mutil.contains s_lc "application/json"
            end;
            Buffer.add_string headers_buf s;
            Buffer.add_string headers_buf "\r\n");
        body = Buffer.add_string body_buf;
        flush =
          (fun () ->
            if !flushed then ()
            else begin
              flushed := true;
              let body = Buffer.contents body_buf in
              let body_len = String.length body in
              let final_body, is_gzipped =
                if !is_compressible && body_len > gzip_min_size then
                  try
                    let compressed = My_gzip.gzip_string ~level body in
                    if String.length compressed < body_len then
                      (compressed, true)
                    else (body, false)
                  with _ -> (body, false)
                else (body, false)
              in
              let oc = Connection.woc conn in
              let status_line = Code.to_string !status_ref in
              if not cgi then Printf.fprintf oc "HTTP/1.1 %s\r\n" status_line
              else Printf.fprintf oc "Status: %s\r\n" status_line;
              if is_gzipped then begin
                output_string oc "Content-Encoding: gzip\r\n";
                output_string oc "Vary: Accept-Encoding\r\n"
              end;
              Printf.fprintf oc "Content-Length: %d\r\n"
                (String.length final_body);
              List.iter
                (fun h -> Printf.fprintf oc "%s\r\n" h)
                (Connection.take_deferred_headers conn);
              let headers = Buffer.contents headers_buf in
              output_string oc headers;
              output_string oc "\r\n";
              output_string oc final_body;
              flush oc;
              Buffer.clear body_buf;
              Buffer.clear headers_buf
            end);
      }

let output_conf conn =
  {
    status = Connection.http conn;
    header = Connection.header conn;
    body = Connection.print_string conn;
    flush = (fun () -> Connection.wflush conn);
  }

let ( // ) = Filename.concat
let printer_conf conn = { Config.empty with output_conf = output_conf conn }
let green_color = "#2f6400"

let is_multipart_form =
  let s = "multipart/form-data" in
  fun content_type ->
    let rec loop i =
      if i >= String.length content_type then false
      else if i >= String.length s then true
      else if content_type.[i] = Char.lowercase_ascii s.[i] then loop (i + 1)
      else false
    in
    loop 0

let extract_boundary content_type =
  List.assoc "boundary" (Util.create_env content_type)

type auth_report = {
  ar_ok : bool;
  ar_command : string;
  ar_passwd : string;
  ar_scheme : auth_scheme_kind;
  ar_user : string;
  ar_name : string;
  ar_wizard : bool;
  ar_friend : bool;
  ar_uauth : string; (* the credentials of a login failure *)
  ar_can_stale : bool;
}

let split_username username =
  let l1 = String.split_on_char '|' username in
  match List.length l1 with
  | 1 -> (username, "")
  | 2 -> (List.nth l1 0, List.nth l1 1)
  | _ ->
      Log.err (fun k -> k "Bad .auth key or sosa encoding");
      (username, "")

let log_passwd_failed ar tm from request bname =
  let referer = Header.extract_param "referer: " '\n' request in
  let user_agent = Header.extract_param "user-agent: " '\n' request in
  let tm = Unix.localtime tm in
  Log.info (fun k ->
      k "%s (%d) %s_%s => failed (%s)"
        (Mutil.sprintf_date tm :> string)
        (Unix.getpid ()) bname ar.ar_passwd ar.ar_user);
  if !trace_failed_passwd then
    Log.info (fun k -> k ~tags:timestamp " (%s)" (String.escaped ar.ar_uauth));
  Log.info (fun k -> k "\n  From: %s\n  Agent: %s" from user_agent);
  if referer <> "" then Log.info (fun k -> k "  Referer: %s" referer)

let copy_file conf fname =
  match Util.open_etc_file conf fname with
  | Some (ic, _fname) ->
      (try
         while true do
           let c = input_char ic in
           Output.printf conf "%c" c
         done
       with _ -> ());
      close_in ic;
      true
  | None -> false

let http conf status =
  Output.status conf status;
  Output.header conf "Content-type: text/html; charset=iso-8859-1";
  Output.header conf "Connection: close"

let robots_txt conf =
  Log.info (fun k -> k "Robot request");
  Output.status conf Code.OK;
  Output.header conf "Content-type: text/plain";
  Output.header conf "Connection: close";
  if copy_file conf "robots" then ()
  else (
    Output.print_sstring conf "User-Agent: *\n";
    Output.print_sstring conf "Disallow: /\n")

let refuse_log conf from =
  Log.info (fun k -> k "Excluded: %s" from);
  http conf Code.Forbidden;
  Output.print_sstring conf
    "Your access has been disconnected by administrator.\n";
  let _ = (copy_file conf "refuse" : bool) in
  ()

let only_log conf from =
  Log.info (fun k -> k "Connection refused from %s" from);
  http conf Code.OK;
  Output.print_sstring conf
    {|<!DOCTYPE html>
<html><head><meta charset="utf-8"><title>Invalid access</title></head>
<body><h1>Invalid access</h1></body></html>|}

let bad_forwarded_log conf peer client =
  Log.warn (fun k ->
      k "Rejected: invalid X-Forwarded-For client %S from proxy %s" client peer);
  http conf Code.Bad_Request;
  Output.print_sstring conf
    {|<!DOCTYPE html>
<html><head><meta charset="utf-8"><title>Bad request</title></head>
<body><h1>Bad request</h1></body></html>|}

let refuse_auth conf from auth auth_type =
  Log.info (fun k ->
      k ~tags:timestamp
        "Access failed --- From: %s --- Basic realm: %s --- Response: %s" from
        auth_type auth);
  Util.unauthorized conf auth_type

let index_from s o c =
  match String.index_from_opt s o c with Some i -> i | None -> String.length s

let index s c = index_from s 0 c

let rec extract_assoc key = function
  | [] -> ("", [])
  | ((k, v) as kv) :: kvl ->
      if k = key then (Mutil.decode v, kvl)
      else
        let v, kvl = extract_assoc key kvl in
        (v, kv :: kvl)

(* in the cnt directory *)
let lexicon_fname = ref "lexicon.bin."

(* NB: Lexicon will be impacted by plugins even if the base
   does not activate this plugin in .gwf file. *)
let load_lexicon =
  let lexicon_cache = Hashtbl.create 0 in
  let generation = ref 0. in
  fun lang ->
    let g =
      try (Unix.stat (GWPARAM.adm_file "gwd.reload")).Unix.st_mtime
      with Unix.Unix_error _ -> 0.
    in
    if not (Float.equal g !generation) then (
      generation := g;
      Hashtbl.reset lexicon_cache);
    let process_lexicon ht fname =
      let fname =
        (* Search gw/lang/<fname>, then the installation-wide
           bases/lang/<fname> - deliberately NOT base- or
           template-specific: unlike templates/CSS/JS, a lexicon
           override is expected to apply uniformly across every base
           and template on the installation, and keeping it that way
           avoids needing a base/template-aware cache key here. *)
        let f = Util.search_in_assets (Filename.concat "lang" fname) in
        if Sys.file_exists f then f
        else
          let bf =
            Filename.concat (Secure.bases_dir ()) (Filename.concat "lang" fname)
          in
          if Sys.file_exists bf then bf else fname
      in
      if Sys.file_exists fname then
        Mutil.input_lexicon lang ht (fun () -> Secure.open_in fname)
      else Log.warn (fun k -> k "File %s unavailable\n" fname)
    in
    let fname = GWPARAM.adm_file (!lexicon_fname ^ lang) in
    match Hashtbl.find_opt lexicon_cache fname with
    | Some lex -> lex
    | None ->
        let lex =
          (* Workers are forked processes: the mtime of cnt/gwd.reload is a
             generation each of them compares, also mixed into the magic so
             that the first worker to see it rebuilds the marshalled file. *)
          Mutil.read_or_create_value ~wait:true
            ~magic:(Printf.sprintf "%s-%.6f" Mutil.random_magic !generation)
            fname (fun () ->
              let ht = Hashtbl.create 0 in
              process_lexicon ht "lexicon.txt";
              List.iter (process_lexicon ht) !lexicon_list;
              ht)
        in
        Hashtbl.add lexicon_cache fname lex;
        lex

let cache_lexicon () =
  List.iter (fun x -> ignore @@ load_lexicon x) !cache_langs

let add_lex_dir dir =
  Filesystem.walk_folder
    (fun e () ->
      match e with
      | Filesystem.File s -> lexicon_list := !lexicon_list @ [ s ]
      | _ -> ())
    dir ()

module MS = Map.Make (String)

let assets_of_plugin name =
  match Sites.Sites.plugins with
  | [] ->
      failwith
        "no plugin site found (DUNE_DIR_LOCATIONS unset or geneweb not \
         installed)"
  | dir :: _ -> dir // name // "assets"

let load_plugin Cmd.{ name } =
  Log.debug (fun k -> k "Loading plugin %s..." name);
  lexicon_fname := !lexicon_fname ^ name ^ ".";
  let lex_dir = assets_of_plugin name // "lex" in
  if Sys.file_exists lex_dir then add_lex_dir lex_dir;
  try Sites.Plugins.Plugins.load name
  with _ ->
    (* FIXME: We cannot print the exception as it contains a user-specific
       path. *)
    Log.err (fun k -> k "Cannot load the plugin %s" name);
    exit 1

let load_all_plugins () =
  Log.debug (fun k -> k "Loading all the plugins...");
  Sites.Plugins.Plugins.load_all ()

let load_plugins plugins =
  List.iter Secure.allow_dir Sites.Sites.plugins;
  match plugins with
  | Cmd.All -> load_all_plugins ()
  | List l -> List.iter load_plugin l

let alias_lang lang =
  if String.length lang < 2 then lang
  else
    let fname = Util.search_in_assets (Filename.concat "lang" "alias_lg.txt") in
    try
      Secure.with_open_in_text fname @@ fun ic ->
      let rec loop () =
        match input_line ic with
        | line -> (
            match String.index_opt line '=' with
            | Some i ->
                if lang = String.sub line 0 i then
                  String.sub line (i + 1) (String.length line - i - 1)
                else loop ()
            | None -> loop ())
        | exception End_of_file -> lang
      in
      loop ()
    with Sys_error _ -> lang

let log_redirect from request req =
  let lock_file = GWPARAM.adm_file "gwd.lck" in
  let on_exn exn bt =
    Log.info (fun k -> k "%a\n" Lock.pp_exception (exn, bt))
  in
  Lock.control ~on_exn ~wait:true ~lock_file @@ fun () ->
  let referer = Header.extract_param "referer: " '\n' request in
  Log.info (fun k ->
      k ~tags:timestamp "%s --- From: %s --- Referer: %s" req from referer)

let print_redirected conf from request new_addr =
  let req = Util.get_request_string conf in
  let link = Util.get_protocol conf ^ "://" ^ new_addr ^ req in
  let env = Templ.Env.(add "link" (Templ.Vstring (Mutil.encode link)) empty) in
  log_redirect from request req;
  try Templ.output_simple conf env "redirect"
  with _ ->
    let title _ = Output.print_sstring conf "Address changed" in
    Hutil.header conf title;
    Output.print_sstring conf "Use the following address:\n<p>\n";
    Output.printf conf "<ul><li><a href=\"%s\">%s</a></li></ul>" link link;
    Hutil.trailer conf

(* For the files holding secrets. The permissions of an existing file are kept
   when it is opened, hence the [chmod]. *)
let open_private_out fname =
  let oc =
    Secure.open_out_gen
      [ Open_wronly; Open_creat; Open_trunc; Open_text ]
      0o600 fname
  in
  (try Unix.chmod fname 0o600 with Unix.Unix_error _ -> ());
  oc

let nonce_private_key =
  Lazy.from_fun (fun () ->
      let fname = GWPARAM.adm_file "gwd_private.txt" in
      let k =
        try
          let ic = open_in fname in
          let s =
            let rec loop () =
              match input_line ic with
              | s when s = "" || s.[0] = '#' -> loop ()
              | s -> s
              | exception End_of_file -> ""
            in
            loop ()
          in
          close_in ic;
          s
        with Sys_error _ -> ""
      in
      if k = "" then (
        let k = Geneweb_oidc.Oidc.generate_token () in
        let oc = open_private_out fname in
        Printf.fprintf oc
          "# Gwd key for better password protection in communication.\n\
           # Changing it makes all users receive their login window again.\n\
           # Generated by program but can be modified by hand to any value.\n";
        Printf.fprintf oc "\n%s\n" k;
        close_out oc;
        k)
      else k)

(* A nonce is its creation time, signed. A browser gets a new one without asking
   the password again (stale=true). *)
let nonce_validity = 3600.

let digest_nonce tm =
  let t = Printf.sprintf "%.0f" tm in
  let key = Lazy.force nonce_private_key in
  t ^ "-" ^ Stdlib.Digest.(to_hex (string (t ^ ":" ^ key)))

let is_valid_nonce tm nonce =
  match String.split_on_char '-' nonce with
  | [ t; _ ] -> (
      match float_of_string_opt t with
      | Some t -> tm -. t < nonce_validity && digest_nonce t = nonce
      | None -> false)
  | _ -> false

let trace_auth base_env f =
  if List.mem_assoc "trace_auth" base_env then (
    let oc =
      open_out_gen
        [ Open_wronly; Open_append; Open_creat ]
        0o600 "trace_auth.txt"
    in
    f oc;
    close_out oc)

let unauth_server conn conf ar =
  let typ = if ar.ar_passwd = "w" then "Wizard" else "Friend" in
  Output.status conf Code.Unauthorized;
  if !digest_password then
    let nonce = digest_nonce conf.ctime in
    let _ =
      let tm = Unix.localtime (Unix.time ()) in
      trace_auth conf.base_env (fun oc ->
          Printf.fprintf oc
            "\n\
             401 unauthorized\n\
             - date: %s\n\
             - request:\n\
             %t- passwd: %s\n\
             - nonce: \"%s\"\n\
             - can_stale: %b\n"
            (Mutil.sprintf_date tm :> string)
            (fun oc ->
              List.iter (fun s -> Printf.fprintf oc "  * %s\n" s) conf.request)
            ar.ar_passwd nonce ar.ar_can_stale)
    in
    Output.header conf
      "WWW-Authenticate: Digest realm=\"%s %s\"%s%s,qop=\"auth\"" typ conf.bname
      (if nonce = "" then "" else Printf.sprintf ",nonce=\"%s\"" nonce)
      (if ar.ar_can_stale then ",stale=true" else "")
  else
    Output.header conf "WWW-Authenticate: Basic realm=\"%s %s\"" typ conf.bname;
  Notif.error
    ~title:(transl conf "NOTIF_TT access refused")
    (transl conf "NOTIF access refused");
  let bpath = GWPARAM.bpath conf.bname in
  try
    Request.w_base ~none:ignore
      (fun _ conf base -> SrcfileDisplay.print_welcome conf base)
      conn conf
      (if Sys.file_exists bpath then Some bpath else None)
  with Driver.Incompatible_format (file, found, expected) ->
    Request.print_incompatible_base conf (file, found, expected)

let gen_match_auth_file test_user_and_password auth_file bname =
  if auth_file = "" then None
  else
    let aul = read_gen_auth_file auth_file bname in
    let rec loop = function
      | au :: aul ->
          if test_user_and_password au then
            let s =
              try
                let i = String.index au.au_info ':' in
                String.sub au.au_info 0 i
              with Not_found -> au.au_info
            in
            let username =
              (* clean the / needed for sorting *)
              try
                let i = String.index s '/' in
                let len = String.length s in
                String.sub s 0 i ^ String.sub s (i + 1) (len - i - 1)
              with Not_found -> s
            in
            Some username
          else loop aul
      | [] -> None
    in
    loop aul

let basic_match_auth_file uauth bname =
  gen_match_auth_file (fun au -> au.au_user ^ ":" ^ au.au_passwd = uauth) bname

let digest_match_auth_file asch bname =
  gen_match_auth_file
    (fun au -> is_that_user_and_password asch au.au_user au.au_passwd)
    bname

let match_simple_passwd sauth uauth =
  match String.index_opt sauth ':' with
  | Some _ -> sauth = uauth
  | None -> (
      match String.index_opt uauth ':' with
      | Some i -> sauth = String.sub uauth (i + 1) (String.length uauth - i - 1)
      | None -> sauth = uauth)

let basic_match_auth passwd auth_file uauth bname =
  if passwd <> "" && match_simple_passwd passwd uauth then Some ""
  else basic_match_auth_file uauth auth_file bname

type access_type =
  | ATwizard of string * string
  | ATfriend of string * string
  | ATnormal
  | ATnone
  | ATset

let compatible_tokens check_from (addr1, base1_pw1) (addr2, base2_pw2) =
  ((not check_from) || addr1 = addr2) && base1_pw1 = base2_pw2

let get_actlog check_from utm from_addr base_password =
  let fname = GWPARAM.adm_file "actlog" in
  (if not (Sys.file_exists fname) then
     let oc = open_private_out fname in
     close_out oc);
  try
    let ic = Secure.open_in fname in
    let tmout = float_of_int !login_timeout in
    let rec loop changed r list =
      match input_line ic with
      | line ->
          let i = index line ' ' in
          let tm = float_of_string (String.sub line 0 i) in
          let islash = index_from line (i + 1) '/' in
          let ispace = index_from line (islash + 1) ' ' in
          let addr = String.sub line (i + 1) (islash - i - 1) in
          let db_pwd = String.sub line (islash + 1) (ispace - islash - 1) in
          let c = line.[ispace + 1] in
          let user =
            let k = ispace + 3 in
            if k >= String.length line then ""
            else String.sub line k (String.length line - k)
          in
          let len = String.length user in
          let user, username =
            match String.index_opt user ' ' with
            | Some i ->
                (String.sub user 0 i, String.sub user (i + 1) (len - i - 1))
            | None -> (user, "")
          in
          let list, r, changed =
            if utm -. tm >= tmout then (list, r, true)
            else if
              compatible_tokens check_from (addr, db_pwd)
                (from_addr, base_password)
            then
              let r =
                if c = 'w' then ATwizard (user, username)
                else ATfriend (user, username)
              in
              (((from_addr, db_pwd), (utm, c, user, username)) :: list, r, true)
            else (((addr, db_pwd), (tm, c, user, username)) :: list, r, changed)
          in
          loop changed r list
      | exception End_of_file ->
          close_in ic;
          let list =
            List.sort
              (fun (_, (t1, _, _, _)) (_, (t2, _, _, _)) -> compare t2 t1)
              list
          in
          (list, r, changed)
    in
    loop false ATnormal []
  with Sys_error e ->
    Log.warn (fun k -> k "Error opening (get) actlog: %s" e);
    ([], ATnormal, false)

let set_actlog list =
  let fname = GWPARAM.adm_file "actlog" in
  try
    let oc = open_private_out fname in
    List.iter
      (fun ((from, base_pw), (a, c, d, e)) ->
        Printf.fprintf oc "%.0f %s/%s %c%s%s\n" a from base_pw c
          (if d = "" then "" else " " ^ d)
          (if e = "" then "" else " " ^ e))
      list;
    close_out oc
  with Sys_error e -> Log.warn (fun k -> k "Error opening actlog: %s" e)

let get_token check_from utm from_addr base_password =
  let lock_file = GWPARAM.adm_file "gwd.lck" in
  (* FIXME: we silently ignore errors if we cannot lock the database. *)
  let on_exn _exn _bt = ATnormal in
  Lock.control ~on_exn ~wait:true ~lock_file @@ fun () ->
  let list, r, changed = get_actlog check_from utm from_addr base_password in
  if changed then set_actlog list;
  r

let mkpasswd () = String.sub (Geneweb_oidc.Oidc.generate_token ()) 0 32

let set_token utm from_addr bname acc user username =
  let lock_file = GWPARAM.adm_file "gwd.lck" in
  (* FIXME: we silently ignore errors if we cannot lock the database. *)
  let on_exn _exn _bt = "" in
  Lock.control ~on_exn ~wait:true ~lock_file @@ fun () ->
  let list, _, _ = get_actlog false utm "" "" in
  let x, xx =
    let base = bname ^ "_" in
    let rec loop ntimes =
      if ntimes = 0 then failwith "set_token"
      else
        let x = mkpasswd () in
        let xx = base ^ x in
        if
          List.exists
            (fun (tok, _) -> compatible_tokens false tok (from_addr, xx))
            list
        then loop (ntimes - 1)
        else (x, xx)
    in
    loop 50
  in
  let list = ((from_addr, xx), (utm, acc, user, username)) :: list in
  set_actlog list;
  x

let http_preferred_language languages request =
  let v = Header.extract_param "accept-language: " '\n' request in
  if v = "" then ""
  else
    let s = String.lowercase_ascii v in
    let list =
      let rec loop list i len =
        if i = String.length s then List.rev (Buff.get len :: list)
        else if s.[i] = ',' then loop (Buff.get len :: list) (i + 1) 0
        else loop list (i + 1) (Buff.store len s.[i])
      in
      loop [] 0 0
    in
    let without_weight s =
      match String.index_opt s ';' with
      | Some i -> String.trim (String.sub s 0 i)
      | None -> String.trim s
    in
    let list = List.map without_weight list in
    let rec loop = function
      | lang :: list ->
          if List.mem lang languages then lang
          else if String.length lang = 5 then
            let blang = String.sub lang 0 2 in
            if List.mem blang languages then blang else loop list
          else loop list
      | [] -> ""
    in
    loop list

let allowed_denied_titles key base_env () =
  try
    let fname = List.assoc key base_env in
    if fname = "" then []
    else
      let ic = Secure.open_in (Filename.concat (Secure.bases_dir ()) fname) in
      let rec loop set =
        let line, eof =
          try (input_line ic, false) with End_of_file -> ("", true)
        in
        let set =
          if line = "" || line.[0] = ' ' || line.[0] = '#' then set
          else
            let line =
              match String.index_opt line '/' with
              | Some i ->
                  let len = String.length line in
                  let tit = String.sub line 0 i in
                  let pla = String.sub line (i + 1) (len - i - 1) in
                  (if tit = "*" then tit else Name.lower tit)
                  ^ "/"
                  ^ if pla = "*" then pla else Name.lower pla
              | None -> Name.lower line
            in
            StrSet.add line set
        in
        if eof then (
          close_in ic;
          StrSet.elements set)
        else loop set
      in
      loop StrSet.empty
  with Not_found | Sys_error _ -> []

let allowed_titles = allowed_denied_titles "allowed_titles_file"
let denied_titles = allowed_denied_titles "denied_titles_file"

let parse_digest s =
  let rec parse_main (strm__ : _ Stream.t) =
    match try Some (ident strm__) with Stream.Failure -> None with
    | Some s ->
        let _ =
          try spaces strm__ with Stream.Failure -> raise (Stream.Error "")
        in
        let kvl =
          try key_eq_val_list strm__
          with Stream.Failure -> raise (Stream.Error "")
        in
        if s = "Digest" then kvl else []
    | _ -> []
  and ident (strm__ : _ Stream.t) =
    match Stream.peek strm__ with
    | Some (('A' .. 'Z' | 'a' .. 'z') as c) ->
        Stream.junk strm__;
        let len =
          try ident_kont (Buff.store 0 c) strm__
          with Stream.Failure -> raise (Stream.Error "")
        in
        Buff.get len
    | _ -> raise Stream.Failure
  and ident_kont len (strm__ : _ Stream.t) =
    match Stream.peek strm__ with
    | Some (('A' .. 'Z' | 'a' .. 'z') as c) ->
        Stream.junk strm__;
        ident_kont (Buff.store len c) strm__
    | _ -> len
  and spaces (strm__ : _ Stream.t) =
    match Stream.peek strm__ with
    | Some ' ' -> (
        Stream.junk strm__;
        try spaces strm__ with Stream.Failure -> raise (Stream.Error ""))
    | _ -> ()
  and key_eq_val_list (strm__ : _ Stream.t) =
    match try Some (key_eq_val strm__) with Stream.Failure -> None with
    | Some kv ->
        let kvl =
          try key_eq_val_list_kont strm__
          with Stream.Failure -> raise (Stream.Error "")
        in
        kv :: kvl
    | _ -> []
  and key_eq_val_list_kont (strm__ : _ Stream.t) =
    match Stream.peek strm__ with
    | Some ',' ->
        Stream.junk strm__;
        let _ =
          try spaces strm__ with Stream.Failure -> raise (Stream.Error "")
        in
        let kv =
          try key_eq_val strm__ with Stream.Failure -> raise (Stream.Error "")
        in
        let kvl =
          try key_eq_val_list_kont strm__
          with Stream.Failure -> raise (Stream.Error "")
        in
        kv :: kvl
    | _ -> []
  and key_eq_val (strm__ : _ Stream.t) =
    let k = ident strm__ in
    match Stream.peek strm__ with
    | Some '=' ->
        Stream.junk strm__;
        let v =
          try val_or_str strm__ with Stream.Failure -> raise (Stream.Error "")
        in
        (k, v)
    | _ -> raise (Stream.Error "")
  and val_or_str (strm__ : _ Stream.t) =
    match Stream.peek strm__ with
    | Some '"' ->
        Stream.junk strm__;
        let v =
          try string 0 strm__ with Stream.Failure -> raise (Stream.Error "")
        in
        let _ =
          try spaces strm__ with Stream.Failure -> raise (Stream.Error "")
        in
        v
    | _ ->
        let v = any_val 0 strm__ in
        let _ =
          try spaces strm__ with Stream.Failure -> raise (Stream.Error "")
        in
        v
  and string len (strm__ : _ Stream.t) =
    match Stream.peek strm__ with
    | Some '"' ->
        Stream.junk strm__;
        Buff.get len
    | Some c ->
        Stream.junk strm__;
        string (Buff.store len c) strm__
    | _ -> raise Stream.Failure
  and any_val len (strm__ : _ Stream.t) =
    match Stream.peek strm__ with
    | Some (('a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-') as c) ->
        Stream.junk strm__;
        any_val (Buff.store len c) strm__
    | _ -> Buff.get len
  in
  parse_main (Stream.of_string s)

let basic_credentials request =
  let prefix = "Basic " in
  match Header.extract_param "authorization: " '\r' request with
  | "" -> Error "(authorization not provided)"
  | auth when not (String.starts_with ~prefix auth) ->
      Error "(unsupported authorization scheme)"
  | auth -> (
      let i = String.length prefix in
      match Base64.decode (String.sub auth i (String.length auth - i)) with
      | Ok "" -> Error "(empty Basic credentials)"
      | Ok s -> Ok s
      | Error (`Msg e) -> Error ("(invalid Basic credentials: " ^ e ^ ")"))

(* Everybody is a wizard on such a base. *)
let without_wizard_passwd base_env =
  let is_empty key default =
    Option.value ~default (List.assoc_opt key base_env) = ""
  in
  (not (Gwd_oidc.enabled base_env))
  && is_empty "wizard_passwd" (Option.value ~default:"" !wizard_passwd)
  && is_empty "wizard_passwd_file" ""

let basic_authorization ~cgi from_addr request base_env passwd access_type utm
    bname command =
  let wizard_passwd =
    try List.assoc "wizard_passwd" base_env
    with Not_found -> Option.value ~default:"" !wizard_passwd
  in
  let wizard_passwd_file =
    try List.assoc "wizard_passwd_file" base_env with Not_found -> ""
  in
  let friend_passwd =
    try List.assoc "friend_passwd" base_env
    with Not_found -> Option.value ~default:"" !friend_passwd
  in
  let friend_passwd_file =
    try List.assoc "friend_passwd_file" base_env with Not_found -> ""
  in
  let passwd1 =
    match basic_credentials request with Ok s -> s | Error _ -> ""
  in
  let uauth = if passwd = "w" || passwd = "f" then passwd1 else passwd in
  let auto = Header.extract_param "gw-connection-type: " '\r' request in
  let uauth = if auto = "auto" then passwd1 else uauth in
  let uauth =
    if uauth <> "" && LoginGuard.blocked utm from_addr then "" else uauth
  in
  let oidc_configured = Gwd_oidc.enabled base_env in
  let ok, wizard, friend, username =
    if (not cgi) && (passwd = "w" || passwd = "f") then
      if passwd = "w" then
        if without_wizard_passwd base_env then
          (true, true, friend_passwd = "", "")
        else
          match
            basic_match_auth wizard_passwd wizard_passwd_file uauth bname
          with
          | Some username -> (true, true, false, username)
          | None -> (false, false, false, "")
      else if passwd = "f" then
        if
          (not oidc_configured) && friend_passwd = "" && friend_passwd_file = ""
        then (true, false, true, "")
        else
          match
            basic_match_auth friend_passwd friend_passwd_file uauth bname
          with
          | Some username -> (true, false, true, username)
          | None -> (false, false, false, "")
      else assert false
    else if without_wizard_passwd base_env then
      (true, true, friend_passwd = "", "")
    else
      match basic_match_auth wizard_passwd wizard_passwd_file uauth bname with
      | Some username -> (true, true, false, username)
      | _ -> (
          if
            (not oidc_configured) && friend_passwd = ""
            && friend_passwd_file = ""
          then (true, false, true, "")
          else
            match
              basic_match_auth friend_passwd friend_passwd_file uauth bname
            with
            | Some username -> (true, false, true, username)
            | None -> (true, false, false, ""))
  in
  let failed =
    let open_to_friends =
      (not oidc_configured) && friend_passwd = "" && friend_passwd_file = ""
    in
    uauth <> "" && (not wizard)
    && ((not friend) || (open_to_friends && passwd <> "f"))
  in
  let user =
    match String.index_opt uauth ':' with
    | Some i ->
        let s = String.sub uauth 0 i in
        if s = wizard_passwd || s = friend_passwd then "" else s
    | None -> ""
  in
  let command, passwd =
    if access_type = ATset then
      if wizard then
        let pwd_id = set_token utm from_addr bname 'w' user username in
        if cgi then (command, pwd_id) else (bname ^ "_" ^ pwd_id, "")
      else if friend then
        let pwd_id = set_token utm from_addr bname 'f' user username in
        if cgi then (command, pwd_id) else (bname ^ "_" ^ pwd_id, "")
      else if cgi then (command, "")
      else (bname, "")
    else if cgi then (command, passwd)
    else if passwd = "" then
      if auto = "auto" then
        let suffix = if wizard then "_w" else if friend then "_f" else "" in
        (bname ^ suffix, passwd)
      else (bname, "")
    else (bname ^ "_" ^ passwd, passwd)
  in
  let auth_scheme =
    if (not wizard) && not friend then NoAuth
    else
      let realm = if wizard then "Wizard " ^ bname else "Friend " ^ bname in
      let u, p =
        match String.index_opt passwd1 ':' with
        | Some i ->
            let u = String.sub passwd1 0 i in
            let p =
              String.sub passwd1 (i + 1) (String.length passwd1 - i - 1)
            in
            (u, p)
        | None -> ("", passwd)
      in
      HttpAuth (Basic { bs_realm = realm; bs_user = u; bs_pass = p })
  in
  {
    ar_ok = ok;
    ar_command = command;
    ar_passwd = passwd;
    ar_scheme = auth_scheme;
    ar_user = user;
    ar_name = username;
    ar_wizard = wizard;
    ar_friend = friend;
    ar_uauth = (if failed then uauth else "");
    ar_can_stale = false;
  }

let bad_nonce_report command passwd_char =
  {
    ar_ok = false;
    ar_command = command;
    ar_passwd = passwd_char;
    ar_scheme = NoAuth;
    ar_user = "";
    ar_name = "";
    ar_wizard = false;
    ar_friend = false;
    ar_uauth = "";
    ar_can_stale = true;
  }

let test_passwd ds valid_nonce command wf_passwd wf_passwd_file passwd_char wiz
    bname =
  let asch = HttpAuth (Digest ds) in
  let digest_match_simple_passwd () =
    if wf_passwd = "" then false
    else
      let user, pass =
        match String.index_opt wf_passwd ':' with
        | Some i ->
            ( String.sub wf_passwd 0 i,
              String.sub wf_passwd (i + 1) (String.length wf_passwd - i - 1) )
        | None -> ("", wf_passwd)
      in
      (user = "" || user = ds.ds_username)
      && is_that_user_and_password asch ds.ds_username pass
  in
  if digest_match_simple_passwd () then
    if not valid_nonce then bad_nonce_report command passwd_char
    else
      {
        ar_ok = true;
        ar_command = command ^ "_" ^ passwd_char;
        ar_passwd = passwd_char;
        ar_scheme = asch;
        ar_user = ds.ds_username;
        ar_name = "";
        ar_wizard = wiz;
        ar_friend = not wiz;
        ar_uauth = "";
        ar_can_stale = false;
      }
  else
    match digest_match_auth_file asch wf_passwd_file bname with
    | Some username ->
        if not valid_nonce then bad_nonce_report command passwd_char
        else
          {
            ar_ok = true;
            ar_command = command ^ "_" ^ passwd_char;
            ar_passwd = passwd_char;
            ar_scheme = asch;
            ar_user = ds.ds_username;
            ar_name = username;
            ar_wizard = wiz;
            ar_friend = not wiz;
            ar_uauth = "";
            ar_can_stale = false;
          }
    | None ->
        {
          ar_ok = false;
          ar_command = command;
          ar_passwd = passwd_char;
          ar_scheme = asch;
          ar_user = ds.ds_username;
          ar_name = "";
          ar_wizard = false;
          ar_friend = false;
          ar_uauth = "";
          ar_can_stale = false;
        }

let digest_authorization ~cgi from_addr request base_env passwd utm bname
    command =
  let wizard_passwd =
    try List.assoc "wizard_passwd" base_env
    with Not_found -> Option.value ~default:"" !wizard_passwd
  in
  let wizard_passwd_file =
    try List.assoc "wizard_passwd_file" base_env with Not_found -> ""
  in
  let friend_passwd =
    try List.assoc "friend_passwd" base_env
    with Not_found -> Option.value ~default:"" !friend_passwd
  in
  let friend_passwd_file =
    try List.assoc "friend_passwd_file" base_env with Not_found -> ""
  in
  let command = if cgi then command else bname in
  let oidc_configured = Gwd_oidc.enabled base_env in
  if without_wizard_passwd base_env then
    {
      ar_ok = true;
      ar_command = command;
      ar_passwd = "";
      ar_scheme = NoAuth;
      ar_user = "";
      ar_name = "";
      ar_wizard = true;
      ar_friend = friend_passwd = "";
      ar_uauth = "";
      ar_can_stale = false;
    }
  else if passwd = "w" || passwd = "f" then
    let auth =
      if LoginGuard.blocked utm from_addr then ""
      else Header.extract_param "authorization: " '\r' request
    in
    if String.starts_with ~prefix:"Digest " auth then
      let meth =
        match Header.extract_param "GET " ' ' request with
        | "" -> "POST"
        | _ -> "GET"
      in
      let _ =
        trace_auth base_env (fun oc ->
            Printf.fprintf oc "\nauth = \"%s\"\n" auth)
      in
      let digenv = parse_digest auth in
      let get_digenv s = try List.assoc s digenv with Not_found -> "" in
      let uri = get_digenv "uri" in
      (* the response is bound to an URI: it is of no use for another page. A
         proxy may add or remove the first directories. *)
      let same_uri =
        let requested = Header.extract_param (meth ^ " ") ' ' request in
        String.ends_with ~suffix:requested uri
        || String.ends_with ~suffix:uri requested
      in
      let ds =
        {
          ds_username = get_digenv "username";
          ds_realm = get_digenv "realm";
          ds_nonce = get_digenv "nonce";
          ds_meth = meth;
          ds_uri = uri;
          ds_qop = get_digenv "qop";
          ds_nc = get_digenv "nc";
          ds_cnonce = get_digenv "cnonce";
          ds_response = (if same_uri then get_digenv "response" else "");
        }
      in
      let valid_nonce = is_valid_nonce utm ds.ds_nonce in
      let _ =
        trace_auth base_env (fun oc ->
            Printf.fprintf oc
              "\n\
               answer\n\
               - date: %s\n\
               - request:\n\
               %t- passwd: %s\n\
               - nonce: \"%s\"\n\
               - meth: \"%s\"\n\
               - uri: \"%s\"\n"
              (Mutil.sprintf_date @@ Unix.localtime utm :> string)
              (fun oc ->
                List.iter (fun s -> Printf.fprintf oc "  * %s\n" s) request)
              passwd ds.ds_nonce ds.ds_meth ds.ds_uri)
      in
      if passwd = "w" then
        test_passwd ds valid_nonce command wizard_passwd wizard_passwd_file "w"
          true bname
      else if passwd = "f" then
        test_passwd ds valid_nonce command friend_passwd friend_passwd_file "f"
          false bname
      else failwith (Printf.sprintf "not impl (2) %s %s" auth meth)
    else
      {
        ar_ok = false;
        ar_command = command;
        ar_passwd = passwd;
        ar_scheme = NoAuth;
        ar_user = "";
        ar_name = "";
        ar_wizard = false;
        ar_friend = false;
        ar_uauth = "";
        ar_can_stale = false;
      }
  else
    let friend =
      (not oidc_configured) && friend_passwd = "" && friend_passwd_file = ""
    in
    {
      ar_ok = true;
      ar_command = command;
      ar_passwd = "";
      ar_scheme = NoAuth;
      ar_user = "";
      ar_name = "";
      ar_wizard = false;
      ar_friend = friend;
      ar_uauth = "";
      ar_can_stale = false;
    }

let authorization ~cgi from_addr request base_env passwd access_type utm bname
    command =
  match access_type with
  | ATwizard (user, username) ->
      let command, passwd =
        if cgi then (command, passwd)
        else if passwd = "" then (bname, "")
        else (bname ^ "_" ^ passwd, passwd)
      in
      let auth_scheme = TokenAuth { ts_user = user; ts_pass = passwd } in
      {
        ar_ok = true;
        ar_command = command;
        ar_passwd = passwd;
        ar_scheme = auth_scheme;
        ar_user = user;
        ar_name = username;
        ar_wizard = true;
        ar_friend = false;
        ar_uauth = "";
        ar_can_stale = false;
      }
  | ATfriend (user, username) ->
      let command, passwd =
        if cgi then (command, passwd)
        else if passwd = "" then (bname, "")
        else (bname ^ "_" ^ passwd, passwd)
      in
      let auth_scheme = TokenAuth { ts_user = user; ts_pass = passwd } in
      {
        ar_ok = true;
        ar_command = command;
        ar_passwd = passwd;
        ar_scheme = auth_scheme;
        ar_user = user;
        ar_name = username;
        ar_wizard = false;
        ar_friend = true;
        ar_uauth = "";
        ar_can_stale = false;
      }
  | ATnormal ->
      let command, passwd = if cgi then (command, "") else (bname, "") in
      {
        ar_ok = true;
        ar_command = command;
        ar_passwd = passwd;
        ar_scheme = NoAuth;
        ar_user = "";
        ar_name = "";
        ar_wizard = false;
        ar_friend = false;
        ar_uauth = "";
        ar_can_stale = false;
      }
  | ATnone | ATset ->
      if !digest_password then
        digest_authorization ~cgi from_addr request base_env passwd utm bname
          command
      else
        basic_authorization ~cgi from_addr request base_env passwd access_type
          utm bname command

let warning_multi_parents () =
  Log.warn (fun k ->
      k
        "The multi-parents feature is deprecated. Setting it up will no longer \
         have any effect.")

module SS = Set.Make (String)

module Gwf = struct
  type gwf_plugins = All | Allowed of SS.t

  let parse_plugins base_env =
    let l =
      match List.assoc_opt "plugins" base_env with
      | None -> []
      | Some list -> String.split_on_char ',' list |> List.map String.trim
    in
    match l with [ "*" ] -> All | l -> Allowed (SS.of_seq @@ List.to_seq l)
end

let allowed_plugins ~loaded_plugins base_env =
  let loaded_set =
    List.fold_left (fun acc name -> SS.add name acc) SS.empty loaded_plugins
  in
  let gwf_plugins = Gwf.parse_plugins base_env in
  match gwf_plugins with
  | All -> List.of_seq @@ SS.to_seq loaded_set
  | Allowed s ->
      List.of_seq @@ SS.to_seq @@ SS.filter (fun p -> SS.mem p s) loaded_set

let make_conf ~predictable_mode ~cgi ~loaded_plugins ~secret_salt ~query_start
    conn from_addr request script_name env =
  if !allowed_tags_file <> "" && not (Sys.file_exists !allowed_tags_file) then (
    let str =
      Printf.sprintf "Requested allowed_tags file (%s) absent"
        !allowed_tags_file
    in
    GWPARAM.errors_other := str :: !GWPARAM.errors_other;
    Log.warn (fun k -> k "%s" str));
  let utm = Unix.time () in
  let tm = Unix.localtime utm in
  let command, bname, passwd, env, access_type =
    let base_access, env =
      let x, env = extract_assoc "b" env in
      if x <> "" || cgi then (x, env) else (script_name, env)
    in
    let bname, access =
      match String.split_on_char '_' base_access with
      | [ bname ] -> (bname, "")
      | [ bname; access ] -> (bname, access)
      | _ ->
          Log.err (fun k -> k "bad bname: (%s)" base_access);
          ("", "")
    in
    let bases = Util.get_bases_list () in
    let bname = match bases with [ x ] -> x | _ -> bname in
    let bname = if Mutil.good_name bname then bname else "" in
    let passwd, env, access_type =
      let has_passwd = List.mem_assoc "w" env in
      let x, env = extract_assoc "w" env in
      if has_passwd then
        (x, env, match x with "w" | "f" | "" -> ATnone | _ -> ATset)
      else
        let access_type =
          match access with
          | "" | "w" | "f" -> ATnone
          | _ -> get_token true utm from_addr base_access
        in
        (access, env, access_type)
    in
    let command = script_name in
    (command, bname, passwd, env, access_type)
  in

  let layout = Layout.of_bname ~mode:Layout.Detect bname in
  let base_env =
    if bname = "" then []
    else Util.read_base_env layout (Option.get !gw_prefix) !debug
  in
  let oidc_session, oidc_renew, access_type =
    match access_type with
    | ATnone when Gwd_oidc.enabled base_env -> (
        match Gwd_oidc.cookie_access ~secret:secret_salt request bname with
        | Some (acc, user, username, deadline, p_mod) ->
            let access_type =
              if acc = 'w' then ATwizard (user, username)
              else ATfriend (user, username)
            in
            ( true,
              Some (bname, acc, user, username, deadline, p_mod),
              access_type )
        | None -> (false, None, ATnone))
    | _ -> (false, None, access_type)
  in
  let base_lang =
    match List.assoc_opt "default_lang" base_env with
    | Some x when x <> "" -> x
    | _ -> !default_lang
  in
  let languages = Util.allowed_languages base_env base_lang in
  let lang, env = extract_assoc "lang" env in
  let env = List.filter (fun (k, _) -> k <> "notif") env in
  let lang =
    let lang = alias_lang lang in
    if List.mem lang languages then lang else ""
  in
  let from, env =
    let x, env = extract_assoc "opt" env in
    match x with
    | "from" -> ("from", env)
    | "" -> ("", env)
    | _ -> ("", ("opt", Mutil.encode x) :: env)
  in
  Collation.set_lang
    (match List.assoc_opt "collation" base_env with
    | Some x when x <> "" -> x
    | _ -> base_lang);
  let browser_lang = http_preferred_language languages request in
  let default_lang = if browser_lang = "" then base_lang else browser_lang in
  let vowels =
    match List.assoc_opt "vowels" base_env with
    | Some l ->
        let rec loop acc i =
          if i < String.length l then
            let s, j = Name.unaccent_utf_8 true l i in
            loop (s :: acc) j
          else acc
        in
        loop [] 0
    | _ -> [ "a"; "e"; "i"; "o"; "u"; "y" ]
  in
  let lexicon_lang = if lang = "" then default_lang else lang in
  let lexicon = load_lexicon lexicon_lang in
  (* A l'initialisation de la config, il n'y a pas de sosa_ref. *)
  (* Il sera mis à jour par effet de bord dans request.ml       *)
  let default_sosa_ref = (Driver.Iper.dummy, None) in
  let ar =
    authorization ~cgi from_addr request base_env passwd access_type utm bname
      command
  in
  let wizard_just_friend =
    if !wizard_just_friend then true
    else
      try List.assoc "wizard_just_friend" base_env = "yes"
      with Not_found -> false
  in
  let is_rtl =
    try Hashtbl.find lexicon " !dir" = "rtl" with Not_found -> false
  in
  (* A wizard can display the current page as a friend would see it with
     [asfriend=on]. Not propagated to links: next click is back to wizard. *)
  let as_friend = ar.ar_wizard && p_getenv env "asfriend" = Some "on" in
  (* With a password common to the wizards, everyone chooses his user name. *)
  let common_wizard_passwd =
    let s =
      match List.assoc_opt "wizard_passwd" base_env with
      | Some s -> s
      | None -> Option.value ~default:"" !wizard_passwd
    in
    s <> "" && not (String.contains s ':')
  in
  let is_user_of key =
    ar.ar_wizard && ar.ar_user <> "" && (not as_friend)
    && (not common_wizard_passwd)
    && List.assoc_opt key base_env = Some ar.ar_user
  in
  let manitou = is_user_of "manitou" && p_getenv env "manitou" <> Some "off" in
  let supervisor = is_user_of "supervisor" in
  let wizard_just_friend = if manitou then false else wizard_just_friend in
  let private_years =
    try int_of_string (List.assoc "private_years" base_env)
    with Not_found | Failure _ -> 150
  in
  let username, userkey = split_username ar.ar_name in
  let allowed_plugins = allowed_plugins ~loaded_plugins base_env in
  if List.assoc_opt "multi_parents" base_env = Some "yes" then
    warning_multi_parents ();
  let conf =
    {
      from = from_addr;
      manitou;
      supervisor;
      wizard = ar.ar_wizard && (not wizard_just_friend) && not as_friend;
      is_printed_by_template = true;
      debug = !debug;
      query_start;
      friend =
        ar.ar_friend || ((wizard_just_friend || as_friend) && ar.ar_wizard);
      oidc = oidc_session;
      semi_public =
        (try List.assoc "semi_public" base_env = "yes" with Not_found -> false);
      just_friend_wizard = ar.ar_wizard && wizard_just_friend;
      as_friend;
      user = ar.ar_user;
      username;
      userkey = Name.lower userkey;
      user_p_mod =
        (match (oidc_renew, List.assoc_opt "oidc_p_mod_claim" base_env) with
        | Some (_, _, _, _, _, p_mod), Some claim when claim <> "" -> p_mod
        | _ -> "");
      consent = false;
      user_iper = None;
      auth_scheme = ar.ar_scheme;
      command = ar.ar_command;
      indep_command = (if cgi then ar.ar_command else "geneweb") ^ "?";
      highlight =
        (try List.assoc "highlight_color" base_env
         with Not_found -> green_color);
      lang = (if lang = "" then default_lang else lang);
      vowels;
      base_lang;
      default_lang;
      browser_lang;
      default_sosa_ref;
      authorized_wizards_notes =
        (try List.assoc "authorized_wizards_notes" base_env = "yes"
         with Not_found -> false);
      public_if_titles =
        (try List.assoc "public_if_titles" base_env = "yes"
         with Not_found -> false);
      public_if_no_date =
        (try List.assoc "public_if_no_date" base_env = "yes"
         with Not_found -> false);
      setup_link =
        (try List.assoc "setup_link" base_env <> "no" with Not_found -> true);
      access_by_key =
        (try List.assoc "access_by_key" base_env = "yes"
         with Not_found -> ar.ar_wizard && ar.ar_friend);
      private_years;
      private_months_death =
        (try int_of_string (List.assoc "private_months_death" base_env)
         with Not_found | Failure _ -> (
           12
           *
             try int_of_string (List.assoc "private_years_death" base_env)
             with Not_found | Failure _ -> private_years));
      private_years_marriage =
        (try int_of_string (List.assoc "private_years_marriage" base_env)
         with Not_found | Failure _ -> private_years);
      hide_names =
        (if ar.ar_wizard || ar.ar_friend then false
         else
           try List.assoc "hide_private_names" base_env = "yes"
           with Not_found -> false);
      use_restrict =
        (if ar.ar_wizard || ar.ar_friend then false
         else
           try List.assoc "use_restrict" base_env = "yes"
           with Not_found -> false);
      no_image =
        (if ar.ar_wizard || ar.ar_friend then false
         else
           try List.assoc "no_image_for_visitor" base_env = "yes"
           with Not_found -> false);
      no_note =
        (if ar.ar_wizard || ar.ar_friend then false
         else
           try List.assoc "no_note_for_visitor" base_env = "yes"
           with Not_found -> false);
      bname;
      nb_of_persons = 0;
      nb_of_families = 0;
      env;
      uploads = [];
      senv = [];
      cgi_passwd = ar.ar_passwd;
      henv =
        ((if not cgi then []
          else if ar.ar_passwd = "" then [ ("b", Mutil.encode bname) ]
          else [ ("b", Mutil.encode @@ bname ^ "_" ^ ar.ar_passwd) ])
        @ (if lang = "" then [] else [ ("lang", Mutil.encode lang) ])
        @ if from = "" then [] else [ ("opt", Mutil.encode from) ]);
      base_env;
      allowed_titles = Lazy.from_fun (allowed_titles base_env);
      denied_titles = Lazy.from_fun (denied_titles base_env);
      request;
      lexicon;
      charset = "UTF-8";
      is_rtl;
      left = (if is_rtl then "right" else "left");
      right = (if is_rtl then "left" else "right");
      auth_file =
        (try
           let x = List.assoc "auth_file" base_env in
           if x = "" then Option.value ~default:"" !auth_file
           else Filename.concat (GWPARAM.bpath bname) x
         with Not_found -> Option.value ~default:"" !auth_file);
      border = (match Util.p_getint env "border" with Some i -> i | None -> 0);
      n_connect = None;
      today =
        {
          day = tm.Unix.tm_mday;
          month = succ tm.Unix.tm_mon;
          year = tm.Unix.tm_year + 1900;
          prec = Sure;
          delta = 0;
        };
      today_wd = tm.Unix.tm_wday;
      time = (tm.Unix.tm_hour, tm.Unix.tm_min, tm.Unix.tm_sec);
      ctime = utm;
      gw_prefix = Option.get !gw_prefix;
      images_prefix = Option.get !images_prefix;
      etc_prefix = Option.get !etc_prefix;
      cgi;
      output_conf = output_conf conn;
      allowed_plugins;
      secret_salt = Some secret_salt;
      predictable_mode;
      layout;
    }
  in
  if access_type = ATset && not (ar.ar_wizard || ar.ar_friend) then
    Notif.error
      ~title:(transl conf "NOTIF_TT access refused")
      (transl conf
         (if LoginGuard.blocked utm from_addr then
            "NOTIF too many login failures"
          else "NOTIF access refused"));
  (conf, ar, oidc_renew)

(* Filter to avoid logging requests that don't provide useful information *)
let should_log_request contents referer user_agent =
  let contents_str = (contents :> string) in
  let is_empty_request = String.length contents_str = 0 in
  let is_favicon = Mutil.contains (String.lowercase_ascii referer) "favicon" in
  let is_browser_probe = is_empty_request && String.length user_agent = 0 in
  (* Log the request only if it's NOT one of these useless types *)
  not (is_browser_probe || is_favicon)

let hide_password contents =
  String.split_on_char '&' contents
  |> List.map (fun s ->
      if String.starts_with ~prefix:"w=" s && String.length s > 3 then "w=..."
      else s)
  |> String.concat "&"

let log conf from gauth request script_name contents =
  let referer = Header.extract_param "referer: " '\n' request in
  let user_agent = Header.extract_param "user-agent: " '\n' request in
  if not (should_log_request contents referer user_agent) then ()
  else
    let pp_pid ppf pid =
      if conf.predictable_mode then Fmt.pf ppf "UNPREDICTABLE"
      else Fmt.int ppf pid
    in
    Log.info (fun k ->
        k ~tags:timestamp "(PID: %a) %s?%s\n%s%s%s%s%s" pp_pid (Unix.getpid ())
          script_name
          (hide_password
             (if (not conf.debug) && String.length contents > 200 then
                Printf.sprintf "%s..." (String.sub contents 0 200)
              else contents))
          (Printf.sprintf "  From: %s" from)
          (if gauth <> "" then Printf.sprintf "\n  User: %s" gauth else "")
          (if conf.wizard && not conf.friend then
             Printf.sprintf "\n  User: %s%s(wizard)" conf.user
               (if conf.user = "" then "" else " ")
           else if conf.friend && not conf.wizard then
             Printf.sprintf "\n  User: %s%s(friend)" conf.user
               (if conf.user = "" then "" else " ")
           else "")
          (if user_agent <> "" then Printf.sprintf "\n  Agent: %s" user_agent
           else "")
          (if referer <> "" then Printf.sprintf "\n  Referer: %s" referer
           else ""))

let is_robot from =
  let lock_file = Robot.lock_file () in
  (* FIXME: we silently ignore errors if we cannot lock the database. *)
  let on_exn _exn _bt = false in
  Lock.control ~on_exn ~wait:true ~lock_file @@ fun () ->
  let robxcl, _ = Robot.robot_excl () in
  List.mem_assoc from robxcl.Robot.excl

let auth_err conf request auth_file =
  if auth_file = "" then (false, "")
  else if LoginGuard.blocked conf.ctime conf.from then
    (true, "(too many login failures)")
  else
    match basic_credentials request with
    | Error e -> (true, e)
    | Ok auth -> (
        match try Some (open_in auth_file) with Sys_error _ -> None with
        | Some ic -> (
            try
              let rec loop () =
                if auth = input_line ic then (
                  close_in ic;
                  let s =
                    try
                      let i = String.rindex auth ':' in
                      String.sub auth 0 i
                    with Not_found -> "..."
                  in
                  (false, s))
                else loop ()
              in
              loop ()
            with End_of_file ->
              close_in ic;
              let user = List.hd (String.split_on_char ':' auth) in
              LoginGuard.record conf.ctime conf.from user;
              (true, user))
        | None -> (true, "(auth file '" ^ auth_file ^ "' not found)"))

let no_access conf =
  let title _ = Output.print_sstring conf "Error" in
  Hutil.rheader conf title;
  Output.print_sstring conf "No access to this database in CGI mode\n";
  Hutil.trailer conf

(* Size of the received request: header lines (with their line end) and
   body. The raw bytes are not kept; this is exact up to line ends. *)
let request_size request =
  let line_end l = if l <> "" && l.[String.length l - 1] = '\r' then 1 else 2 in
  let headers =
    List.fold_left (fun n l -> n + String.length l + line_end l) 2 request
  in
  let body =
    Header.extract_param "content-length: " '\r' request
    |> String.trim |> int_of_string_opt |> Option.value ~default:0
  in
  headers + body

(* Maximum number of requests and size of the observation window (seconds)
   of the robot module. *)
let robot_params () =
  match !robot_xcl with
  | Some (cnt, sec) -> (cnt, sec)
  | None -> (max_int, !login_timeout)

let log_and_robot_check conf auth from request script_name contents =
  let lock_file = Robot.lock_file () in
  (* FIXME: we silently ignore errors if we cannot lock the database. *)
  let on_exn _exn _bt = () in
  Lock.control ~on_exn ~wait:true ~lock_file @@ fun () ->
  let tm = Unix.time () in
  let cnt, sec = robot_params () in
  conf.n_connect <- Some (Robot.check tm from cnt sec conf);
  log conf from auth request script_name contents

(* A base without wizard password relies on the network to keep strangers away.
   A site gets round it by making its own name point to this server (DNS
   rebinding): the browser of its visitor then takes the pages for those of the
   site. The rule is on the base, not on the access obtained: "w=f" or
   "asfriend=on" would escape it. A password is enough, as the browser sends it
   only under the name where it was typed. In CGI mode, there is no host here:
   the web server knows its names. *)
let is_refused_host ~allowed_hosts conf host =
  conf.auth_file = ""
  && without_wizard_passwd conf.base_env
  && (not (Header.is_local_host host || List.mem host allowed_hosts))
  && conf.bname <> ""
  && Sys.file_exists (GWPARAM.bpath conf.bname)

let conf_and_connection =
  let slow_query_threshold =
    match Sys.getenv_opt "GWD_SLOW_QUERY_THRESHOLD" with
    | Some x -> float_of_string x
    | None -> infinity
  in
  let context conf contents =
    conf.bname
    ^<^ (if conf.wizard then "_w?" else if conf.friend then "_f?" else "?")
    ^<^ contents
  in
  fun ~predictable_mode
    ~cgi
    ~loaded_plugins
    ~secret_salt
    ~allowed_hosts
    ~uploads
    from
    request
    script_name
    (contents : Adef.encoded_string)
    env
    conn
  ->
    let query_start = Unix.gettimeofday () in
    (* the channel offset is meaningless on a socket: only differences are *)
    let out_start = pos_out (Connection.woc conn) in
    let conf, passwd_err, oidc_renew =
      make_conf ~predictable_mode ~cgi ~loaded_plugins ~secret_salt ~query_start
        conn from request script_name env
    in
    let conf = { conf with uploads } in
    (* a refused digest has no [ar_uauth], but has a user name *)
    if
      passwd_err.ar_uauth <> ""
      || ((not passwd_err.ar_ok) && passwd_err.ar_user <> "")
    then LoginGuard.record conf.ctime from passwd_err.ar_user;
    let m = Util.p_getenv env "m" in
    let is_binary =
      match m with
      | Some
          ( "IM" | "IM_C" | "IM_C_S" | "IMH" | "FIM" | "SRC" | "DOC" | "DOCH"
          | "IMA" ) ->
          true
      | _ -> false
    in
    let gzip_level =
      match List.assoc_opt "gzip_html_compression" conf.base_env with
      | Some s -> (
          match int_of_string_opt s with
          | Some n when n >= 1 && n <= 9 -> n
          | _ -> 0)
      | None -> 6
    in
    let enable_gzip () =
      if gzip_level > 0 && not is_binary then
        match make_gzip_output_conf ~cgi ~level:gzip_level conn request with
        | Some gzip_oc -> conf.output_conf <- gzip_oc
        | None -> ()
    in
    match !redirected_addr with
    | Some addr ->
        print_redirected conf from request addr;
        Output.flush conf
    | None -> (
        let auth_err, auth =
          if conf.auth_file = "" then (false, "")
          else if cgi then (true, "")
          else auth_err conf request conf.auth_file
        in
        let mode = Util.p_getenv conf.env "m" in
        let host =
          Header.hostname (Header.extract_param "host: " '\r' request)
        in
        (if mode <> Some "IM" then
           let contents =
             if List.mem_assoc "log_pwd" env then Adef.encoded "..."
             else contents
           in
           log_and_robot_check conf auth from request script_name
             (contents :> string));
        if Gwd_oidc.handle_mode conn conf mode then ()
        else
          match (cgi, auth_err, passwd_err) with
          | true, true, _ ->
              if is_robot from then Robot.robot_error conf 0 0
              else no_access conf
          | _, true, _ ->
              if is_robot from then Robot.robot_error conf 0 0
              else
                let auth_type =
                  let x =
                    try List.assoc "auth_file" conf.base_env
                    with Not_found -> ""
                  in
                  if x = "" then "GeneWeb service" else "database " ^ conf.bname
                in
                refuse_auth conf from auth auth_type
          | _, _, ({ ar_ok = false; _ } as ar) ->
              if is_robot from then Robot.robot_error conf 0 0
              else begin
                let tm = Unix.time () in
                let lock_file = GWPARAM.adm_file "gwd.lck" in
                let on_exn _exn _bt = () in
                Lock.control ~on_exn ~wait:true ~lock_file (fun () ->
                    log_passwd_failed ar tm from request conf.bname);
                unauth_server conn conf ar
              end
          | _ when is_refused_host ~allowed_hosts conf host ->
              Request.print_refused_host conf host
          | _ -> (
              enable_gzip ();
              (match oidc_renew with
              | Some (bname, acc, user, username, deadline, p_mod) ->
                  Gwd_oidc.renew_session conn conf ~bname ~acc ~user ~username
                    ~deadline ~p_mod
              | None -> ());
              (* no click of a wizard caught by a page of another site *)
              if conf.wizard then
                Connection.defer_header conn "X-Frame-Options: SAMEORIGIN";
              try
                Request.treat_request conn conf;
                Output.flush conf;
                (* same origin as the query time shown by the templates,
                   but up to the end of the response *)
                let d = Util.query_time conf in
                StatsLog.record conf
                  ~window:(snd (robot_params ()))
                  ~bytes_in:(request_size request)
                  ~bytes_out:(pos_out (Connection.woc conn) - out_start)
                  (if is_binary then None else Some d);
                if d > slow_query_threshold then
                  Log.warn (fun k ->
                      k "%s slow query (%.3f)"
                        (context conf
                           (Adef.encoded (hide_password (contents :> string)))
                          : Adef.encoded_string
                          :> string)
                        d)
              with
              | Exit -> ()
              | Def.HttpExn (code, msg) as exn ->
                  let bt = Printexc.get_raw_backtrace () in
                  let content =
                    if conf.wizard && msg <> "" then
                      Some
                        (Adef.safe
                           ("<p>" ^ (Util.escape_html msg :> string) ^ "</p>"))
                    else None
                  in
                  GWPARAM.output_error ?content conf code;
                  Log.err (fun k ->
                      k "%a" (pp_exception ~predictable_mode) (exn, bt))))

let match_strings regexp s =
  let rec loop i j =
    if i = String.length regexp && j = String.length s then true
    else if i = String.length regexp then false
    else if j = String.length s then false
    else if regexp.[i] = s.[j] then loop (i + 1) (j + 1)
    else if regexp.[i] = '*' then
      if i + 1 = String.length regexp then true
      else if regexp.[i + 1] = s.[j] then loop (i + 2) (j + 1)
      else loop i (j + 1)
    else false
  in
  loop 0 0

let excluded from =
  let efname = Filename.remove_extension Sys.argv.(0) ^ ".xcl" in
  try
    let ic = open_in efname in
    let rec loop () =
      match input_line ic with
      | line when match_strings line from ->
          close_in ic;
          true
      | _ -> loop ()
      | exception End_of_file ->
          close_in ic;
          false
    in
    loop ()
  with Sys_error _ -> false

(* The current directory is one of the assets: when gwd runs from the directory
   of the bases, images/ is there the directory of their portraits. *)
let is_base_image path =
  try
    let dir = Filename.concat (Secure.bases_dir ()) "images" in
    String.starts_with
      ~prefix:(Unix.realpath dir ^ Filename.dir_sep)
      (Unix.realpath path)
  with Unix.Unix_error _ | Sys_error _ -> false

(* FIXME: base images cannot be served here: [conf.bname] is empty because
   this function runs before the real config is built, and permissions
   cannot be checked. Only asset images are served. *)
let asset_image_request conf fname =
  if String.starts_with ~prefix:"images/" fname then (
    let path = Util.search_in_assets fname in
    if is_base_image path then false
    else
      match ImageDisplay.print_image_file conf path with
      | Ok () -> true
      | Error e ->
          Log.err (fun k -> k "%s" e);
          false)
  else false

(* Une version un peu à cheval entre avant et maintenant afin de   *)
(* pouvoir inclure une css, un fichier javascript (etc) facilement *)
(* et que le cache du navigateur puisse prendre le relais.         *)
type misc_fname =
  | Css of string
  | Eot of string
  | Js of string
  | Json of string
  | Map of string
  | Otf of string
  | Other of string
  | Png of string
  | Svg of string
  | Tsv of string
  | Woff2 of string
  | CacheGz of string

type content_encoding = No_encoding | Gzip | Brotli

let content_misc conf len misc_fname encoding =
  Output.status conf Code.OK;
  let t =
    match misc_fname with
    | Css _ -> "text/css; charset=UTF-8"
    | Eot _ -> "application/font-eot"
    | Js _ -> "text/javascript; charset=UTF-8"
    | Json _ -> "application/json; charset=UTF-8"
    | Map _ -> "application/json"
    | Otf _ -> "application/font-otf"
    | Other _ -> "text/plain"
    | Png _ -> "image/png"
    | Svg _ -> "application/font-svg"
    | Tsv _ -> "text/tab-separated-values; charset=UTF-8"
    | Woff2 _ -> "application/font-woff2"
    | CacheGz _ -> "application/gzip"
  in
  Output.header conf "Content-type: %s" t;
  Output.header conf "Content-length: %d" len;
  (match encoding with
  | No_encoding -> ()
  | Gzip ->
      Output.header conf "Content-encoding: gzip";
      Output.header conf "Vary: Accept-Encoding"
  | Brotli ->
      Output.header conf "Content-encoding: br";
      Output.header conf "Vary: Accept-Encoding");
  Output.header conf "Cache-control: public, max-age=%d" (60 * 60 * 24 * 365);
  Output.header conf "Connection: close";
  Output.flush conf

let find_misc_file_of_plugins name =
  List.exists
    (fun pname ->
      let assets_dir = assets_of_plugin pname in
      String.starts_with ~prefix:assets_dir name)
    (Registration.all_registered ())

let find_misc_file conf name =
  if Sys.file_exists name && find_misc_file_of_plugins name then name
  else
    (* [resolve_asset_file] always returns *some* path (it falls back to
       the unresolved name when nothing matches), so existence must still
       be checked here to preserve this function's "" contract. *)
    let path = Util.resolve_asset_file conf name in
    if Sys.file_exists path then path else ""

let print_misc_file conn conf misc_fname encoding =
  match misc_fname with
  | Css fname
  | Js fname
  | Json fname
  | Otf fname
  | Svg fname
  | Tsv fname
  | Eot fname
  | Woff2 fname
  | CacheGz fname -> (
      try
        Secure.with_open_in_bin fname @@ fun ic ->
        let buf = Bytes.create 1024 in
        let len = in_channel_length ic in
        content_misc conf len misc_fname encoding;
        let rec loop len =
          if len = 0 then ()
          else
            let olen = min (Bytes.length buf) len in
            really_input ic buf 0 olen;
            Connection.printf conn "%s" (Bytes.sub_string buf 0 olen);
            loop (len - olen)
        in
        loop len;
        true
      with Sys_error _ -> false)
  | Other _ -> false
  | Map fname | Png fname ->
      Secure.with_open_in_bin fname @@ fun ic ->
      let buf = Bytes.create 1024 in
      let len = in_channel_length ic in
      content_misc conf len misc_fname No_encoding;
      let rec loop len =
        if len = 0 then ()
        else
          let olen = min (Bytes.length buf) len in
          really_input ic buf 0 olen;
          Output.print_sstring conf (Bytes.sub_string buf 0 olen);
          loop (len - olen)
      in
      loop len;
      true

let datalist_enabled fname =
  match String.split_on_char '/' fname with
  | [ bname; "cache"; file ] -> (
      let prefix = bname ^ "_" in
      match Filename.chop_suffix_opt ~suffix:".cache.gz" file with
      | Some stem when String.starts_with ~prefix stem ->
          let t =
            String.sub stem (String.length prefix)
              (String.length stem - String.length prefix)
          in
          let t = if t = "subplaces" then "places" else t in
          Mutil.good_name bname
          && List.assoc_opt ("datalist_" ^ t)
               (Util.read_base_env
                  (Layout.of_bname ~mode:Layout.Detect bname)
                  (Option.get !gw_prefix) !debug)
             = Some "1"
      | _ -> false)
  | _ -> false

let misc_request conn conf request fname env =
  let is_compressible =
    List.exists (Filename.check_suffix fname) [ ".js"; ".css"; ".tsv" ]
  in
  let actual_fname, encoding =
    if is_compressible then
      let candidates =
        (if client_accepts_encoding request "br" then [ (".br", Brotli) ]
         else [])
        @
        if client_accepts_encoding request "gzip" then [ (".gz", Gzip) ] else []
      in
      let rec try_candidates = function
        | [] -> (find_misc_file conf fname, No_encoding)
        | (ext, enc) :: rest ->
            let path = find_misc_file conf (fname ^ ext) in
            if path <> "" then (path, enc) else try_candidates rest
      in
      try_candidates candidates
    else
      let path = find_misc_file conf fname in
      if
        Filename.check_suffix fname ".cache.gz"
        && not
             (datalist_enabled fname
             && p_getenv env "hash" = Util.hash_file_cached path)
      then ("", No_encoding)
      else (path, No_encoding)
  in
  if actual_fname <> "" then
    let misc_fname =
      if Filename.check_suffix fname ".css" then Css actual_fname
      else if Filename.check_suffix fname ".js" then Js actual_fname
      else if Filename.check_suffix fname ".json" then Json actual_fname
      else if Filename.check_suffix fname ".map" then Map actual_fname
      else if Filename.check_suffix fname ".otf" then Otf actual_fname
      else if Filename.check_suffix fname ".svg" then Svg actual_fname
      else if Filename.check_suffix fname ".tsv" then Tsv actual_fname
      else if Filename.check_suffix fname ".eot" then Eot actual_fname
      else if Filename.check_suffix fname ".woff2" then Woff2 actual_fname
      else if Filename.check_suffix fname ".png" then Png actual_fname
      else if Filename.check_suffix fname ".cache.gz" then CacheGz actual_fname
      else Other actual_fname
    in
    print_misc_file conn conf misc_fname encoding
  else false

let find_sub s sub from =
  let n = String.length sub in
  let last = String.length s - n in
  let rec same i j = j = n || (s.[i + j] = sub.[j] && same i (j + 1)) in
  let rec loop i =
    if i > last then None
    else
      match String.index_from_opt s i sub.[0] with
      | Some i when i <= last -> if same i 1 then Some i else loop (i + 1)
      | Some _ | None -> None
  in
  if n = 0 then None else loop from

let multipart_header name lines =
  List.find_map
    (fun line ->
      match String.index_opt line ':' with
      | Some i when String.lowercase_ascii (String.sub line 0 i) = name ->
          Some
            (String.trim (String.sub line (i + 1) (String.length line - i - 1)))
      | Some _ | None -> None)
    lines

let multipart_params s =
  let len = String.length s in
  let index c i = Option.value ~default:len (String.index_from_opt s i c) in
  let rec loop acc i =
    if i >= len then acc
    else if s.[i] = ';' || s.[i] = ' ' then loop acc (i + 1)
    else
      let j = min (index '=' i) (index ';' i) in
      if j = len || s.[j] = ';' then loop acc j
      else
        let key = String.lowercase_ascii (String.sub s i (j - i)) in
        if j + 1 < len && s.[j + 1] = '"' then
          let k = index '"' (j + 2) in
          loop ((key, String.sub s (j + 2) (k - j - 2)) :: acc) (k + 1)
        else
          let k = index ';' j in
          loop ((key, String.trim (String.sub s (j + 1) (k - j - 1))) :: acc) k
  in
  loop [] 0

(* A field [var] gives [var] = its value, trimmed and encoded. A file field
   gives [var] = the raw content of the file, [var_name] = its encoded file
   name and [var_type] = its encoded Content-Type. *)
(* Percent-encodes the characters that a browser never sends raw in an URL or a
   form, and which could close an attribute or a string of the page: the
   parameters are copied as they are in its links. *)
let encode_unsafe s =
  let b = Buffer.create (String.length s) in
  String.iter
    (function
      | ('"' | '\'' | '\\' | '<' | '>' | '`' | '\000' .. '\031' | '\127') as c
        ->
          Printf.bprintf b "%%%02X" (Char.code c)
      | c -> Buffer.add_char b c)
    s;
  Buffer.contents b

let extract_multipart boundary str =
  let str = (str : Adef.encoded_string :> string) in
  let len = String.length str in
  let boundary = "--" ^ boundary in
  let delim = "\r\n" ^ boundary in
  let rec loop ((acc, ups) as res) i =
    if i + 2 <= len && str.[i] = '-' && str.[i + 1] = '-' then res
    else
      match find_sub str "\r\n\r\n" i with
      | None -> res
      | Some j -> (
          let start = j + 4 in
          match find_sub str delim start with
          | None -> res
          | Some k ->
              let headers =
                String.split_on_char '\n' (String.sub str i (j - i))
              in
              let params =
                match multipart_header "content-disposition" headers with
                | Some v -> multipart_params v
                | None -> []
              in
              let content = String.sub str start (k - start) in
              let res =
                match
                  ( Option.map encode_unsafe (List.assoc_opt "name" params),
                    List.assoc_opt "filename" params )
                with
                | Some var, Some filename ->
                    let ctype =
                      Option.value ~default:""
                        (multipart_header "content-type" headers)
                    in
                    ( (var ^ "_type", Mutil.encode ctype)
                      :: (var, Adef.encoded content)
                      :: (var ^ "_name", Mutil.encode filename)
                      :: acc,
                      var :: ups )
                | Some var, None ->
                    ((var, Mutil.encode (String.trim content)) :: acc, ups)
                | None, (Some _ | None) -> res
              in
              loop res (k + String.length delim))
  in
  let env, uploads =
    match find_sub str boundary 0 with
    | Some i ->
        let env, ups = loop ([], []) (i + String.length boundary) in
        (List.rev env, List.sort_uniq compare ups)
    | None -> ([], [])
  in
  (* The content of a file field is kept in [env] for the request, but
     never copied into the string of the request (logs) nor into the
     links of the page (see [Util.is_upload]). *)
  let str, _ =
    List.fold_left
      (fun (str, sep) (v, x) ->
        if Util.is_upload uploads v then (str, sep)
        else (str ^^^ sep ^<^ v ^<^ "=" ^<^ x, "&"))
      (Adef.encoded "", "")
      env
  in
  (str, env, uploads)

let build_env request (contents : Adef.encoded_string) :
    Adef.encoded_string * (string * Adef.encoded_string) list * string list =
  let content_type = Header.extract_param "content-type: " '\n' request in
  if is_multipart_form content_type then
    let boundary =
      (extract_boundary (Adef.encoded content_type)
        : Adef.encoded_string
        :> string)
    in
    extract_multipart boundary contents
  else
    let contents = Adef.encoded (encode_unsafe (contents :> string)) in
    (contents, Util.create_env contents, [])

(* Map IPv4-mapped IPv6 addresses (::ffff:a.b.c.d) to plain IPv4, so that
   both forms designate the same host. *)
let normalize_addr a =
  match Ipaddr.to_v4 a with Some v4 -> Ipaddr.V4 v4 | None -> a

let parse_addr s = Ipaddr.of_string (String.trim s) |> Result.map normalize_addr

type forwarded = Not_forwarded | Client of string | Invalid of string

let is_trusted_proxy ~trusted_proxies a =
  List.exists (fun p -> Ipaddr.compare p a = 0) trusted_proxies

(* Address of the real client of a request relayed by a trusted proxy.
   X-Forwarded-For is "client, proxy1, proxy2": each proxy appends the address
   it received the request from. The list is walked from the right, skipping
   the trusted proxies; the first other address is the last one a trusted
   proxy vouches for. Anything further left may have been forged by the
   client. *)
let forwarded_client ~trusted_proxies request =
  Header.extract_params "x-forwarded-for:" '\r' request
  |> List.concat_map (String.split_on_char ',')
  |> List.map String.trim
  |> List.filter (fun s -> s <> "")
  |> List.rev
  |> List.find_map (fun s ->
      match parse_addr s with
      | Ok a when is_trusted_proxy ~trusted_proxies a -> None
      | Ok a -> Some (Client (Ipaddr.to_string a))
      | Error _ -> Some (Invalid s))
  |> Option.value ~default:Not_forwarded

let connection ~predictable_mode ~cgi ~loaded_plugins ~secret_salt
    ~allowed_hosts ~trusted_proxies conn (addr, request) script_name contents0 =
  let printer_conf = printer_conf conn in
  let from =
    match addr with
    | Unix.ADDR_UNIX x -> Ok x
    | Unix.ADDR_INET (iaddr, _) -> (
        let peer = Unix.string_of_inet_addr iaddr in
        let from_trusted_proxy =
          trusted_proxies <> []
          &&
          match parse_addr peer with
          | Ok a -> is_trusted_proxy ~trusted_proxies a
          | Error _ -> false
        in
        match
          if from_trusted_proxy then forwarded_client ~trusted_proxies request
          else Not_forwarded
        with
        | Client client -> Ok client
        | Invalid s -> Error (peer, s)
        | Not_forwarded -> Ok peer)
  in
  match from with
  | Error (peer, s) -> bad_forwarded_log printer_conf peer s
  | Ok from -> (
      if request = [] then ()
      else if script_name = "robots.txt" then robots_txt printer_conf
      else if excluded from then refuse_log printer_conf from
      else
        let accept =
          if !only_addresses = [] then true else List.mem from !only_addresses
        in
        if not accept then only_log printer_conf from
        else
          try
            let contents, env, uploads = build_env request contents0 in
            if
              (not (asset_image_request printer_conf script_name))
              && not (misc_request conn printer_conf request script_name env)
            then
              conf_and_connection ~predictable_mode ~cgi ~loaded_plugins
                ~secret_salt ~allowed_hosts ~uploads from request script_name
                contents env conn
          with Exit -> ())

let null_reopen flags fd =
  if Sys.unix then (
    let fd2 = Unix.openfile "/dev/null" flags 0 in
    Unix.dup2 fd2 fd;
    Unix.close fd2)

(* [generate_secret_salt ?random ()] generates a secret salt of 256 random
   bits, or exits when the system offers no secure random source. If the
   [random] argument is [false], the salt is always the same. The default is
   [true]. *)
let generate_secret_salt ?(random = true) () =
  if not random then "UNPREDICTABLE"
  else
    try Geneweb_oidc.Oidc.generate_token ()
    with Sys_error _ | End_of_file | Failure _ ->
      Log.err (fun k -> k "No secure random source for the secret salt.");
      exit 1

let retrieve_secret_salt () =
  match Unix.getenv "SECRET_SALT" with
  | exception Not_found ->
      Log.err (fun k ->
          k "Secret salt missing, the worker %d cannot continue its job."
            (Unix.getpid ()));
      exit 1
  | s ->
      (* not for the commands run by the worker *)
      Unix.putenv "SECRET_SALT" "";
      s

(* [load_secret_salt ~predictable_mode ()] reads the secret salt saved in the
   cnt directory, or generates and saves it: the forms opened before a restart
   of gwd keep a valid digest. *)
let load_secret_salt ~predictable_mode () =
  if predictable_mode then generate_secret_salt ~random:false ()
  else
    let fname = GWPARAM.adm_file "gwd_secret_salt.txt" in
    let saved =
      try Secure.with_open_in_text fname In_channel.input_line
      with Sys_error _ -> None
    in
    match Option.map String.trim saved with
    | Some s when s <> "" -> s
    | Some _ | None ->
        let s = generate_secret_salt () in
        (try Unix.mkdir (GWPARAM.adm_dir ()) 0o755
         with Unix.Unix_error _ -> ());
        (try
           Secure.with_open_out_gen
             [ Open_wronly; Open_creat; Open_trunc; Open_text ] 0o600 fname
             (fun oc -> output_string oc (s ^ "\n"))
         with Sys_error e ->
           Log.warn (fun k -> k "failure saving %s:@ %s" fname e));
        s

let daemonize ~daemon k =
  if daemon then
    match Unix.fork () with
    | 0 ->
        Unix.close Unix.stdin;
        null_reopen [ Unix.O_WRONLY ] Unix.stdout;
        null_reopen [ Unix.O_WRONLY ] Unix.stderr;
        k ()
    | _ -> exit 0
  else k ()

let create_cnt_dir () =
  let dir = GWPARAM.adm_dir () in
  try Filesystem.create_dir ~parent:true ~required_perm:0o755 dir
  with Sys_error e -> Log.err (fun k -> k "failure creating %s:@ %s" dir e)

let slashify = String.map (fun c -> match c with '\\' -> '/' | _ -> c)

let pp_item pp ppf (name, v) =
  Fmt.pf ppf "%a: %a@\n" Fmt.(styled (`Fg `Blue) string) name pp v

let display_infos () =
  let git_info =
    [
      ("source", Version.src);
      ("branch", Version.branch);
      ("commit", Version.commit_id);
      ( "profile",
        match Version.profile with
        | "release" -> "release"
        | profile -> profile ^ " (not optimized: use make distrib for a server)"
      );
    ]
  in
  let path_info =
    [
      ("gwd", Sys.argv.(0));
      ("working_dir", Sys.getcwd ());
      ("gw_prefix", Option.get !gw_prefix);
      ("etc_prefix", Option.get !etc_prefix);
      ("images_prefix", Option.get !images_prefix);
      ("images_dir", !images_dir);
    ]
  in
  let pp_path ppf s =
    (* FIXME: The path on Windows are displayed with `\`. We need to replace
       them with `/`. After introduction an abstract type for paths, this
       transform should be done in a single printer. *)
    let s = slashify s in
    Fmt.Dump.string ppf s
  in
  Log.app (fun k ->
      let s = Fmt.str "Geneweb %s" Version.ver in
      k "%a" Fmt.(styled (`Fg `Green) string) s);
  Log.app (fun k -> k "Type CTRL+C to stop the service");
  Log.app (fun k ->
      k "\n%a%a%a: %a@\n%a"
        Fmt.(list (pp_item string))
        git_info
        Fmt.(list (pp_item pp_path))
        path_info
        Fmt.(styled (`Fg `Blue) string)
        "assets"
        Fmt.(box @@ list ~sep:comma pp_path)
        (Secure.assets ()) (pp_item Fmt.string)
        ("robot", Robot.summary ()))

let geneweb_server ~predictable_mode ~loaded_plugins ~allowed_hosts
    ~trusted_proxies ?interface ~port ~daemon () =
  let secret_salt =
    match Unix.getenv "WSERVER" with
    | _ -> retrieve_secret_salt ()
    | exception Not_found ->
        daemonize ~daemon @@ fun () ->
        display_infos ();
        create_cnt_dir ();
        let secret_salt = load_secret_salt ~predictable_mode () in
        (* On Windows, the workers are new processes, which get the salt from
           their environment. On Unix, they are forks. *)
        if not Sys.unix then Unix.putenv "SECRET_SALT" secret_salt;
        secret_salt
  in
  (* FIXME: this hack is necessary to avoid a cyclic dependency between
     `geneweb` and `geneweb-http`. We must remove it after refactoring
     the encoded string subsystem. *)
  let connection conn x y z = connection conn x y (Adef.encoded z) in
  Server.start ?addr:interface ~port ~timeout:!conn_timeout
    ~max_request_size:!max_request_size
    ~max_pending_requests:!max_pending_requests ~n_workers:!n_workers
    (connection ~predictable_mode ~cgi:false ~loaded_plugins ~secret_salt
       ~allowed_hosts ~trusted_proxies)

let cgi_timeout conf tmout _ =
  Output.header conf "Content-type: text/html; charset=iso-8859-1";
  Output.header conf "Connection: close";
  Output.print_sstring conf "<head><title>Time out</title></head>\n";
  Output.print_sstring conf "<body><h1>Time out</h1>\n";
  Output.printf conf "Computation time > %d second(s)\n" tmout;
  Output.print_sstring conf "</body>\n";
  Output.flush conf;
  exit 0

let manage_cgi_timeout conn tmout =
  if tmout > 0 then
    let _ =
      Sys.signal Sys.sigalrm
        (Sys.Signal_handle (cgi_timeout (printer_conf conn) tmout))
    in
    let _ = Unix.alarm tmout in
    ()

let geneweb_cgi ~loaded_plugins ~secret_salt addr script_name contents =
  let conn = Connection.of_out_channel ~cgi:true stdout in
  if Sys.unix then manage_cgi_timeout conn !conn_timeout;
  (try Unix.mkdir (GWPARAM.adm_dir ()) 0o755
   with Unix.Unix_error (_, _, _) -> ());
  let add k x request =
    try
      let v = Sys.getenv x in
      if v = "" then raise Not_found else (k ^ ": " ^ v) :: request
    with Not_found -> request
  in
  let request = [] in
  let request = add "cookie" "HTTP_COOKIE" request in
  let request = add "sec-fetch-site" "HTTP_SEC_FETCH_SITE" request in
  let request = add "origin" "HTTP_ORIGIN" request in
  let request = add "content-type" "CONTENT_TYPE" request in
  let request = add "accept-language" "HTTP_ACCEPT_LANGUAGE" request in
  let request = add "accept-encoding" "HTTP_ACCEPT_ENCODING" request in
  let request = add "referer" "HTTP_REFERER" request in
  let request = add "user-agent" "HTTP_USER_AGENT" request in
  (* FIXME: the CGI handler cannot require a valid HTTP client connection. *)
  connection ~cgi:true ~loaded_plugins ~secret_salt ~allowed_hosts:[]
    ~trusted_proxies:[] conn
    (Unix.ADDR_UNIX addr, request)
    script_name contents

let read_input len =
  if len >= 0 then really_input_string stdin len
  else
    let buff = Buffer.create 0 in
    (try
       while true do
         let l = input_line stdin in
         Buffer.add_string buff l
       done
     with End_of_file -> ());
    Buffer.contents buff

let secret_options =
  [
    "-cgi_secret_salt";
    "--secret-salt";
    "-wizard";
    "--wizard-password";
    "-friend";
    "--friend-password";
  ]

let main ~plugins ~allowed_hosts ~trusted_proxies ?interface ~port ~daemon
    ~predictable_mode ~cgi () =
  let gwd_cmd =
    let rec process acc skip_next = function
      | [] -> acc
      | arg :: rest ->
          if skip_next then process (acc ^ "xxx") false rest
          else if List.mem arg secret_options then
            process (acc ^ "<br><b>" ^ arg ^ "</b> ") true rest
          else if String.starts_with ~prefix:"-" arg then
            let arg =
              match String.index_opt arg '=' with
              | Some i when List.mem (String.sub arg 0 i) secret_options ->
                  String.sub arg 0 (i + 1) ^ "xxx"
              | _ -> arg
            in
            process (acc ^ "<br><b>" ^ arg ^ "</b> ") false rest
          else process (acc ^ arg) false rest
    in
    process "" false (Array.to_list Sys.argv)
  in
  Geneweb.GWPARAM.gwd_cmd := gwd_cmd;
  load_plugins plugins;
  let loaded_plugins = Registration.all_registered () in
  GWPARAM.init ();
  (* FIXME: this line MUST be after plugin loading as plugins can modified
     [lexicon_list]. We shouldn't modify this list in [load_plugin]. *)
  cache_lexicon ();
  List.iter
    (fun dbn ->
      Log.info (fun k -> k "Caching database %s in memory… %!" dbn);
      let bpath = GWPARAM.bpath dbn in
      try Driver.load_database bpath
      with Sys_error _ | Driver.Incompatible_format _ ->
        (* HOTFIX: we cannot print the Sys_error payload in tests. A missing
           base file is reported as Incompatible_format. *)
        Log.err (fun k -> k "Cannot load the database %s" dbn);
        exit 2)
    !cache_databases;
  (if !images_dir <> "" then
     let abs_dir =
       let f =
         Util.search_in_assets (Filename.concat !images_dir "gwback.jpg")
       in
       let d = Filename.dirname f in
       if Filename.is_relative d then Filename.concat (Sys.getcwd ()) d else d
     in
     images_prefix := Some ("file://" ^ slashify abs_dir));
  if !Mutil.particles_file = "" then
    Mutil.particles_file := Option.get !gw_prefix // "etc" // "particles.txt";
  Server.stop_server := GWPARAM.adm_file "STOP_SERVER";
  Util.is_welcome := false;
  if !check then (
    Log.debug (fun k -> k "End of check mode.");
    exit 0);
  if cgi then (
    if Option.is_some !auth_file then
      Log.warn (fun k ->
          k
            "-auth option is not compatible with CGI mode.\n\
            \ Use instead friend_passwd_file= and wizard_passwd_file= in .cgf \
             file");
    if !digest_password then
      Log.warn (fun k -> k "-digest option is not compatible with CGI mode.");
    set_binary_mode_out stdout true;
    let query =
      match Sys.getenv "REQUEST_METHOD" with
      | "POST" ->
          let len =
            match Sys.getenv "CONTENT_LENGTH" with
            | exception Not_found -> -1
            | s ->
                (* TODO: handle wrong type in the CONTENT_LENGTH variable. *)
                int_of_string s
          in
          set_binary_mode_in stdin true;
          Adef.encoded @@ read_input len
      | (exception Not_found) | _ -> (
          match Sys.getenv "QUERY_STRING" with
          | exception Not_found -> Adef.encoded ""
          | s -> Adef.encoded s)
    in
    let addr =
      try Sys.getenv "REMOTE_ADDR"
      with Not_found -> ( try Sys.getenv "REMOTE_HOST" with Not_found -> "")
    in
    let script =
      try Sys.getenv "SCRIPT_NAME" with Not_found -> Sys.argv.(0)
    in
    let secret_salt =
      match !cgi_secret_salt with
      | Some s when s <> "" -> s
      | Some _ | None -> load_secret_salt ~predictable_mode ()
    in
    geneweb_cgi ~predictable_mode ~loaded_plugins ~secret_salt addr
      (Filename.basename script) query)
  else
    geneweb_server ~predictable_mode ~loaded_plugins ~allowed_hosts
      ~trusted_proxies ?interface ~port ~daemon ()

let has_root_privileges () =
  if not Sys.unix then false
  else
    let root = 0 in
    Unix.getuid () = root
    || Unix.getgid () = root
    || Unix.geteuid () = root
    || Unix.getegid () = root

let parse_cmd () =
  let arg_file = Sys.argv.(0) ^ ".arg" in
  if Sys.file_exists arg_file then
    Fmt.epr
      "The file %S is ignored. If you want to pass additional arguments to \
       gwd, we recommend writing a wrapper shell script."
      arg_file;
  match Cmd.parse () with
  | `Ok o ->
      selected_port := o.port;
      Secure.set_bases_dir o.bases_dir;
      gw_prefix := Some o.gw_prefix;
      images_prefix := Some o.images_prefix;
      images_dir := o.images_dir;
      etc_prefix := Some o.etc_prefix;
      auth_file := o.authorization_file;
      cache_langs := o.cache_langs;
      cache_databases := o.cache_databases;
      conn_timeout := o.connection_timeout;
      daemon := o.daemon;
      friend_passwd := o.friend_password;
      default_lang := o.default_lang;
      lexicon_list := o.lexicon_files;
      login_timeout := o.login_timeout;
      n_workers := o.n_workers;
      max_pending_requests := o.max_pending_requests;
      max_request_size := o.max_request_size;
      only_addresses := o.allowed_addresses;
      redirected_addr := o.redirect_interface;
      robot_xcl := o.ban_threshold;
      trace_failed_passwd := o.trace_failed_password;
      debug := o.debug;
      check := o.check;
      digest_password := o.digest_password;
      wizard_just_friend := o.wizard_just_friend;
      wizard_passwd := o.wizard_password;
      log_file := o.log;
      verbosity_level := o.verbosity;
      cgi_secret_salt := o.secret_salt;
      Lock.no_lock_flag := o.no_lock;
      Mutil.particles_file := Option.value ~default:"" o.particles_file;
      Util.allowed_tags_file := Option.value ~default:"" o.allowed_tags_file;
      o
  | `Exit code -> exit code

let switch_check () = debug := true

let switch_debug () =
  Printexc.record_backtrace true;
  set_verbosity_level 7;
  Logs.set_level ~all:true (Some Logs.Debug);
  Sys.enable_runtime_warnings true

let infer_cgi () =
  match Sys.getenv "QUERY_STRING" with
  | exception Not_found -> false
  | _ ->
      Fmt.epr
        "CGI mode was enabled via the QUERY_STRING environment variable. This \
         implicit behavior is deprecated. Use the `--cgi` option.@.";
      true

type opened_file = { path : string; mutable oc : out_channel option }

let pp_brackets ~style pp ppf x = Fmt.pf ppf "%a " Fmt.(styled style @@ pp) x

let pp_level ppf l =
  match l with
  | Logs.App -> ()
  | Logs.Error -> pp_brackets ~style:`Red Fmt.string ppf "ERROR"
  | Logs.Warning -> pp_brackets ~style:`Yellow Fmt.string ppf "WARN "
  | Logs.Info -> pp_brackets ~style:`Blue Fmt.string ppf "INFO "
  | Logs.Debug -> pp_brackets ~style:`Green Fmt.string ppf "DEBUG"

let pp_header ppf timestamp src level =
  match level with
  | Logs.App -> ()
  | _ ->
      Format.fprintf ppf "%a%a%a" pp_level level
        Fmt.(pp_brackets ~style:`Magenta string)
        (Logs.Src.name src)
        Fmt.(
          option ~none:nop @@ pp_brackets ~style:`Yellow (Ptime.pp_rfc3339 ()))
        timestamp

let oc_to_fmt oc =
  let tty = Compat.Out_channel.isatty oc in
  let style_renderer = if Console.colored ~tty then `Ansi_tty else `None in
  Fmt_tty.setup ~style_renderer oc

let reporter ~predictable_mode ppf =
  let std_formatter = oc_to_fmt stdout in
  let report src level ~over k msgf =
    let ppf = match level with Logs.App -> std_formatter | _ -> ppf in
    let k ppf =
      Format.pp_close_box ppf ();
      Format.pp_print_newline ppf ();
      over ();
      k ()
    in
    msgf @@ fun ?header:_ ?tags fmt ->
    let timestamp =
      Option.bind tags @@ fun tags ->
      Option.bind (Logs.Tag.find Server.timestamp_tag tags) @@ fun () ->
      if predictable_mode then Some Ptime.epoch else Some (Ptime_clock.now ())
    in
    pp_header ppf timestamp src level;
    Format.pp_open_box ppf 0;
    Format.kfprintf k ppf fmt
  in
  { Logs.report }

let setup_log ~predictable_mode t =
  Printexc.set_uncaught_exception_handler (fun exn bt ->
      Log.err (fun k -> k "%a" (pp_exception ~predictable_mode) (exn, bt)));
  let set_reporter ppf = Logs.set_reporter @@ reporter ~predictable_mode ppf in
  let refresh o =
    Option.iter close_out_noerr o.oc;
    let oc = open_out_gen [ Open_creat; Open_append; Open_text ] 0o644 o.path in
    set_reporter @@ Format.formatter_of_out_channel oc;
    o.oc <- Some oc
  in
  let set_sighup_signal o =
    if Sys.unix then
      Sys.set_signal Sys.sighup (Sys.Signal_handle (fun _ -> refresh o))
  in
  match t with
  | Cmd.Stdout -> set_reporter @@ oc_to_fmt Out_channel.stdout
  | Stderr -> set_reporter @@ oc_to_fmt Out_channel.stderr
  | File path ->
      let o = { path; oc = None } in
      refresh o;
      set_sighup_signal o
  | Syslog ->
      let addr = Unix.inet_addr_of_string "127.0.0.1" in
      Logs.set_reporter (Logs_syslog_unix.udp_reporter addr ~port:514 ())

let () =
  if has_root_privileges () then (
    Format.eprintf
      "The gwd server should never be run with root privileges. If you need \
       elevated privileges, for example to open a port below 1024, see the \
       security section of the documentation.";
    exit 1);
  Logs.set_level ~all:true (Some Logs.Info);
  let opts = parse_cmd () in
  Secure.add_assets opts.gw_prefix;
  Secure.add_assets opts.etc_prefix;
  if opts.check then switch_check ();
  if opts.debug then switch_debug ();
  setup_log ~predictable_mode:opts.predictable_mode opts.log;
  let cgi = opts.cgi || infer_cgi () in
  if cgi && opts.log = Cmd.Stdout then (
    Fmt.epr
      "CGI mode cannot use `--log '<stdout>'`: the standard output carries the \
       response. Redirect the diagnostic output with your shell instead.@.";
    exit 2);
  try
    main ~plugins:opts.plugins
      ~allowed_hosts:(List.map Header.hostname opts.allowed_hosts)
      ~trusted_proxies:(List.map normalize_addr opts.trusted_proxies)
      ~interface:opts.interface ~port:opts.port ~daemon:opts.daemon
      ~predictable_mode:opts.predictable_mode ~cgi ()
  with
  | Unix.Unix_error (Unix.EADDRINUSE, "bind", _) ->
      Log.err (fun k ->
          k
            "Error: the port %d is already used by another GeneWeb daemon or \
             by another program. Solution: kill the other program or launch \
             GeneWeb with another port number (option -p)"
            !selected_port)
  | Unix.Unix_error (Unix.ENOTCONN, _, _) when Sys.unix ->
      Log.warn (fun k -> k "Unix.Unix_error(Unix.ENOTCONN, \"shutdown\", \"\")")
  | Unix.Unix_error (Unix.EACCES, "bind", _) when Sys.unix ->
      Log.err (fun k ->
          k
            "Error: invalid access to the port %d: users port number less than \
             1024 are reserved to the system. Please, read the security \
             section of the documentation."
            !selected_port)
