open Geneweb
module Server = Geneweb_http.Server
module Connection = Geneweb_http.Connection
module Code = Geneweb_http.Code
module Header = Geneweb_http.Header
module Dirs = Geneweb_dirs

let ( // ) = Filename.concat

let default_bin_dir =
  match Unix.getenv "INSIDE_DUNE" with
  | exception Not_found -> Filename.dirname Sys.executable_name
  | default ->
      (* As dune uses symbolic links to populate the binary directory in
         `_build/install` directory, we cannot use `executable_path` here. *)
      default // Filename.parent_dir_name // "install" // "default" // "bin"

let interface = ref "127.0.0.1"
let port = ref 2316
let gwd_port = ref 2317
let default_lang = ref "en"
let setup_dir = ref "."
let bin_dir = ref default_bin_dir
let lang_param = ref ""
let bname = ref ""
let no_o = ref true
let debug = ref false
let daemon = ref false
let comm_log = Filename.concat (Sys.getcwd ()) "comm.log"
let bases_dir = ref None
let set_bases_dir s = bases_dir := Some s

let get_bases_dir () =
  match !bases_dir with
  | Some s -> s
  | None -> Dirs.path Secure.default_bases_dir

let printer_conf conn =
  {
    Config.empty with
    output_conf =
      {
        status = Connection.http conn;
        header = Connection.header conn;
        body = Connection.print_string conn;
        flush = (fun () -> Connection.wflush conn);
      };
  }

let gwsetup_config () =
  let path_info =
    [
      ("gwsetup", Sys.argv.(0));
      ("working_dir", Sys.getcwd ());
      ("setup_dir", !setup_dir);
      ("bin_dir", !bin_dir);
      ("bases_dir", get_bases_dir ());
    ]
  in
  let pp_item ppf (k, v) =
    Fmt.pf ppf "<dt>%s</dt><dd><code>%s</code></dd>" k
      (Util.escape_html v :> string)
  in
  Fmt.str {|<dl class="gws-env">%a</dl>|} Fmt.(list ~sep:nop pp_item) path_info

let slashify s = String.map (function '\\' -> '/' | c -> c) s

let slashify_linux_dos s =
  if Sys.unix then s else String.map (function '/' -> '\\' | c -> c) s

let decode s = Mutil.decode (Adef.encoded s)
let encode s = (Mutil.encode s :> string)

(* values coming from the request are printed into HTML: escape them *)
let esc s = (Util.escape_html s :> string)

let rec list_remove_assoc x = function
  | (x1, y1) :: l -> if x = x1 then l else (x1, y1) :: list_remove_assoc x l
  | [] -> []

type config = {
  lang : string;
  comm : string;
  env : (string * string) list;
  request : string list;
  lexicon : (string, string) Hashtbl.t;
}

let pp_stringify ppf s =
  if String.contains s ' ' then Format.fprintf ppf "\"%s\"" s
  else Format.fprintf ppf "%s" s

let stringify s = Format.asprintf "%a" pp_stringify s

module Command = SetupCmd.Command

let transl conf w =
  try Hashtbl.find conf.lexicon w with Not_found -> "[" ^ w ^ "]"

let charset conf =
  try Hashtbl.find conf.lexicon "!charset" with Not_found -> "utf-8"

let header_no_page_title conn conf title =
  let printer_conf = printer_conf conn in
  Output.status printer_conf Code.OK;
  Output.header printer_conf "Content-type: text/html; charset=%s"
    (charset conf);
  Output.print_sstring printer_conf
    "<!DOCTYPE html><head><meta charset=\"utf-8\"><meta name=\"robots\" \
     content=\"none\"><title>";
  title true;
  Output.print_sstring printer_conf "</title></head><body>"

let abs_setup_dir () =
  if Filename.is_relative !setup_dir then Sys.getcwd () // !setup_dir
  else !setup_dir

(** Resolve a base name against [!bases_dir]. Absolute paths pass through. *)
let base_path name =
  if Filename.is_relative name then get_bases_dir () // name else name

let trailer conn _conf =
  let printer_conf = printer_conf conn in
  Output.print_sstring printer_conf {|<br><div id="footer"><hr><div><em>|};
  Output.print_sstring printer_conf
    {|<a href="https://github.com/geneweb/geneweb/">|};
  Output.print_sstring printer_conf
    {|<img src="images/logo_bas.png" width="100" height="33" alt="GeneWeb"></a>|};
  Output.print_sstring printer_conf {| Version |};
  Output.print_sstring printer_conf Version.ver;
  Output.print_sstring printer_conf {| commit |};
  Output.print_sstring printer_conf Version.commit_id;
  Output.print_sstring printer_conf
    " – Copyright &copy; INRIA 1998-2006</em></div></div></body></html>"

let header conn conf title =
  let printer_conf = printer_conf conn in
  header_no_page_title conn conf title;
  Output.print_sstring printer_conf "<h1>";
  title false;
  Output.print_sstring printer_conf "</h1>"

let strip_spaces = String.trim
let getenv env label = decode (List.assoc (decode label) env)
let p_getenv env label = try Some (getenv env label) with Not_found -> None
let s_getenv env label = try getenv env label with Not_found -> ""

let rec skip_spaces s i =
  if i < String.length s && s.[i] = ' ' then skip_spaces s (i + 1) else i

let create_env s =
  let s = (s : Adef.encoded_string :> string) in
  let rec get_assoc beg i =
    if i = String.length s then
      if i = beg then [] else [ String.sub s beg (i - beg) ]
    else if s.[i] = ';' || s.[i] = '&' then
      let next_i = skip_spaces s (succ i) in
      String.sub s beg (i - beg) :: get_assoc next_i next_i
    else get_assoc beg (succ i)
  in
  let rec separate i s =
    if i = String.length s then (s, "")
    else if s.[i] = '=' then
      (String.sub s 0 i, String.sub s (succ i) (String.length s - succ i))
    else separate (succ i) s
  in
  List.map (separate 0) (get_assoc 0 0)

(* the options a form may give several times, as key1, key2, ...; only
   these: an option name may itself end with a digit (-invalid-utf8) *)
let repeatable = [ "key"; "sn"; "sep"; "o" ]

let numbered_key k =
  if k = "" then None
  else
    match k.[String.length k - 1] with
    | '1' .. '9' as c ->
        let base = String.sub k 0 (String.length k - 1) in
        if List.mem base repeatable then Some (base, c) else None
    | _ -> None

let parameters env =
  bname := "";
  let rec loop (comm : string list) env =
    match env with
    | (k, s) :: env -> (
        let k = strip_spaces (decode k) in
        let s = strip_spaces (decode s) in
        match numbered_key k with
        | Some (k, _) ->
            (* key1, key2, ...: an option given several times, e.g.
               key1=A;key2=B -> -key A -key B; empty fields are skipped *)
            loop (if s = "" then comm else s :: ("-" ^ k) :: comm) env
        | None -> (
            match k with
            (* k with some parameter *)
            | "anon" when s <> "" ->
                bname := s;
                loop (!bname :: comm) env
            | "anon_a" when s <> "" -> loop (s :: comm) env
            | "anon_b" when s <> "" -> loop (s :: comm) env
            | "bd" -> loop comm env
            | "fn_a" -> loop comm env
            | "fn_b" -> loop comm env
            | "i" when s <> "" -> loop (s :: "-i" :: comm) env
            | "lang" -> loop comm env
            | "o" when s <> "" ->
                if s = "choice" then (
                  no_o := false;
                  loop comm env (* ignore ?? *))
                else
                  let out =
                    if s = "/notes_d/connex.txt" then !bname ^ ".gwb" ^ s
                    else s |> slashify_linux_dos
                  in
                  no_o := false;
                  loop (out :: "-o" :: comm) env
            | "ot" when s <> "" -> s :: "-o" :: comm
            | "oc_a" -> loop comm env
            | "oc_b" -> loop comm env
            | "od" -> loop comm env
            | "opt" when s <> "" -> loop comm env (* ignore *)
            | "sn_a" -> loop comm env
            | "sn_b" -> loop comm env
            | _ when s = "on" -> loop (("-" ^ k) :: comm) env
            (* TODO see all cases where value <> o, *)
            | _ when s <> "" -> loop (s :: ("-" ^ k) :: comm) env
            | _ -> loop comm env))
    | [] -> comm
  in
  let get key =
    let rec find = function
      | [] -> ""
      | (k, v) :: rest ->
          if strip_spaces (decode k) = key then strip_spaces (decode v)
          else find rest
    in
    find env
  in
  let add_pnoc comm suffix =
    let fn = get ("fn_" ^ suffix) in
    let oc = get ("oc_" ^ suffix) in
    let sn = get ("sn_" ^ suffix) in
    if fn = "" && sn = "" then comm
    else
      let oc_part = match oc with "" | "0" -> "" | _ -> "." ^ oc in
      let key = fn ^ oc_part ^ " " ^ sn in
      key :: ("-pnoc_" ^ suffix) :: comm
  in
  let comm = loop [] env in
  let comm = add_pnoc comm "a" in
  let comm = add_pnoc comm "b" in
  List.rev comm

let rec list_replace k v = function
  | [] -> [ (k, v) ]
  | (k1, _) :: env when k1 = k -> (k1, v) :: env
  | kv :: env -> kv :: list_replace k v env

let conf_with_env conf k v = { conf with env = list_replace k v conf.env }

let all_db dir =
  match Sys.readdir dir with
  | exception (Sys_error _ | Unix.Unix_error _) ->
      Printf.eprintf "all_db: cannot open directory %S\n%!" dir;
      []
  | files ->
      Array.fold_left
        (fun acc f ->
          if Filename.check_suffix f ".gwb" then
            Filename.chop_suffix f ".gwb" :: acc
          else acc)
        [] files
      |> List.sort compare

let selected env =
  List.fold_right (fun (k, v) env -> if v = "on_" then k :: env else env) env []

(* [name] comes from the request: accept only a valid name of a base that
   exists in the bases directory *)
let is_existing_base name =
  Mutil.good_name name && List.mem name (all_db @@ get_bases_dir ())

(* The forms of a tool. Only their fields become options of the tool: the
   request cannot add an option that the form does not offer. *)
let forms_of_comm = function
  | "gwc" -> [ "lang/gwc.htm"; "lang/simple.htm" ]
  | "ged2gwb" -> [ "lang/ged2gwb.htm"; "lang/simple.htm" ]
  | "gwfixbase" -> [ "lang/gwfix.htm" ]
  | comm -> [ "lang/" ^ comm ^ ".htm" ]

let form_fields_cache = Hashtbl.create 17

let allowed_fields comm =
  match Hashtbl.find_opt form_fields_cache comm with
  | Some l -> l
  | None ->
      let l =
        [ "anon"; "lang"; "opt"; "o" ]
        @ List.concat_map
            (SetupCmd.form_fields ~read:Statics.read)
            (forms_of_comm comm)
      in
      Hashtbl.add form_fields_cache comm l;
      l

let allowed_env comm env =
  let allowed = allowed_fields comm in
  List.filter
    (fun (k, v) ->
      let k = strip_spaces (decode k) in
      let ok = List.mem k allowed in
      if (not ok) && strip_spaces (decode v) <> "" then
        Printf.eprintf "%s: field %S is not in its form, ignored\n%!" comm k;
      ok)
    env

let tool_args conf = parameters (allowed_env conf.comm conf.env)

let tool name args =
  SetupCmd.run
    (Command.make ~output:comm_log ~path:(!bin_dir // name)
       ~args:("-bd" :: get_bases_dir () :: args))

(* the .gw files of cleanup and merge: in the bases directory, named after
   the base, so that the confirmation page shows the very paths used *)
let tmp_dir () = get_bases_dir () // "gwsetup_tmp"
let tmp_gw b = tmp_dir () // ("gwsetup_" ^ b ^ ".gw")
let remove_gw gw = SetupCmd.[ Remove_file gw; Remove_file (gw ^ "o") ]

let cleanup_plan b =
  let old_dir = get_bases_dir () // "old" in
  let gw = tmp_gw b in
  SetupCmd.(
    [
      Mkdir (tmp_dir ());
      tool "gwu" [ b; "-o"; gw ];
      Mkdir old_dir;
      Remove_tree (old_dir // (b ^ ".gwb"));
      Rename (base_path (b ^ ".gwb"), old_dir // (b ^ ".gwb"));
      tool "gwc" [ gw; "-nofail"; "-o"; b ];
    ]
    @ remove_gw gw)

let merge_plan out bases =
  let gws = List.map (fun b -> (b, tmp_gw b)) bases in
  let rec gwc_args = function
    | [] -> []
    | [ (_, gw) ] -> [ gw ]
    | (_, gw) :: l -> gw :: "-sep" :: gwc_args l
  in
  let gwu (b, gw) =
    (* gwu exits with 1 when it only warns *)
    match tool "gwu" [ b; "-o"; gw ] with
    | SetupCmd.Run r -> SetupCmd.Run { r with ok = [ 0; 1 ] }
    | step -> step
  in
  (SetupCmd.Mkdir (tmp_dir ()) :: List.map gwu gws)
  @ [ tool "gwc" ("-f" :: "-o" :: out :: gwc_args gws) ]
  @ List.concat_map (fun (_, gw) -> remove_gw gw) gws

(* The plan of the operation [conf.comm]: what the confirmation page shows
   (%X) and what the operation runs. *)
let plan conf =
  let anon = strip_spaces (s_getenv conf.env "anon") in
  match conf.comm with
  | "gwfixbase" ->
      let args = tool_args conf in
      let args = if List.mem "-dry-run" args then args else "-apply" :: args in
      [ tool "gwfixbase" args ]
  | "ged2gwb" ->
      (* "" encloses the usual first name in the GEDCOM first names *)
      [ tool "ged2gwb" ("-fne" :: "\"\"" :: tool_args conf) ]
  | "gwc" ->
      (* -bnotes is for the next file: before the files *)
      let rec split = function
        | "-bnotes" :: v :: l ->
            let b, l = split l in
            ("-bnotes" :: v :: b, l)
        | x :: l ->
            let b, l = split l in
            (b, x :: l)
        | [] -> ([], [])
      in
      let bnotes, args = split (tool_args conf) in
      [ tool "gwc" (bnotes @ args) ]
  | "reindex" ->
      if is_existing_base anon then [ tool "gwc" [ "-reindex"; anon ] ] else []
  | ( "gwu" | "gwb2ged" | "consang" | "update_nldb" | "cache_files" | "connex"
    | "anoma" | "gwdiff" ) as comm ->
      [ tool comm (tool_args conf) ]
  | "cleanup" | "cleanup_1" ->
      if is_existing_base anon then cleanup_plan anon else []
  | "merge" | "merge_1" ->
      let out = strip_spaces (s_getenv conf.env "o") in
      let bases = List.filter is_existing_base (selected conf.env) in
      if Mutil.good_name out && List.length bases >= 2 then merge_plan out bases
      else []
  | "delete" | "delete_1" ->
      List.filter_map
        (fun (k, v) ->
          if v = "del" && is_existing_base k then
            Some (SetupCmd.Remove_tree (base_path (k ^ ".gwb")))
          else None)
        conf.env
  | _ -> []

let parse_upto lim =
  let rec loop len (strm__ : _ Stream.t) =
    match Stream.peek strm__ with
    | Some c when c = lim ->
        Stream.junk strm__;
        Buff.get len
    | Some '\\' -> (
        Stream.junk strm__;
        match Stream.peek strm__ with
        | Some '\r' ->
            Stream.junk strm__;
            (match Stream.peek strm__ with
            | Some '\n' -> Stream.junk strm__
            | _ -> ());
            loop len strm__
        | Some '\n' ->
            Stream.junk strm__;
            loop len strm__
        | Some c ->
            Stream.junk strm__;
            loop (Buff.store len c) strm__
        | None -> raise (Stream.Error "\\ at end of input"))
    | Some c -> (
        Stream.junk strm__;
        try loop (Buff.store len c) strm__
        with Stream.Failure -> raise (Stream.Error ""))
    | _ -> raise Stream.Failure
  in
  loop 0

let is_directory x =
  try (Unix.lstat x).Unix.st_kind = Unix.S_DIR
  with Unix.Unix_error (_, _, _) -> false

let server_string conf =
  let s = Header.extract_param "host: " '\r' conf.request in
  try
    let i = String.rindex s ':' in
    String.sub s 0 i
  with Not_found -> "127.0.0.1"

let referer conf = Header.extract_param "referer: " '\r' conf.request

(* this set of macros are used within translations, hence the repeat of some *)
(* like %l, %L, %P, ... and they may be different! %G  *)
(* the end of a file: its last [lines] lines within its last [bytes] bytes,
   so that a large log (gwc on a large base) is not read whole *)
let tail_file ?(bytes = 1_000_000) ?lines path =
  match open_in_bin path with
  | exception Sys_error _ -> ""
  | ic -> (
      Fun.protect ~finally:(fun () -> close_in_noerr ic) @@ fun () ->
      let len = in_channel_length ic in
      let start = max 0 (len - bytes) in
      seek_in ic start;
      let s = really_input_string ic (len - start) in
      (* drop the line cut by the seek *)
      let s =
        if start = 0 then s
        else
          match String.index_opt s '\n' with
          | Some i -> "[...]\n" ^ String.sub s (i + 1) (String.length s - i - 1)
          | None -> s
      in
      match lines with
      | None -> s
      | Some n ->
          let l = String.split_on_char '\n' s in
          let k = List.length l in
          if k <= n then s
          else String.concat "\n" (List.filteri (fun i _ -> i >= k - n) l))

let fmt_secs secs =
  if secs < 60. then Printf.sprintf "%.1f s" secs
  else
    let s = int_of_float secs in
    Printf.sprintf "%d min %02d s" (s / 60) (s mod 60)

(* the jobs: operations run in the background, see SetupCmd.Job *)
let jobs_root () = Filename.dirname comm_log // "gwsetup_jobs"

(* The confirmation pages carry a token used once: reloading the page that
   answered "Run", or a link to an operation, does not run it again. Tokens
   are files, since on Windows each request is served by a new process. *)
let tokens_dir () = jobs_root () // "tokens"

let new_token () =
  let dir = tokens_dir () in
  SetupCmd.mkdir_p dir;
  (* the tokens of the confirmation pages left for a day are dropped *)
  (match Sys.readdir dir with
  | exception Sys_error _ -> ()
  | l ->
      Array.iter
        (fun f ->
          let f = dir // f in
          match Unix.stat f with
          | st when Unix.time () -. st.Unix.st_mtime > 86400. -> (
              try Sys.remove f with Sys_error _ -> ())
          | _ -> ()
          | exception Unix.Unix_error _ -> ())
        l);
  Random.self_init ();
  let t =
    Digest.to_hex
      (Digest.string
         (Printf.sprintf "%.6f %d %d %d" (Unix.gettimeofday ()) (Unix.getpid ())
            (Random.bits ()) (Random.bits ())))
  in
  close_out (open_out_bin (dir // t));
  t

let use_token conf =
  match p_getenv conf.env "token" with
  | Some t when SetupCmd.Job.valid_id t -> (
      try
        Sys.remove (tokens_dir () // t);
        true
      with Sys_error _ -> false)
  | _ -> false

let job_status conf = function
  | SetupCmd.Job.Running _ -> transl conf "gwsetup: running"
  | SetupCmd.Job.Done { code = 0; _ } -> transl conf "gwsetup: done"
  | SetupCmd.Job.Done { code = 143; _ } -> transl conf "gwsetup: stopped"
  | SetupCmd.Job.Done _ -> transl conf "gwsetup: failed"

let job_secs = function
  | SetupCmd.Job.Running { started; _ } -> Unix.gettimeofday () -. started
  | SetupCmd.Job.Done { secs; _ } -> secs

(* %Y: what the list of the bases tells about the base [anon]: size, last
   change, date of the anomalies report, operation running on it *)
let base_info conf =
  let b = strip_spaces (s_getenv conf.env "anon") in
  if not (Mutil.good_name b) then ""
  else
    let dir = base_path (b ^ ".gwb") in
    let date t =
      let tm = Unix.localtime t in
      Printf.sprintf "%04d-%02d-%02d" (tm.tm_year + 1900) (tm.tm_mon + 1)
        tm.tm_mday
    in
    let size, mtime =
      match Sys.readdir dir with
      | exception Sys_error _ -> (0, 0.)
      | files ->
          Array.fold_left
            (fun (size, mtime) f ->
              match Unix.stat (dir // f) with
              | { Unix.st_kind = Unix.S_REG; st_size; st_mtime; _ } ->
                  (size + st_size, Float.max mtime st_mtime)
              | _ -> (size, mtime)
              | exception Unix.Unix_error _ -> (size, mtime))
            (0, 0.) files
    in
    let mb = float size /. 1048576. in
    let parts =
      (if size = 0 then []
       else [ (if mb < 1. then "< 1 MB" else Printf.sprintf "%.0f MB" mb) ])
      @ (if mtime = 0. then []
         else [ transl conf "gwsetup: modified" ^ " " ^ date mtime ])
      @
      match Unix.stat (dir // "config" // "anomalies.jsonl") with
      | st ->
          [
            Printf.sprintf
              "<a href=\"http://%s:%s/%s?w=w&amp;m=ANOMA\">%s</a> %s"
              (server_string conf) (string_of_int !gwd_port) b
              (esc (transl conf "gwsetup: anomalies"))
              (date st.Unix.st_mtime);
          ]
      | exception Unix.Unix_error _ -> []
    in
    let running =
      List.find_opt
        (fun (_, (j : SetupCmd.Job.t), st) ->
          (match st with SetupCmd.Job.Running _ -> true | _ -> false)
          && List.mem b j.bases)
        (SetupCmd.Job.list (jobs_root ()))
    in
    let parts =
      match running with
      | Some (id, _, _) ->
          parts
          @ [
              Printf.sprintf "<a href=\"job?lang=%s;id=%s\">%s</a>" conf.lang id
                (esc (transl conf "gwsetup: running"));
            ]
      | None -> parts
    in
    if parts = [] then ""
    else
      " <span class=\"gws-base-info\">("
      ^ String.concat " &middot; " parts
      ^ ")</span>"

let macro conf = function
  | '/' -> if Sys.unix then "/" else "\\"
  | 'a' -> esc @@ strip_spaces (s_getenv conf.env "anon")
  | 'A' ->
      (* see %A below *)
      let o = strip_spaces (s_getenv conf.env "o") in
      let a = strip_spaces (s_getenv conf.env "anon") in
      esc (if o <> "" then o else a)
  | 'c' -> stringify !setup_dir
  | 'd' -> conf.comm
  | 'i' -> esc @@ strip_spaces (s_getenv conf.env "i")
  | 'l' -> conf.lang
  | 'm' -> server_string conf
  | 'n' -> esc @@ referer conf
  | 'o' -> esc @@ strip_spaces (s_getenv conf.env "o")
  | 'O' ->
      esc
      @@ Filename.remove_extension
           (Filename.basename (strip_spaces (s_getenv conf.env "o")))
  | 'p' ->
      let pp_sep ppf () = Format.fprintf ppf " " in
      Format.asprintf "%a"
        (Format.pp_print_list ~pp_sep pp_stringify)
        (parameters conf.env)
  | 'q' -> Version.ver
  | 'u' -> Filename.dirname (abs_setup_dir ())
  | 'x' -> stringify !bin_dir
  | 'v' -> esc @@ strip_spaces (s_getenv conf.env "odir")
  | 'w' -> slashify @@ get_bases_dir ()
  | 'z' -> string_of_int !port
  | 'D' -> transl conf "!doc"
  | 'G' -> transl conf "!geneweb"
  | 'L' ->
      let lang = conf.lang in
      let lang_def = transl conf "!languages" in
      Translate.language_name ~sep:'|' lang lang_def
  | 'P' -> string_of_int !gwd_port
  | 'B' -> (
      let sign cls symbol tip =
        Printf.sprintf
          " <span class=\"%s\" title=\"%s\" aria-label=\"%s\">%s</span>" cls tip
          tip symbol
      in
      match
        Geneweb_db.Driver.base_format_status_of_dir
          (base_path (strip_spaces (s_getenv conf.env "anon") ^ ".gwb"))
      with
      | Current -> ""
      | Older _ ->
          sign "old-format" "&#9888;"
            (transl conf
               "old format, read-only: export with gwu then rebuild with gwc")
      | Unreadable found ->
          let tip = transl conf "cannot be read by this version of GeneWeb" in
          let tip =
            if found = "" then tip
            else tip ^ " (" ^ Geneweb_db.Dutil.printable_magic found ^ ")"
          in
          sign "unreadable-format" "&#10006;" tip)
  | '%' -> "%"
  | c -> "BAD MACRO " ^ String.make 1 c

let get_variable (strm : _ Stream.t) =
  let rec loop len =
    match Stream.peek strm with
    | Some ';' ->
        Stream.junk strm;
        Buff.get len
    | Some c ->
        Stream.junk strm;
        loop (Buff.store len c)
    | _ -> raise Stream.Failure
  in
  loop 0

let get_binding strm =
  let rec loop len =
    match Stream.peek strm with
    | Some '=' ->
        Stream.junk strm;
        let k = Buff.get len in
        (k, get_variable strm)
    | Some c ->
        Stream.junk strm;
        loop (Buff.store len c)
    | _ -> raise Stream.Failure
  in
  loop 0

let statics_read fname =
  match Statics.read fname with
  | Some content -> content
  | None -> failwith ("embedded static file not found: " ^ fname)

let nth_field s n =
  let rec loop nth i =
    let j = try String.index_from s i '|' with Not_found -> String.length s in
    if nth = n then String.sub s i (j - i)
    else if j = String.length s then s
    else loop (nth + 1) (j + 1)
  in
  loop 0 0

let cut_at_equal s =
  match String.index_opt s '=' with
  | Some i ->
      (String.sub s 0 i, String.sub s (succ i) (String.length s - succ i))
  | None -> (s, "")

let loc_read_base_env bname =
  let fname =
    if Mutil.good_name bname then
      Layout.gwf (Layout.of_bname ~mode:Layout.Detect bname)
    else ""
  in
  match open_in fname with
  | exception Sys_error _ -> []
  | ic ->
      Fun.protect
        ~finally:(fun () -> close_in ic)
        (fun () ->
          let rec loop env =
            match input_line ic with
            | exception End_of_file -> env
            | s ->
                let s =
                  if
                    String.length s >= 1
                    && Char.code s.[String.length s - 1] = 13
                  then String.sub s 0 (String.length s - 1)
                  else s
                in
                if s = "" || s.[0] = '#' then loop env
                else loop (cut_at_equal s :: env)
          in
          loop [])

let rec split_string acc s =
  if String.length s < 80 then acc ^ s
  else
    match String.index_from_opt s 70 ' ' with
    | Some i when String.length s > i + 3 ->
        split_string
          (acc ^ String.sub s 0 i ^ "\n")
          (String.sub s (i + 1) (String.length s - i - 1))
    | _ -> acc ^ s

(* the end of a file: its last [lines] lines within its last [bytes] bytes,
   so that a large log (gwc on a large base) is not read whole *)
let tail_file ?(bytes = 1_000_000) ?lines path =
  match open_in_bin path with
  | exception Sys_error _ -> ""
  | ic -> (
      Fun.protect ~finally:(fun () -> close_in_noerr ic) @@ fun () ->
      let len = in_channel_length ic in
      let start = max 0 (len - bytes) in
      seek_in ic start;
      let s = really_input_string ic (len - start) in
      (* drop the line cut by the seek *)
      let s =
        if start = 0 then s
        else
          match String.index_opt s '\n' with
          | Some i -> "[...]\n" ^ String.sub s (i + 1) (String.length s - i - 1)
          | None -> s
      in
      match lines with
      | None -> s
      | Some n ->
          let l = String.split_on_char '\n' s in
          let k = List.length l in
          if k <= n then s
          else String.concat "\n" (List.filteri (fun i _ -> i >= k - n) l))

let fmt_secs secs =
  if secs < 60. then Printf.sprintf "%.1f s" secs
  else
    let s = int_of_float secs in
    Printf.sprintf "%d min %02d s" (s / 60) (s mod 60)

(* the jobs: operations run in the background, see SetupCmd.Job *)
let jobs_root () = Filename.dirname comm_log // "gwsetup_jobs"

let job_status conf = function
  | SetupCmd.Job.Running _ -> transl conf "gwsetup: running"
  | SetupCmd.Job.Done { code = 0; _ } -> transl conf "gwsetup: done"
  | SetupCmd.Job.Done { code = 143; _ } -> transl conf "gwsetup: stopped"
  | SetupCmd.Job.Done _ -> transl conf "gwsetup: failed"

let job_secs = function
  | SetupCmd.Job.Running { started; _ } -> Unix.gettimeofday () -. started
  | SetupCmd.Job.Done { secs; _ } -> secs

(* %U: the table of the last jobs *)
let print_jobs conf print =
  match SetupCmd.Job.list (jobs_root ()) with
  | [] -> print ("<p>- " ^ esc (transl conf "gwsetup: no job") ^ "\n")
  | jobs ->
      print "<table class=\"setup\">\n";
      List.iteri
        (fun i (id, (job : SetupCmd.Job.t), st) ->
          if i < 50 then
            print
              (Printf.sprintf
                 "<tr><td><a \
                  href=\"job?lang=%s;id=%s\">%s</a></td><td>%s</td><td>%s</td><td>%s</td><td>%s</td></tr>\n"
                 conf.lang id id (esc job.comm)
                 (esc (String.concat ", " job.bases))
                 (esc (job_status conf st))
                 (fmt_secs (job_secs st))))
        jobs;
      print "</table>\n"

let rec copy_from_stream conf print strm =
  try
    while true do
      match Stream.next strm with
      | '[' ->
          let s =
            let rec loop len =
              match Stream.peek strm with
              | Some ']' ->
                  Stream.junk strm;
                  Buff.get len
              | Some c ->
                  Stream.junk strm;
                  loop (Buff.store len c)
              | _ -> Buff.get len
            in
            loop 0
          in
          (* the key may spread over several lines:
             trim each line and join with single spaces *)
          let s =
            String.concat " "
              (List.filter
                 (fun l -> l <> "")
                 (List.map String.trim (String.split_on_char '\n' s)))
          in
          let n =
            match Stream.peek strm with
            | Some ('0' .. '9' as c) ->
                Stream.junk strm;
                Char.code c - Char.code '0'
            | _ -> 0
          in
          (* translate before macro processing *)
          let s = nth_field (transl conf s) n in
          let s =
            let buf = Buffer.create (String.length s) in
            let rec loop i =
              if i >= String.length s then ()
              else if s.[i] = '%' && i + 1 < String.length s then (
                Buffer.add_string buf (macro conf s.[i + 1]);
                loop (i + 2))
              else (
                Buffer.add_char buf s.[i];
                loop (i + 1))
            in
            loop 0;
            Buffer.contents buf
          in
          print (split_string "" s)
      | '%' -> (
          let c = Stream.next strm in
          match c with
          | '(' ->
              let rec loop () =
                let _s = parse_upto '%' strm in
                let c = Stream.next strm in
                if c = ')' then () else loop ()
              in
              loop ()
          | 'b' -> for_all conf print (all_db @@ get_bases_dir ()) strm
          | 'e' ->
              print "lang=";
              print conf.lang;
              List.iter
                (fun (k, s) ->
                  if k = "opt" then ()
                  else (
                    print ";";
                    print (esc k);
                    print "=";
                    print (esc s);
                    ()))
                conf.env
          | 'f' ->
              (* see r *)
              let in_file = get_variable strm in
              let s =
                match Statics.read in_file with
                | Some content -> content
                | None -> (
                    let fname =
                      if Filename.is_relative in_file then
                        !setup_dir // "setup" // in_file
                      else in_file
                    in
                    let fname = slashify_linux_dos fname in
                    match open_in fname with
                    | exception Sys_error _ ->
                        Printf.sprintf "File %s absent" fname
                    | ic ->
                        Fun.protect
                          ~finally:(fun () -> close_in ic)
                          (fun () ->
                            really_input_string ic (in_channel_length ic)))
              in
              let in_base = strip_spaces (s_getenv conf.env "anon") in
              let benv = loc_read_base_env in_base in
              let conf = { conf with env = benv @ conf.env } in
              (* depending on when %f is called, conf may be sketchy *)
              (* conf will know bvars from basename.gwf and evars from url *)
              copy_from_stream conf print (Stream.of_string s)
          | 'c' -> print comm_log
          | 'g' ->
              (* the log of the job shown, else the one of the last
                 operation run in the foreground *)
              let log =
                match p_getenv conf.env "gws_log" with
                | Some f when f <> "" -> f
                | _ -> comm_log
              in
              print_specific_file conf print log strm
          | 'h' ->
              print "<input type=hidden name=lang value=";
              print conf.lang;
              print ">\n";
              List.iter
                (fun (k, s) ->
                  if k <> "opt" && not (String.starts_with ~prefix:"gws_" k)
                  then (
                    print "<input type=hidden name=\"";
                    print (esc k);
                    print "\" value=\"";
                    print (esc (decode s));
                    print "\">\n"))
                conf.env
          | 'j' -> print_selector conf print
          | 'k' ->
              for_all conf print
                (List.filter_map
                   (fun (k, _) -> if k = "lang" then None else Some k)
                   conf.env)
                strm
          | 'l' -> print conf.lang
          | 'r' -> print_specific_file conf print (!setup_dir // "gwd.arg") strm
          | 's' -> for_all conf print (selected conf.env) strm
          | 't' -> print_if conf print (not Sys.unix) strm
          | 'v' ->
              let out = strip_spaces (s_getenv conf.env "o") in
              let bd =
                let s = strip_spaces (s_getenv conf.env "bd") in
                if s = "" then get_bases_dir () else s
              in
              let base = bd // out in
              print_if conf print (Sys.file_exists (base ^ ".gwb")) strm
          | 'z' -> print (string_of_int !port)
          | ('A' .. 'Z' | '0' .. '9') as c -> (
              match c with
              | 'A' -> print (macro conf 'A')
              | 'B' -> print (macro conf 'B')
              | 'Y' -> print (base_info conf)
              | 'C' | 'E' -> (
                  let k, v = get_binding strm in
                  match p_getenv conf.env k with
                  | Some x ->
                      if x = v then
                        print (if c = 'C' then " checked" else " selected")
                  | None -> ())
              | 'D' -> print (transl conf "!doc")
              (* | 'F' see 'V' *)
              | 'G' ->
                  let fname = Sys.getcwd () // "gwsetup.log" in
                  print ("File: " ^ fname ^ "\n");
                  print_specific_file_tail conf print fname strm
              | 'H' ->
                  (* print the content of -o filename, prepend bname *)
                  let outfile = strip_spaces (s_getenv conf.env "o") in
                  let bname = strip_spaces (s_getenv conf.env "anon") in
                  let outfile =
                    if bname <> "" then
                      slashify_linux_dos bname ^ ".gwb" ^ outfile
                    else outfile
                  in
                  let outfile =
                    if outfile = "" then "" else base_path outfile
                  in
                  print_specific_file conf print outfile strm
              | 'I' ->
                  (* %Ivar;value;{var = value part|false part} *)
                  (* var is a evar from url or a bvar from basename.gwf if anon is defined *)
                  let k1 = get_variable strm in
                  let k2 = get_variable strm in
                  let in_base = p_getenv conf.env "anon" in
                  let env =
                    match in_base with
                    | Some in_base ->
                        loc_read_base_env (strip_spaces in_base) @ conf.env
                    | None -> conf.env
                  in
                  print_if_else conf print (s_getenv env k1 = k2) strm
              | 'J' ->
                  (* %Jvar;value;{var = value part|false part} *)
                  (* var and value may contain %m macros *)
                  let k1 = parse_upto ';' strm in
                  let s1 = ref "" in
                  let _ =
                    copy_from_stream conf
                      (fun k -> s1 := !s1 ^ k)
                      (Stream.of_string k1)
                  in
                  let k1 = !s1 in
                  let k2 = parse_upto ';' strm in
                  let s2 = ref "" in
                  let _ =
                    copy_from_stream conf
                      (fun k -> s2 := !s2 ^ k)
                      (Stream.of_string k2)
                  in
                  let k2 = !s2 in
                  print_if_else conf print (k1 = k2) strm
              | 'K' ->
                  (* print the name of -o filename, prepend bname or -o1 filename *)
                  let outfile1 = strip_spaces (s_getenv conf.env "o") in
                  let bname = strip_spaces (s_getenv conf.env "anon") in
                  let outfile2 = strip_spaces (s_getenv conf.env "o1") in
                  let outfile =
                    if outfile2 <> "" then outfile2
                    else if bname <> "" then (bname ^ ".gwb") // outfile1
                    else outfile1
                  in
                  print (esc outfile)
              | 'L' ->
                  let lang = get_variable strm in
                  let lang_def = transl conf "!languages" in
                  print (Translate.language_name ~sep:'|' lang lang_def)
              | 'O' ->
                  let fname =
                    Filename.remove_extension
                      (Filename.basename (strip_spaces (s_getenv conf.env "o")))
                  in
                  let fname = slashify_linux_dos fname in
                  print (esc fname)
              | 'P' -> print (string_of_int !gwd_port)
              | 'V' | 'F' -> (
                  let k = get_variable strm in
                  match p_getenv conf.env k with
                  | Some v -> print (esc v)
                  | None -> ())
              | 'W' -> print (gwsetup_config ())
              | 'U' -> print_jobs conf print
              | 'T' ->
                  print "<input type=\"hidden\" name=\"token\" value=\"";
                  print (new_token ());
                  print "\">"
              | 'X' ->
                  (* the commands the operation will run, as it runs them *)
                  List.iter
                    (fun step ->
                      print "     $ ";
                      print (esc (SetupCmd.string_of_step step));
                      print "\n")
                    (plan conf)
              | _ -> (
                  match p_getenv conf.env (String.make 1 c) with
                  | Some v -> (
                      match Stream.peek strm with
                      | Some '{' ->
                          Stream.junk strm;
                          let s = parse_upto '}' strm in
                          print "\"";
                          print s;
                          print "\"";
                          if v = s then print " selected"
                      | Some '[' ->
                          Stream.junk strm;
                          let s = parse_upto ']' strm in
                          print "\"";
                          print s;
                          print "\"";
                          if v = s then print " checked"
                      | _ -> print (esc (strip_spaces v)))
                  | None -> print ("BAD MACRO 2" ^ String.make 1 c)))
          | c -> print (macro conf c))
      | c -> print (String.make 1 c)
    done
  with Stream.Failure -> ()

(* print the file as text, escaped: a log is not a template, its [ and %
   are not translations nor macros; the template between braces is printed
   when the file is absent or empty *)
and print_specific_file ?tail conf print fname strm =
  match Stream.next strm with
  | '{' ->
      let s = parse_upto '}' strm in
      let content = tail_file ?lines:tail fname in
      if content = "" then copy_from_stream conf print (Stream.of_string s)
      else print (esc content)
  | _ -> ()

and print_specific_file_tail conf print fname strm =
  print_specific_file ~tail:200 conf print fname strm

and print_selector conf print =
  let sel =
    try getenv conf.env "sel"
    with Not_found -> (
      try Sys.getenv "HOME" with Not_found -> Sys.getcwd ())
  in
  let list =
    let sel =
      if
        (not Sys.unix)
        && String.length sel = 3
        && sel.[1] = ':'
        && sel.[2] = '\\'
      then sel ^ "."
      else sel
    in
    try
      let dh = Unix.opendir sel in
      Fun.protect
        ~finally:(fun () -> Unix.closedir dh)
        (fun () ->
          let rec loop list =
            match try Some (Unix.readdir dh) with End_of_file -> None with
            | Some x ->
                let list =
                  if x = ".." then x :: list
                  else if String.length x > 0 && x.[0] = '.' then list
                  else x :: list
                in
                loop list
            | None -> List.sort compare list
          in
          loop [])
    with Unix.Unix_error (_, _, _) -> [ ".." ]
  in
  print "<pre>\n";
  print "     ";
  print "<input type=hidden name=anon value=\"";
  print (esc sel);
  print "\">";
  print (esc sel);
  let list =
    List.map
      (fun x ->
        let d =
          if x = ".." then
            if Sys.unix then Filename.dirname sel
            else if sel.[String.length sel - 1] <> '\\' then
              Filename.dirname sel ^ "\\"
            else Filename.dirname sel
          else sel // x
        in
        let x = if is_directory d then x // "" else x in
        (d, x))
      list
  in
  let max_len =
    List.fold_left (fun max_len (_, x) -> max max_len (String.length x)) 0 list
  in
  let min_interv = 2 in
  let line_len = 72 in
  let n_by_line = max 1 ((line_len + min_interv) / (max_len + min_interv)) in
  let newline () = print "\n" in
  newline ();
  (let rec loop i = function
     | (d, x) :: list ->
         print "<a class=\"j\" href=\"";
         print conf.comm;
         print "?lang=";
         print conf.lang;
         print ";";
         List.iter
           (fun (k, v) ->
             if k <> "sel" && k <> "body_prop" then (
               print (esc k);
               print "=";
               print (esc v);
               print ";"))
           conf.env;
         print "sel=";
         print (encode d);
         print "\">";
         print (esc x);
         print "</a>";
         if i = n_by_line then (
           newline ();
           loop 1 list)
         else if list = [] then newline ()
         else (
           print (String.make (max_len + 2 - String.length x) ' ');
           loop (i + 1) list)
     | [] -> print "\n"
   in
   loop 1 list);
  print "</pre>\n"

and print_if conf print cond strm =
  match Stream.next strm with
  | '{' ->
      let s = parse_upto '}' strm in
      if cond then copy_from_stream conf print (Stream.of_string s)
  | _ -> ()

and print_if_else conf print cond strm =
  match Stream.next strm with
  | '{' ->
      let s1 = parse_upto '|' strm in
      let s2 = parse_upto '}' strm in
      if cond then copy_from_stream conf print (Stream.of_string s1)
      else copy_from_stream conf print (Stream.of_string s2)
  | _ -> ()

and for_all conf print list strm =
  match Stream.next strm with
  | '{' ->
      let s_exist = parse_upto '|' strm in
      let s_empty = parse_upto '}' strm in
      let eol =
        match Stream.peek strm with
        | Some '\\' ->
            Stream.junk strm;
            false
        | _ -> true
      in
      if list <> [] then
        List.iter
          (fun db ->
            let conf = conf_with_env conf "anon" db in
            copy_from_stream conf print (Stream.of_string s_exist);
            if eol then print "\n")
          list
      else (
        copy_from_stream conf print (Stream.of_string s_empty);
        if eol then print "\n")
  | _ -> ()

let print_file bname conn conf =
  let printer_conf = printer_conf conn in
  match Statics.read ("lang/" ^ bname) with
  | Some content ->
      Output.status printer_conf Code.OK;
      Output.header printer_conf "Content-type: text/html; charset=%s"
        (charset conf);
      copy_from_stream conf
        (Output.print_sstring printer_conf)
        (Stream.of_string content);
      trailer conn conf
  | None ->
      let title _ = Output.print_sstring printer_conf "Error" in
      header conn conf title;
      Output.printf printer_conf "<ul><li>Unknown page \"%s\".</ul>\n" bname;
      trailer conn conf

let set_env conf k v = conf_with_env conf k (encode v)

(* the result pages result_ok.htm and result_err.htm show the block of
   [kind]; [ran] is the plan run and its duration in seconds *)
let result_title = function
  | "base" -> "Database created"
  | "anoma" -> "Anomalies analysed"
  | "connex_notes" | "connex_file" | "connex_log" ->
      "Connected components identified"
  | "gwdiff" -> "Differences computed"
  | "delete" -> "Databases deleted"
  | "failed" | "conflict" -> "error"
  | "missing" -> "Missing name"
  | "name" -> "Incorrect name"
  | "unknown" -> "Unknown file"
  | "outdated" -> "Page outdated"
  | _ -> "Operation completed"

let print_result ?ran ~error kind conn conf =
  let conf = set_env conf "gws_kind" kind in
  let conf = set_env conf "gws_title" (transl conf (result_title kind)) in
  let conf = if error then set_env conf "gws_error" "on" else conf in
  let conf =
    match ran with
    | None -> conf
    | Some (plan, secs) ->
        let cmds =
          List.map (fun st -> "$ " ^ SetupCmd.string_of_step st) plan
        in
        let conf = set_env conf "gws_ran" "on" in
        let conf = set_env conf "gws_cmds" (String.concat "\n" cmds) in
        let conf = set_env conf "gws_time" (fmt_secs secs) in
        if error then set_env conf "gws_open" " open" else conf
  in
  print_file (if error then "result_err.htm" else "result_ok.htm") conn conf

let ok_page ?ran kind = print_result ?ran ~error:false kind
let err_page ?ran kind = print_result ?ran ~error:true kind

let error str conn conf =
  let printer_conf = printer_conf conn in
  header conn conf (fun _ ->
      Output.print_sstring printer_conf "Incorrect request");
  Output.printf printer_conf "<em>%s</em>\n" (esc (String.capitalize_ascii str));
  trailer conn conf

let infer_rc conf status =
  if (not Sys.unix) && (not @@ Command.is_failure status) then
    let rc =
      match p_getenv conf.env "o" with
      | Some out_file ->
          if Sys.file_exists (base_path out_file ^ ".gwb") then 0 else 2
      | _ -> 0
    in
    Unix.WEXITED rc
  else status

let execute conf plan = SetupCmd.execute ~check:(infer_rc conf) plan

(* execute the plan; returns its status, the steps not run, and what the
   result page shows of the run *)
let timed_execute conf plan =
  let t0 = Unix.gettimeofday () in
  let st, rest = execute conf plan in
  (st, rest, (plan, Unix.gettimeofday () -. t0))

(* the bases an operation reads or writes: two jobs on one base cannot run
   together *)
let job_bases conf =
  List.filter Mutil.good_name
    (strip_spaces (s_getenv conf.env "anon")
    :: strip_spaces (s_getenv conf.env "o")
    :: selected conf.env)
  |> List.sort_uniq compare

(* what the result page of a job shows, from its request *)
let result_of_job (job : SetupCmd.Job.t) conf =
  match job.kind with
  | ("gwu" | "gwb2ged") as kind ->
      let o = strip_spaces (s_getenv conf.env "o") in
      let odir = strip_spaces (s_getenv conf.env "odir") in
      (* a relative -o is relative to -bd *)
      let conf = set_env conf "gws_file" (base_path o) in
      let conf = conf_with_env conf "o" (Filename.basename o) in
      ((if kind = "gwu" && odir <> "" then "gwu_odir" else kind), conf)
  | "base" ->
      (* gwc computes the consanguinities only with -cg *)
      let todo =
        job.comm <> "gwc" || strip_spaces (s_getenv conf.env "cg") <> "on"
      in
      ("base", if todo then set_env conf "gws_consang" "todo" else conf)
  | kind -> (kind, conf)

(* the page of a job: its progress while it runs, then its result *)
let job_page conn conf =
  let id = strip_spaces (s_getenv conf.env "id") in
  let dir = jobs_root () // id in
  match if SetupCmd.Job.valid_id id then SetupCmd.Job.load dir else None with
  | None -> err_page "outdated" conn conf
  | Some job -> (
      let jconf = { conf with comm = job.comm; env = job.env } in
      let jconf = set_env jconf "gws_log" (SetupCmd.Job.log dir) in
      let jconf = conf_with_env jconf "id" id in
      match SetupCmd.Job.state dir with
      | SetupCmd.Job.Running { step; started; _ } as st ->
          let cmds =
            List.mapi
              (fun i s ->
                (if i < step then "  \u{2713} "
                 else if i = step then "\u{25b6} "
                 else "    ")
                ^ SetupCmd.string_of_step s)
              job.plan
          in
          let jconf = set_env jconf "gws_title" (job_status conf st) in
          let jconf = set_env jconf "gws_cmds" (String.concat "\n" cmds) in
          let jconf =
            set_env jconf "gws_step"
              (Printf.sprintf "%d/%d" (step + 1) (List.length job.plan))
          in
          let jconf =
            set_env jconf "gws_time"
              (fmt_secs (Unix.gettimeofday () -. started))
          in
          let jconf =
            set_env jconf "gws_tail"
              (tail_file ~bytes:65536 ~lines:40 (SetupCmd.Job.log dir))
          in
          let jconf =
            set_env jconf "gws_bases" (String.concat ", " job.bases)
          in
          let jconf =
            match SetupCmd.Job.progress dir with
            | Some (label, d, t) when t > 0 ->
                let pct = min 100 (100 * d / t) in
                let jconf = set_env jconf "gws_pct" (string_of_int pct) in
                set_env jconf "gws_progress"
                  (Printf.sprintf "%s %d %%" label pct)
            | Some (label, _, _) when label <> "" ->
                set_env jconf "gws_progress" label
            | _ -> jconf
          in
          (* reload the job by its address: the page may answer a POST *)
          let jconf =
            set_env jconf "gws_refresh"
              (Printf.sprintf "3;url=job?lang=%s;id=%s" conf.lang id)
          in
          print_file "job.htm" conn jconf
      | SetupCmd.Job.Done { code; secs; _ } ->
          let ran = (job.plan, secs) in
          if code = 0 then
            let kind, jconf = result_of_job job jconf in
            ok_page ~ran kind conn jconf
          else if code = 143 then err_page ~ran "stopped" conn jconf
          else err_page ~ran "failed" conn jconf)

let job_stop conn conf =
  let id = strip_spaces (s_getenv conf.env "id") in
  if SetupCmd.Job.valid_id id then (
    Printf.eprintf "job %s: stopped\n%!" id;
    SetupCmd.Job.stop (jobs_root () // id));
  job_page conn conf

let jobs conn conf = print_file "jobs.htm" conn conf

(* run [plan] in the background (see SetupCmd.Job) and show its page; the
   result page of [kind] follows when it ends *)
let launch ?(rescue = []) kind conn conf plan =
  let bases = job_bases conf in
  let busy =
    List.find_opt
      (fun (_, (j : SetupCmd.Job.t), st) ->
        (match st with SetupCmd.Job.Running _ -> true | _ -> false)
        && List.exists (fun b -> List.mem b j.bases) bases)
      (SetupCmd.Job.list (jobs_root ()))
  in
  match busy with
  | Some (id, _, _) -> err_page "busy" conn (set_env conf "gws_job" id)
  | None ->
      (* the operations that build a base: on Windows the base tells
         whether the last tool succeeded *)
      let win_out =
        if kind <> "base" then None
        else
          let o = strip_spaces (s_getenv conf.env "o") in
          let b =
            if o <> "" then o else strip_spaces (s_getenv conf.env "anon")
          in
          Some (base_path (b ^ ".gwb"))
      in
      let job =
        {
          SetupCmd.Job.comm = conf.comm;
          env = conf.env;
          kind;
          bases;
          plan;
          rescue;
          win_out;
        }
      in
      SetupCmd.Job.prune (jobs_root ());
      let id, dir = SetupCmd.Job.create ~root:(jobs_root ()) job in
      Printf.eprintf "job %s: started\n%!" id;
      SetupCmd.Job.launch ~exe:Sys.executable_name dir;
      job_page conn (conf_with_env conf "id" id)

(* run the plan of the operation in the background *)
let run_plan kind conn conf =
  match plan conf with
  | [] -> err_page "missing" conn conf
  | plan -> launch kind conn conf plan

let out_name_of_ged in_file =
  let f = Filename.basename in_file in
  if Filename.check_suffix f ".ged" then Filename.chop_suffix f ".ged"
  else if Filename.check_suffix f ".GED" then Filename.chop_suffix f ".GED"
  else f

let out_name_of_gw in_file =
  let f = Filename.basename in_file in
  if Filename.check_suffix f ".gw" then Filename.chop_suffix f ".gw"
  else if Filename.check_suffix f ".GW" then Filename.chop_suffix f ".GW"
  else f

let basename s =
  let rec loop i =
    if i < 0 then s
    else
      match s.[i] with
      | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '.' -> loop (i - 1)
      | _ -> String.sub s (i + 1) (String.length s - i - 1)
  in
  loop (String.length s - 1)

let setup_gen conn conf =
  match p_getenv conf.env "v" with
  | Some fname -> print_file (basename fname) conn conf
  | _ -> error "request needs \"v\" parameter" conn conf

let simple conn conf =
  let ged =
    match p_getenv conf.env "anon" with Some f -> strip_spaces f | None -> ""
  in
  let ged =
    if Filename.check_suffix (String.lowercase_ascii ged) ".ged" then ged
    else ""
  in
  let out_file =
    match p_getenv conf.env "o" with Some f -> strip_spaces f | _ -> ""
  in
  let out_file =
    if ged = "" then out_file
    else if out_file = "" then out_name_of_ged ged
    else out_file
  in
  let env = list_replace "anon" ged conf.env in
  let conf =
    {
      comm = (if ged = "" then "gwc" else "ged2gwb");
      env = list_replace "o" out_file env;
      lang = conf.lang;
      request = conf.request;
      lexicon = conf.lexicon;
    }
  in
  if ged <> "" && not (Sys.file_exists ged) then err_page "unknown" conn conf
  else if out_file = "" then err_page "missing" conn conf
  else if not (Mutil.good_name out_file) then err_page "name" conn conf
  else print_file "create.htm" conn conf

let gwc_or_ged2gwb out_name_of_in_name conn conf =
  let fname =
    match p_getenv conf.env "fname" with Some f -> strip_spaces f | None -> ""
  in
  let in_file =
    match p_getenv conf.env "anon" with Some f -> strip_spaces f | None -> ""
  in
  let in_file =
    if fname = "" then in_file
    else in_file ^ (if Sys.unix then "/" else "\\") ^ fname
  in
  let conf = conf_with_env conf "anon" in_file in
  let out_file =
    match p_getenv conf.env "o" with Some f -> strip_spaces f | _ -> ""
  in
  let out_file =
    if out_file = "" then out_name_of_in_name in_file else out_file
  in
  (* clean up env *)
  let conf = conf_with_env conf "body_prop" "" in
  let conf = conf_with_env conf "fname" "" in
  let conf = conf_with_env conf "o" out_file in
  if in_file = "" || out_file = "" then err_page "missing" conn conf
  else if (not (Sys.file_exists in_file)) && not (String.contains fname '*')
  then err_page "unknown" conn conf
  else if not (Mutil.good_name out_file) then err_page "name" conn conf
  else print_file "create.htm" conn conf

(* -nofail is a checkbox of gwc.htm, checked by default *)
let gwc_check conn conf = gwc_or_ged2gwb out_name_of_gw conn conf
let ged2gwb_check conf = gwc_or_ged2gwb out_name_of_ged conf

(* the .gwo files are removed by gwc itself with -gwo, a checkbox of gwc.htm *)
let gwc = run_plan "base"
let gwdiff_check conn conf = print_file "confirm.htm" conn conf
let gwdiff = run_plan
let gwfixbase_check = print_file "confirm.htm"
let gwfixbase = run_plan

let cache_files_check conn conf =
  let in_base =
    match p_getenv conf.env "anon" with Some f -> strip_spaces f | None -> ""
  in
  if in_base = "" then err_page "missing" conn conf
  else print_file "confirm.htm" conn conf

let cache_files = run_plan
let connex_check conn conf = print_file "confirm.htm" conn conf

(* anoma checks an existing base and writes its anomalies report, which gwd
   shows with m=ANOMA (gwc and ged2gwb write it themselves while building) *)
let anoma = run_plan

(* connex writes into the notes of the base (-o /notes_d/connex.txt, see
   parameters) or into a file *)
let connex conn conf =
  let kind =
    match strip_spaces (s_getenv conf.env "o") with
    | "/notes_d/connex.txt" -> "connex_notes"
    | "choice" -> "connex_file"
    | _ -> "connex_log"
  in
  run_plan kind conn conf

let gwu_or_gwb2ged_check suffix conn conf =
  let in_file =
    match p_getenv conf.env "anon" with Some f -> strip_spaces f | None -> ""
  in
  let od =
    match p_getenv conf.env "od" with
    | Some f -> Filename.basename (strip_spaces f)
    | None -> ""
  in
  let out_file =
    match p_getenv conf.env "o" with
    | Some f -> Filename.basename (strip_spaces f)
    | None -> ""
  in
  let odir =
    if od = "odir" then
      match p_getenv conf.env "odir" with
      | Some f -> Filename.basename (strip_spaces f)
      | None -> ""
    else ""
  in
  let out_file =
    if out_file = "" || out_file = Filename.current_dir_name then
      in_file ^ suffix
    else if Filename.check_suffix out_file suffix then out_file
    else if Filename.check_suffix out_file (String.uppercase_ascii suffix) then
      out_file
    else out_file ^ suffix
  in
  let conf = conf_with_env conf "od" "" in
  let conf = conf_with_env conf "odir" odir in
  let conf = conf_with_env conf "o" out_file in
  if in_file = "" then err_page "missing" conn conf
  else print_file "confirm.htm" conn conf

(* the file written is shown by [result_of_job] *)
let gwb2ged_or_gwu_1 = run_plan
let gwu_check = gwu_or_gwb2ged_check ".gw"
let gwu = gwb2ged_or_gwu_1 "gwu"
let gwb2ged_check = gwu_or_gwb2ged_check ".ged"
let gwb2ged = gwb2ged_or_gwu_1 "gwb2ged"

let check_anon_base conn conf =
  let in_f =
    match p_getenv conf.env "anon" with Some f -> strip_spaces f | None -> ""
  in
  if in_f = "" then err_page "missing" conn conf
  else print_file "confirm.htm" conn conf

let consang_check = check_anon_base
let update_nldb_check = check_anon_base

let bad_base_name name conn conf =
  err_page "name" conn { conf with env = ("o", name) :: conf.env }

let cleanup conn conf =
  let in_base =
    match p_getenv conf.env "anon" with Some f -> strip_spaces f | None -> ""
  in
  let conf = { conf with comm = "cleanup" } in
  if in_base = "" then err_page "missing" conn conf
  else if not (is_existing_base in_base) then bad_base_name in_base conn conf
  else print_file "cleanup1.htm" conn conf

let cleanup_1 conn conf =
  let in_base = strip_spaces (s_getenv conf.env "anon") in
  if not (is_existing_base in_base) then bad_base_name in_base conn conf
  else
    let gwb = base_path (in_base ^ ".gwb") in
    let saved = get_bases_dir () // "old" // (in_base ^ ".gwb") in
    let gw = tmp_gw in_base in
    let plan = cleanup_plan in_base in
    (* the rebuild by gwc is the step before the removal of the .gw: if it
       fails, the original base is put back from old/ *)
    let gwc_step = List.length plan - List.length (remove_gw gw) - 1 in
    let rescue =
      SetupCmd.
        [
          (Some gwc_step, [ Remove_tree gwb; Rename (saved, gwb) ]);
          (None, remove_gw gw);
        ]
    in
    launch ~rescue "base" conn conf plan

let rec check_new_names l1 l2 conn conf =
  match (l1, l2) with
  | (k, v) :: l, x :: m ->
      if k <> x then (
        Printf.eprintf "Mismatch: k (%s) <> x (%s)\n" k x;
        flush stderr;
        err_page "outdated" conn conf;
        raise Exit)
      else if not (Mutil.good_name v) then (
        let conf = { conf with env = ("o", v) :: conf.env } in
        Printf.eprintf "Bad name: (%s)\n" v;
        flush stderr;
        err_page "name" conn conf;
        raise Exit)
      else check_new_names l m conn conf
  | [], [] -> ()
  | _ ->
      Printf.eprintf "Bad exit (l1:%d, l2:%d)\n" (List.length l1)
        (List.length l2);
      flush stderr;
      err_page "outdated" conn conf;
      raise Exit

let rec check_rename_conflict l conn conf =
  match l with
  | x :: l ->
      if List.mem x l then (
        let conf = { conf with env = ("o", x) :: conf.env } in
        err_page "conflict" conn conf;
        raise Exit)
      else check_rename_conflict l conn conf
  | [] -> ()

(* the pairs (base, new name) of the form rename.htm, in its order *)
let rename_pairs conf =
  List.filter_map
    (fun (k, v) ->
      if k = "lang" || String.starts_with ~prefix:"gws_" k then None
      else Some (k, strip_spaces (decode v)))
    conf.env

(* first step: check the new names and show what will be renamed *)
let rename conn conf =
  let rename_list = rename_pairs conf in
  try
    check_new_names rename_list (all_db @@ get_bases_dir ()) conn conf;
    check_rename_conflict (snd (List.split rename_list)) conn conf;
    match List.filter (fun (k, v) -> k <> v) rename_list with
    | [] -> err_page "missing" conn conf
    | changed ->
        let lines = List.map (fun (k, v) -> k ^ " \u{2192} " ^ v) changed in
        let conf = set_env conf "gws_renames" (String.concat "\n" lines) in
        print_file "rename_1.htm" conn conf
  with Exit -> ()

let rename_1 conn conf =
  GWPARAM.init ();
  flush stderr;
  let rename_list = rename_pairs conf in
  let t0 = Unix.gettimeofday () in
  (* the renamings done, for the result page *)
  let renamed = ref [] in
  let rename_path src dst =
    try
      Sys.rename src dst;
      renamed := SetupCmd.Rename (src, dst) :: !renamed
    with Sys_error msg ->
      raise (Sys_error (Printf.sprintf "%s -> %s: %s" src dst msg))
  in
  let rename_cnt_files k v =
    (* we assume that etc/bname/cache has been renamed *)
    let dir = Layout.cnt (Layout.of_bname ~mode:Layout.Detect v) in
    Printf.eprintf "Rename cnt files in %s\n" dir;
    flush stderr;
    let files = if Sys.file_exists dir then Sys.readdir dir else [||] in
    Array.iter
      (fun filename ->
        let k1 = k ^ "_" in
        let new_name =
          if Util.starts_with filename k1 then
            Some
              (v ^ "_"
              ^ String.sub filename (String.length k1)
                  (String.length filename - String.length k1))
          else if Filename.remove_extension filename = k then
            Some (v ^ Filename.extension filename)
          else None
        in
        Option.iter
          (fun new_name -> rename_path (dir // filename) (dir // new_name))
          new_name)
      files
  in
  try
    check_new_names rename_list (all_db @@ get_bases_dir ()) conn conf;
    check_rename_conflict (snd (List.split rename_list)) conn conf;
    List.iter
      (fun (k, v) ->
        if k <> v then begin
          Printf.eprintf "Start renaming (%s -> %s)\n" k v;
          flush stderr;
          try
            if Mutil.good_name k && GWPARAM.is_reorg_base k then (
              rename_path (base_path (k ^ ".gwb")) (base_path (v ^ ".gwb"));
              let config = base_path (v ^ ".gwb") // "config" in
              rename_path (config // (k ^ ".gwf")) (config // (v ^ ".gwf")))
            else begin
              if Sys.file_exists (base_path (k ^ ".gwb")) then
                rename_path (base_path (k ^ ".gwb")) (base_path (v ^ ".gwb"));
              if Sys.file_exists (base_path (k ^ ".gwf")) then
                rename_path (base_path (k ^ ".gwf")) (base_path (v ^ ".gwf"));
              if Sys.file_exists (base_path ("etc" // k)) then
                rename_path (base_path ("etc" // k)) (base_path ("etc" // v));
              if Sys.file_exists (base_path ("src" // k)) then
                rename_path (base_path ("src" // k)) (base_path ("src" // v));
              if Sys.file_exists (base_path ("images" // k)) then
                rename_path
                  (base_path ("images" // k))
                  (base_path ("images" // v))
            end;
            rename_cnt_files k v
          with Sys_error msg ->
            let msg =
              Printf.sprintf "Error renaming %s to %s: %s\n%s" k v msg
                (if Sys.win32 then
                   "A window of the Windows Explorer opened on this base may \
                    lock it: close it and retry.\n"
                 else "")
            in
            prerr_string msg;
            flush stderr;
            Out_channel.with_open_text comm_log (fun oc -> output_string oc msg);
            err_page "failed" conn conf;
            raise Exit
        end)
      rename_list;
    let ran = (List.rev !renamed, Unix.gettimeofday () -. t0) in
    let conf = set_env conf "gws_list" "on" in
    ok_page ~ran "rename" conn conf
  with
  | Exit ->
      Printf.eprintf "Failed renaming\n";
      flush stderr
  | Sys_error msg ->
      Printf.eprintf "System error during renaming: %s\n" msg;
      flush stderr;
      err_page "failed" conn conf

let delete conn conf = print_file "delete_1.htm" conn conf

(* the plan removes only existing bases, named by a valid base name: the
   keys come from the request and could otherwise name any directory *)
let delete_1 conn conf =
  List.iter
    (fun (k, v) ->
      if v = "del" && not (is_existing_base k) then
        Printf.eprintf "delete: refused %S (not a base)\n%!" k)
    conf.env;
  let deleted =
    List.filter_map
      (fun (k, v) -> if v = "del" && is_existing_base k then Some k else None)
      conf.env
  in
  let st, _, ran = timed_execute conf (plan conf) in
  let conf = set_env conf "gws_deleted" (String.concat ", " deleted) in
  let conf = set_env conf "gws_list" "on" in
  if Command.is_failure st then err_page ~ran "failed" conn conf
  else ok_page ~ran "delete" conn conf

let merge conn conf =
  let out_file =
    match p_getenv conf.env "o" with Some f -> strip_spaces f | _ -> ""
  in
  let conf = { conf with comm = "merge" } in
  let bases = selected conf.env in
  if out_file = "" || List.length bases < 2 then err_page "missing" conn conf
  else if not (Mutil.good_name out_file) then err_page "name" conn conf
  else
    match List.find_opt (fun b -> not (is_existing_base b)) bases with
    | Some b -> bad_base_name b conn conf
    | None -> print_file "merge_1.htm" conn conf

let merge_1 conn conf =
  let out_file = strip_spaces (s_getenv conf.env "o") in
  let bases = selected conf.env in
  Printf.eprintf "merge bases: %s -> %s\n%!" (String.concat ", " bases) out_file;
  match plan conf with
  | [] -> err_page "missing" conn conf
  | p ->
      (* on failure, remove the .gw files the steps not run left *)
      let rescue =
        [
          ( None,
            List.concat_map
              (fun b -> remove_gw (tmp_gw b))
              (List.filter is_existing_base bases) );
        ]
      in
      launch ~rescue "base" conn conf p

let ged2gwb = run_plan "base"
let consang = run_plan
let update_nldb = run_plan

let print_typed_file conn conf typ fname =
  let printer_conf = printer_conf conn in
  match Statics.read fname with
  | Some content ->
      Output.status printer_conf Code.OK;
      Output.header printer_conf "Content-type: %s" typ;
      Output.header printer_conf "Content-length: %d" (String.length content);
      Output.printf printer_conf "%s" content
  | None ->
      let title _ = Output.print_sstring printer_conf "Error" in
      header conn conf title;
      Output.print_sstring printer_conf "<ul><li>";
      Output.print_sstring printer_conf "Cannot access file \"";
      Output.print_string printer_conf (Util.escape_html fname);
      Output.print_sstring printer_conf "\".</ul>";
      trailer conn conf;
      raise Exit

let raw_file fname conn conf =
  let typ =
    if Filename.check_suffix fname ".png" then "image/png"
    else if Filename.check_suffix fname ".jpg" then "image/jpeg"
    else if Filename.check_suffix fname ".gif" then "image/gif"
    else if Filename.check_suffix fname ".css" then "text/css"
    else "text/html"
  in
  print_typed_file conn conf typ fname

(* an operation runs only with the token of its confirmation page (%T),
   used once; the token is no option of the tool *)
let with_token run_fn conn conf =
  if use_token conf then
    run_fn conn { conf with env = List.remove_assoc "token" conf.env }
  else err_page "outdated" conn conf

let with_opt_check check_fn run_fn conn conf =
  match p_getenv conf.env "opt" with
  | Some "check" -> check_fn conn conf
  | _ -> with_token run_fn conn conf

let setup_comm_ok s =
  match s with
  | "gwsetup" -> setup_gen
  | "simple" -> simple
  | "cleanup" -> cleanup
  | "cleanup_1" -> with_token cleanup_1
  | "rename" -> rename
  | "rename_1" -> with_token rename_1
  | "job" -> job_page
  | "job_stop" -> job_stop
  | "jobs" -> jobs
  | "delete" -> delete
  | "delete_1" -> with_token delete_1
  | "merge" -> merge
  | "merge_1" -> with_token merge_1
  | "gwc" -> with_opt_check gwc_check gwc
  | "gwu" -> with_opt_check gwu_check gwu
  | "ged2gwb" -> with_opt_check ged2gwb_check ged2gwb
  | "gwb2ged" -> with_opt_check gwb2ged_check gwb2ged
  | "consang" -> with_opt_check consang_check (consang "update")
  | "update_nldb" -> with_opt_check update_nldb_check (update_nldb "update")
  | "cache_files" -> with_opt_check cache_files_check (cache_files "update")
  | "connex" -> with_opt_check connex_check connex
  | "anoma" -> with_opt_check cache_files_check (anoma "anoma")
  | "gwdiff" -> with_opt_check gwdiff_check (gwdiff "gwdiff")
  | "gwfixbase" -> with_opt_check gwfixbase_check (gwfixbase "update")
  | "reindex" -> with_opt_check cache_files_check (run_plan "update")
  | x ->
      if
        String.starts_with ~prefix:"doc/" x
        || String.starts_with ~prefix:"images/" x
        || String.starts_with ~prefix:"css/" x
      then raw_file x
      else error ("bad command: \"" ^ x ^ "\"")

let setup_comm comm conn conf =
  match p_getenv conf.env "cancel" with
  | Some _ ->
      setup_gen conn
        { conf with env = [ ("lang", conf.lang); ("v", "welcome.htm") ] }
  | None -> setup_comm_ok comm conn conf

(* FIXME: This module mimics the in_channel behavior for strings to avoid
   rewriting the input_lexicon parser. We must rewrite it in another PR. *)
module Fake_in_channel : sig
  type t

  val in_channel_of_string : string -> t
  val input_line : t -> string
  val close_in : t -> unit
end = struct
  type t = string Queue.t

  let in_channel_of_string s =
    let lines = String.split_on_char '\n' s in
    Queue.of_seq @@ List.to_seq lines

  let input_line q =
    match Queue.pop q with
    | exception Queue.Empty -> raise End_of_file
    | line -> line

  let close_in _q = ()
end

let input_lexicon lang =
  let open Fake_in_channel in
  let rtrim s =
    let n = ref (String.length s) in
    while !n > 0 && (s.[!n - 1] = ' ' || s.[!n - 1] = '\t') do
      decr n
    done;
    String.sub s 0 !n
  in
  (* A physical line ending with '\' continues on the next line.
     Segments are joined with a single space; the continuation line's
     indentation is discarded. *)
  let input_logical_line ic =
    let buf = Buffer.create 80 in
    let rec loop first =
      let line = input_line ic in
      let line = if first then line else String.trim line in
      let len = String.length line in
      if len > 0 && line.[len - 1] = '\\' then (
        Buffer.add_string buf (rtrim (String.sub line 0 (len - 1)));
        Buffer.add_char buf ' ';
        loop false)
      else Buffer.add_string buf line
    in
    loop true;
    Buffer.contents buf
  in

  let t = Hashtbl.create 501 in
  let prio = Hashtbl.create 501 in
  match Statics.read "lang/lexicon.txt" with
  | None -> t
  | Some content -> (
      let derived_lang =
        match String.index_opt lang '-' with
        | Some i -> String.sub lang 0 i
        | _ -> ""
      in
      let ic = in_channel_of_string content in
      try
        (try
           while true do
             let k =
               let rec find_key line =
                 if String.length line < 4 then find_key (input_logical_line ic)
                 else if String.sub line 0 4 <> "    " then
                   find_key (input_logical_line ic)
                 else line
               in
               find_key (input_logical_line ic)
             in
             let k = String.sub k 4 (String.length k - 4) in
             let rec loop line =
               match String.index_opt line ':' with
               | Some i ->
                   let line_lang = String.sub line 0 i in
                   (* the language itself wins; else the derived language
                      (pt for pt-br); else English, so that a key not yet
                      translated is not shown as "[key]" *)
                   let v () =
                     if i + 1 = String.length line then ""
                     else String.sub line (i + 2) (String.length line - i - 2)
                   in
                   let rank =
                     if line_lang = lang then 3
                     else if line_lang = derived_lang then 2
                     else if line_lang = "en" then 1
                     else 0
                   in
                   let best =
                     Option.value ~default:0 (Hashtbl.find_opt prio k)
                   in
                   if rank > 0 && rank >= best then (
                     Hashtbl.replace t k (v ());
                     Hashtbl.replace prio k rank);
                   loop (input_logical_line ic)
               | None -> ()
             in
             loop (input_logical_line ic)
           done
         with End_of_file -> ());
        close_in ic;
        t
      with e ->
        close_in ic;
        raise e)

let setup conn (_addr, req) comm (env_str : Adef.encoded_string) =
  let conf =
    let env = create_env env_str in
    if env = [] && (comm = "" || String.length comm = 2) then
      let lang =
        if comm = "" then !default_lang else String.lowercase_ascii comm
      in
      let lexicon = input_lexicon lang in
      { lang; comm = ""; env; request = req; lexicon }
    else
      let lang, env =
        match p_getenv env "lang" with
        | Some x -> (x, list_remove_assoc "lang" env)
        | _ -> (!default_lang, env)
      in
      let lexicon = input_lexicon lang in
      { lang; comm; env; request = req; lexicon }
  in
  (* the language code is printed into the pages and names a lexicon entry:
     keep it to letters, digits and '-' *)
  let conf =
    let ok = function
      | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' -> true
      | _ -> false
    in
    if conf.lang <> "" && String.for_all ok conf.lang then conf
    else
      { conf with lang = !default_lang; lexicon = input_lexicon !default_lang }
  in
  (* gws_* values are set by gwsetup for its pages, never by the request *)
  let conf =
    {
      conf with
      env =
        List.filter
          (fun (k, _) -> not (String.starts_with ~prefix:"gws_" k))
          conf.env;
    }
  in
  (* FIXME lang is a conf variable rather that env variable!! *)
  let conf = conf_with_env conf "lang" conf.lang in
  if conf.comm = "" then print_file "welcome.htm" conn conf
  else setup_comm comm conn conf

let wrap_setup conn a b (c : Adef.encoded_string) =
  if not Sys.unix then (
    (try default_lang := Sys.getenv "GWLANG" with Not_found -> ());
    (try setup_dir := Sys.getenv "GWGD" with Not_found -> ());
    (try bin_dir := Sys.getenv "GWBIN" with Not_found -> ());
    (try set_bases_dir @@ Sys.getenv "GWBD" with Not_found -> ());
    Secure.set_bases_dir @@ get_bases_dir ());
  try setup conn a b c with Exit -> ()

let copy_text lang =
  let lexicon = input_lexicon lang in
  let conf = { lang; comm = ""; env = []; request = []; lexicon } in
  fun fname ->
    let content = statics_read fname in
    copy_from_stream conf print_string (Stream.of_string content);
    flush stdout

let deprecated_only _ =
  Format.eprintf
    "The -only option is deprecated. You must use -i to bind the gwsetup \
     server on a safe interface.@."

let parse_cmd () =
  let usage =
    "Usage: "
    ^ Filename.basename Sys.argv.(0)
    ^ " [options]\n\
       The traces page shows gwsetup.log from the current directory: redirect \
       stderr there (gwsetup ... > gwsetup.log 2>&1).\n\
       Options are:"
  in
  let speclist =
    [
      ( "-bd",
        Arg.String set_bases_dir,
        Fmt.str
          "<dir> Directory where the databases are installed (default %S)."
          (Dirs.name Secure.default_bases_dir) );
      ( "-gwd_p",
        Arg.Int (fun x -> gwd_port := x),
        "<number> Specify the port number of gwd (default = "
        ^ string_of_int !gwd_port ^ "); > 1024 for normal users." );
      ("-lang", Arg.String (fun x -> lang_param := x), "<string> default lang");
      ("-daemon", Arg.Set daemon, " Unix daemon mode.");
      ( "-i",
        Arg.String (fun s -> interface := s),
        "<address> Bind gwsetup to this interface (default = " ^ !interface
        ^ ")." );
      ( "-p",
        Arg.Int (fun x -> port := x),
        "<number> Select a port number (default = " ^ string_of_int !port
        ^ "); > 1024 for normal users." );
      ( "-only",
        Arg.String deprecated_only,
        "<file> Deprecated and ignored; use -i." );
      ("-gd", Arg.String (fun x -> setup_dir := x), "<string> gwsetup directory");
      ( "-bindir",
        Arg.String (fun x -> bin_dir := x),
        "<string> binary directory (default = value of option -gd)" );
      ("-debug", Arg.Set debug, " Enable debug mode.");
    ]
    |> List.sort compare |> Arg.align
  in
  let anonfun s = raise (Arg.Bad ("don't know what to do with " ^ s)) in
  Arg.parse speclist anonfun usage

let setup_log ~debug =
  let reporter ppf =
    let report _src _level ~over k msgf =
      let k ppf =
        Format.pp_close_box ppf ();
        Format.pp_print_newline ppf ();
        over ();
        k ()
      in
      msgf @@ fun ?header:_ ?tags:_ fmt ->
      Format.pp_open_box ppf 0;
      Format.kfprintf k ppf fmt
    in
    { Logs.report }
  in
  let level = if debug then Logs.Debug else Logs.Info in
  Logs.set_level ~all:true (Some level);
  Logs.set_reporter (reporter Format.err_formatter)

let null_reopen flags fd =
  if Sys.unix then (
    let fd2 = Unix.openfile "/dev/null" flags 0 in
    Unix.dup2 fd2 fd;
    Unix.close fd2)

let setup_languages =
  [
    ("de", "Deutsch");
    ("en", "English");
    ("es", "Espanol");
    ("fr", "Francais");
    ("it", "Italiano");
    ("lv", "Latviesu");
    ("sv", "Svenska");
  ]

let setup_available_languages = List.map fst setup_languages

let intro () =
  let default_setup_lang =
    if Sys.unix then
      let s = try Sys.getenv "LANG" with Not_found -> "" in
      if List.mem s Version.available_languages then
        if List.mem s setup_available_languages then s else "en"
      else
        let s = try Sys.getenv "LC_CTYPE" with Not_found -> "" in
        if String.length s >= 2 then
          let s = String.sub s 0 2 in
          if List.mem s Version.available_languages then
            if List.mem s setup_available_languages then s else "en"
          else !default_lang
        else !default_lang
    else !default_lang
  in
  parse_cmd ();
  setup_log ~debug:!debug;
  if !bin_dir = "" then bin_dir := !setup_dir;
  (* All tool invocations inject -bd (see [tool]) so they find bases in
     bases_dir regardless of cwd. *)
  Secure.set_bases_dir @@ get_bases_dir ();
  default_lang := default_setup_lang;

  let get_lang () =
    if String.length !lang_param >= 2 then !lang_param else default_setup_lang
  in

  let setup_lang =
    if !daemon && Sys.unix then begin
      if Unix.fork () = 0 then begin
        Unix.close Unix.stdin;
        if Unix.isatty Unix.stdout then
          null_reopen [ Unix.O_WRONLY ] Unix.stdout
      end
      else exit 0;
      get_lang ()
    end
    else if !daemon then default_setup_lang
    else if String.length !lang_param >= 2 then !lang_param
    else begin
      print_string "GeneWeb setup\n\nLanguage of the web interface:\n\n";
      List.iter (fun (c, n) -> Printf.printf "  %s  %s\n" c n) setup_languages;
      Printf.printf "\nType a code, then Enter [%s]: %!" default_setup_lang;
      let x =
        try String.lowercase_ascii (String.trim (input_line stdin))
        with End_of_file -> ""
      in
      let lang =
        if List.mem x setup_available_languages then x else default_setup_lang
      in
      copy_text lang "lang/intro.txt";
      lang
    end
  in

  default_lang := setup_lang;
  if not Sys.unix then (
    Unix.putenv "GWLANG" setup_lang;
    Unix.putenv "GWGD" !setup_dir;
    Unix.putenv "GWBIN" !bin_dir;
    Unix.putenv "GWBD" @@ get_bases_dir ());
  try
    print_char '\n';
    flush stdout
  with Sys_error _ -> ()

let () =
  (* gwsetup -job <dir>: run a job in the background, see SetupCmd.Job *)
  (match Sys.argv with
  | [| _; "-job"; dir |] ->
      SetupCmd.Job.detach ();
      SetupCmd.Job.run dir;
      exit 0
  | _ -> ());
  if Sys.unix then intro ()
  else if Sys.getenv_opt "WSERVER" = None then intro ();
  (* FIXME: this hack is necessary to avoid a cyclic dependency between
     `geneweb` and `geneweb-http`. We must remove it after refactoring
     the encoded string subsystem. *)
  let wrap_setup conn x y z = wrap_setup conn x y (Adef.encoded z) in
  Server.start ~addr:!interface ~port:!port ~max_pending_requests:150
    ~n_workers:1 wrap_setup
