(* Copyright (c) 1998-2007 INRIA *)

open Geneweb
open Config
open Def
open Util
module Sosa = Geneweb_sosa
module Driver = Geneweb_db.Driver
module Gutil = Geneweb_db.Gutil
module Registration = Geneweb_register.Registration
module Server = Geneweb_http.Server
module Code = Geneweb_http.Code
module Connection = Geneweb_http.Connection
module Media = Geneweb_media.Media

let src = Logs.Src.create ~doc:"Request" "REQ "

module Log = (val Logs.src_log src : Logs.LOG)

type ('b, 'a) handler = Geneweb_http.Connection.t -> Config.config -> 'b -> 'a

let this_request_updates_database conf =
  match p_getenv conf.env "m" with
  | Some
      ( "ADD_FAM" | "BLASON_MOVE_TO_ANC" | "BLASON_STOP" | "CHANGE_WIZ_VIS"
      | "CHG_CHN" | "CHG_EVT_FAM_ORD_OK" | "CHG_EVT_IND_ORD_OK"
      | "CHG_FAM_ORD_OK" | "CHG_TIT_ORD_OK" | "DEL_FAM" | "DEL_IMAGE"
      | "DEL_IND" | "IMAGE_TO_BLASON" | "KILL_ANC" | "MOD_FAM" | "MOD_IND"
      | "MOD_NOTES" | "MOD_WIZNOTES" | "MRG_DUP_IND_Y_N" | "MRG_DUP_FAM_Y_N"
      | "OK_ADD" | "OK_DEL" | "OK_FOLD" | "UNKNOWN_OK" | "MRG_IND"
      | "MRG_MOD_FAM" | "MRG_MOD_IND" | "MOD_DATA_OK"
      | "PORTRAIT_MOVE_TO_BLASON" | "PORTRAIT_TO_BLASON" | "RESET_IMAGE_C_OK"
      | "PLACE_TERMS_OK" | "SOURCE_TERMS_OK" | "OCCU_TERMS_OK" | "MEDIA_SEND_OK"
        ) ->
      true
  | _ -> false

(* Wider than [this_request_updates_database]: also the forms that only
   lead to an update and every validation ([*_OK]) but the advanced search.
   Used for a base of an earlier format, which is read-only. *)
let this_request_edits conf =
  this_request_updates_database conf
  ||
  match p_getenv conf.env "m" with
  | Some "AS_OK" | None -> false
  | Some
      ( "ADD_PAR" | "CHG_EVT_IND_ORD" | "CHG_EVT_FAM_ORD" | "MOD_GALLERY"
      | "HIST_CLEAN" | "MRG" | "MRG_DUP" | "MRG_FAM" | "UNKNOWN" | "MEDIA"
      | "BLASON_MOVE_TO_ANC" | "PORTRAIT_TO_BLASON" | "IMAGE_TO_BLASON" ) ->
      true
  | Some m -> String.ends_with ~suffix:"_OK" m

let request_issue ?(level = `Warning) ~key _conn conf base =
  let title = Util.transl conf ("NOTIF_TT " ^ key) in
  let comment = Util.transl conf ("NOTIF " ^ key) in
  (match level with
  | `Error -> Notif.error ~title comment
  | `Warning -> Notif.warning ~title comment
  | `Info -> Notif.info ~title comment);
  let conf = Notif.inject_pending conf in
  SrcfileDisplay.print_welcome conf base

let person_selected conn conf base p =
  match p_getenv conf.senv "em" with
  | Some "R" ->
      let p1 = find_person_in_env_pref conf base "e" in
      RelationDisplay.print conf base p p1
  | Some _ -> request_issue conn conf base ~key:"incorrect em value"
  | None ->
      record_visited conf (Driver.get_iper p);
      let conf =
        match (p_getenv conf.env "other_names", p_getenv conf.env "pn") with
        | Some "on", Some pn when pn <> "" -> Some.other_names_notif conf pn
        | _ -> conf
      in
      Perso.print conf base p

let person_selected_with_redirect conn conf base p =
  match p_getenv conf.senv "em" with
  | Some "R" | None ->
      Connection.http_redirect_temporarily conn
        (commd conf ^^^ Util.acces conf base p :> string)
  | Some _ -> request_issue conn conf base ~key:"incorrect em value"

(* Print “Not found” page *)
let unknown conf n =
  let title _ =
    transl conf "not found" |> Utf8.capitalize_fst |> Output.print_sstring conf;
    Output.print_sstring conf (transl conf ":");
    Output.print_sstring conf {| "|};
    Output.print_string conf (Util.escape_html n);
    Output.print_sstring conf {|"|}
  in
  Output.status conf Code.Not_Found;
  Hutil.header ~error:true conf title;
  Hutil.trailer conf

let redirect_or_specify conn =
  PersonLookup.redirect_or_specify ~not_found:unknown
    ~redirect_to_person:(person_selected_with_redirect conn)

let make_henv _conn conf base =
  (* Collect henv extensions in reverse, prepend to conf.henv at the end. *)
  let extras = ref [] in
  let add_extra k v = extras := (k, v) :: !extras in
  let add_param param =
    match Util.p_getenv conf.env param with
    | Some s -> add_extra param (Mutil.encode s)
    | None -> ()
  in
  let conf =
    match Util.find_sosa_ref conf base with
    | Some p ->
        let first_name = Driver.p_first_name base p in
        let surname = Driver.p_surname base p in
        if Util.accessible_by_key conf base p first_name surname then (
          add_extra "pz" (Name.lower first_name |> Mutil.encode);
          add_extra "nz" (Name.lower surname |> Mutil.encode);
          add_extra "ocz" (Driver.get_occ p |> string_of_int |> Mutil.encode))
        else
          add_extra "iz"
            (Driver.get_iper p |> Driver.Iper.to_string |> Mutil.encode);
        conf
    | None -> conf
  in
  (match p_getenv conf.env "dsrc" with
  | Some "" | None -> ()
  | Some s -> add_extra "dsrc" (Mutil.encode s));
  (match p_getenv conf.env "templ" with
  | None -> ()
  | Some s -> add_extra "templ" (Mutil.encode s));
  (match Util.p_getenv conf.env "escache" with
  | Some _ -> add_extra "escache" (escache_value base)
  | None -> ());
  if Util.p_getenv conf.env "manitou" = Some "off" then
    add_extra "manitou" (Adef.encoded "off");
  if Util.p_getenv conf.env "fmode" = Some "on" then
    add_extra "fmode" (Adef.encoded "on");
  let conf =
    if conf.userkey = "" then conf
    else
      match GWPARAM.person_of_string_user_key base conf.userkey with
      | Some ip ->
          {
            conf with
            consent =
              conf.semi_public
              && Driver.get_access (Driver.poi base ip) = SemiPublic;
            user_iper = Some ip;
          }
      | None -> conf
  in
  add_param "alwsurn";
  add_param "pure_xhtml";
  add_param "size";
  add_param "p_mod";
  add_param "wide";
  { conf with henv = conf.henv @ List.rev !extras }

let special_vars =
  [
    "alwsurn";
    "asfriend";
    "cgl";
    "dsrc";
    "em";
    "ei";
    "ep";
    "en";
    "eoc";
    "escache";
    "et";
    "iz";
    "long";
    "manitou";
    "nz";
    "ocz";
    "fmode";
    "p_mod";
    "pure_xhtml";
    "pz";
    "size";
    "templ";
    "wide";
  ]

let only_special_env env =
  List.for_all (fun (x, _) -> List.mem x special_vars) env

let make_senv conn conf base =
  let set_senv conf vm vi =
    (* Accumulate senv extensions in reverse, prepend to base senv at the end.
       The base senv starts with [("em", vm); ("ei", vi)] and extras are
       appended in declaration order. *)
    let extras = ref [] in
    let add_extra k v = extras := (k, v) :: !extras in
    let add_if_eq k v =
      if p_getenv conf.env k = Some v then add_extra k (Mutil.encode v)
    in
    add_if_eq "long" "on";
    (match p_getenv conf.env "et" with
    | Some x -> add_extra "et" (Mutil.encode x)
    | _ -> ());
    add_if_eq "cgl" "on";
    (match p_getenv conf.env "bd" with
    | None | Some ("0" | "") -> ()
    | Some x -> add_extra "bd" (Mutil.encode x));
    (match p_getenv conf.env "color" with
    | Some x -> add_extra "color" (Mutil.encode x)
    | _ -> ());
    { conf with senv = ("em", vm) :: ("ei", vi) :: List.rev !extras }
  in
  let get x = Util.p_getenv conf.env x in
  match (get "em", get "ei", get "ep", get "en", get "eoc") with
  | Some vm, Some vi, _, _, _ ->
      set_senv conf (Mutil.encode vm) (Mutil.encode vi)
  | Some vm, None, Some vp, Some vn, voco ->
      let voc =
        match voco with
        | Some voc -> ( try int_of_string voc with Failure _ -> 0)
        | None -> 0
      in
      let ip =
        match Driver.person_of_key base vp vn voc with
        | Some ip -> ip
        | None ->
            request_issue conn conf base ~key:"incorrect person env";
            Driver.Iper.dummy
      in
      let vi = Driver.Iper.to_string ip in
      set_senv conf (Mutil.encode vm) (Mutil.encode vi)
  | _ -> conf

let try_plugin conn conf base_name meth =
  Registration.try_handlers ~meth (fun ~name handler ->
      List.mem name conf.allowed_plugins && handler conn conf base_name)

(* A form posted again after it was applied is not applied twice
   (FormNonce). To be put inside [w_lock]: checked under the lock, a double
   click waits for the first request before being answered. *)
let w_nonce fn conn conf (base_name : string option) =
  match p_getenv conf.env "nonce" with
  | Some nonce
    when nonce <> ""
         && FormNonce.saved (GWPARAM.bpath conf.bname) ~nonce
              ~fingerprint:(FormNonce.fingerprint conf.env) ->
      Log.info (fun k ->
          k "%s: form %s posted again by %s, not applied" conf.bname nonce
            conf.user);
      Update.print_already_saved conf
  | Some _ | None -> fn conn conf base_name

(* How long a write request tries the lock of its base. It must stay well
   below the time limit of a request (-conn_tmout, 120 s by default), past
   which the worker exits with "Time out" and the entry is lost, and below
   the timeout of a proxy in front of gwd. *)
let lock_deadline = 10.

(* The lock is tried without waiting, again and again until [lock_deadline]:
   a request never blocks on the lock, and is never killed by the time limit
   while waiting for it. When the lock is held by a bulk task (see [w_bulk])
   running for longer than [lock_deadline], checked at each try, the wizard is
   told so at once ([onbulk]); a shorter one, such as the change of a book
   entry, is waited for like any other update. Past the deadline, the base
   being still busy, the wizard is offered to post the request again
   ([onerror]). Each request is recorded with its outcome and timings
   ({!StatsLog.record_write}). *)
let w_lock ~onerror ?onbulk fn conn conf (base_name : string option) =
  let bpath = GWPARAM.bpath conf.bname in
  let lock_file = Mutil.lock_file bpath in
  let start = Unix.gettimeofday () in
  let deadline = start +. lock_deadline in
  let refused outcome =
    StatsLog.record_write conf outcome ~start
      ~wait:(Unix.gettimeofday () -. start)
      ~hold:0. ~commit:0.
  in
  let bulk () =
    match onbulk with
    | None -> None
    | Some onbulk ->
        Option.bind (BulkStatus.read bpath) (fun (st : BulkStatus.t) ->
            if Unix.time () -. st.started > lock_deadline then (
              refused StatsLog.Bulk;
              Some (onbulk conn conf base_name st))
            else None)
  in
  let held () =
    let t0 = Unix.gettimeofday () in
    Util.commit_time := 0.;
    Fun.protect
      (fun () -> fn conn conf base_name)
      ~finally:(fun () ->
        let d = Unix.gettimeofday () -. t0 in
        StatsLog.record_write conf StatsLog.Held ~start ~wait:(t0 -. start)
          ~hold:d ~commit:!Util.commit_time;
        if d > lock_deadline /. 10. then
          let size =
            try (Unix.stat (Filename.concat bpath "patches")).Unix.st_size
            with Unix.Unix_error _ -> 0
          in
          Log.warn (fun k ->
              k "%s: %s by %s held the lock %.1f s, patches %d MB" conf.bname
                (Option.value ~default:"" (p_getenv conf.env "m"))
                conf.user d (size / 1_048_576)))
  in
  (* FIXME: we lost the backtrace because onerror does not handle it. *)
  let rec loop () =
    Lock.control ~wait:false ~lock_file held ~on_exn:(fun exn _bt ->
        match exn with
        | Unix.Unix_error ((Unix.EAGAIN | Unix.EACCES), _, _) -> (
            match bulk () with
            | Some x -> x
            | None ->
                if Unix.gettimeofday () < deadline then (
                  Unix.sleepf 0.1;
                  loop ())
                else (
                  refused StatsLog.Locked;
                  onerror conn conf base_name))
        | _ ->
            refused StatsLog.Locked;
            onerror conn conf base_name)
  in
  loop ()

(* To be put inside [w_lock]: marks the base as held by a bulk task for the
   requests arriving meanwhile. *)
let w_bulk ~command fn conn conf (base_name : string option) =
  BulkStatus.with_marker (GWPARAM.bpath conf.bname) ~command ~user:conf.user
  @@ fun () -> fn conn conf base_name

(* Module-level ref used as an init-once guard: the nldb format check
   reads the on-disk index header once per gwd process lifetime to
   avoid reissuing the warning notification on every request. The
   guard is set before the check so that two simultaneous requests
   don't both emit the notification. This is one of the few legacy
   refs left in this file; do not add more. *)
let nldb_check_done = ref false

let check_nldb_format conf base =
  if not !nldb_check_done then (
    nldb_check_done := true;
    match Driver.check_nldb_format base with
    | `BadFormat ->
        Notif.error
          ~title:(Util.transl conf "NOTIF_TT incompatible notes_links")
          (Util.transl conf "NOTIF incompatible notes_links")
    | `Ok | `NoFile -> ())

let print_incompatible_base conf (file, found, expected) =
  Log.err (fun k ->
      k "%s" (Driver.incompatible_format_message file found expected));
  Notif.error
    ~title:(Util.transl conf "NOTIF_TT incompatible base")
    (Printf.sprintf
       (Util.ftransl conf "NOTIF incompatible base %s")
       (Util.escape_html conf.bname :> string));
  let conf = Notif.inject_pending conf in
  try Templ.output_simple conf Templ.Env.empty "index"
  with _ -> GWPARAM.output_error conf Code.Service_Unavailable

(* A base of an earlier format is read-only. Wizards are told on the welcome
   page, where the warning is not repeated on each page. *)
let warn_old_base_format conf base =
  let found = Driver.base_format base in
  if conf.wizard && found <> Driver.current_base_format then (
    Log.warn (fun k ->
        k
          "base %s is in format %s and read-only; rebuild it (gwu then gwc) to \
           write format %s"
          conf.bname found Driver.current_base_format);
    Notif.warning ~mode:Notif.Dismissible
      ~title:(Util.transl conf "NOTIF_TT old base format")
      (Printf.sprintf
         (Util.ftransl conf "NOTIF old base format %s")
         (Util.escape_html conf.bname :> string)))

let redirect_to_random_person conn conf base =
  let n = Driver.nb_of_persons base in
  let rec pick k =
    let p =
      Driver.poi base (Driver.Iper.of_string (string_of_int (Random.int n)))
    in
    if k = 0 || ((not (Util.is_empty_name p)) && Util.authorized_age conf base p)
    then p
    else pick (k - 1)
  in
  if n = 0 then SrcfileDisplay.print_welcome conf base
  else (
    Random.self_init ();
    let p = pick 100 in
    Connection.http_redirect_temporarily conn
      (match p_getenv conf.env "m" with
      | None | Some "" -> (commd conf ^^^ Util.acces conf base p :> string)
      | Some _ ->
          Util.url_set_aux conf
            (commd conf :> string)
            [ "i"; "p"; "n"; "oc"; "file"; "rnd" ]
            [ Driver.Iper.to_string (Driver.get_iper p) ]))

let w_base ~none fn conn conf (bpath : string option) =
  match bpath with
  | None -> none conf
  | Some bpath ->
      Driver.with_database bpath (fun base ->
          let conf = make_henv conn conf base in
          let conf = make_senv conn conf base in
          let conf =
            match Util.default_sosa_ref conf base with
            | Some p ->
                {
                  conf with
                  default_sosa_ref = (Driver.get_iper p, Some p);
                  nb_of_persons = Driver.nb_of_persons base;
                  nb_of_families = Driver.nb_of_families base;
                }
            | None ->
                {
                  conf with
                  nb_of_persons = Driver.nb_of_persons base;
                  nb_of_families = Driver.nb_of_families base;
                }
          in
          check_nldb_format conf base;
          let conf = Notif.inject_pending conf in
          fn conn conf base)

let w_person ~none fn conn conf base =
  match find_person_in_env conf base "" with
  | Some p -> fn conn conf base p
  | _ -> none conn conf base

let w_index ~none fn conn conf base =
  if Driver.base_format base = Driver.current_base_format then fn conn conf base
  else none conn conf base

(* the link to connect with the OpenID provider of the base, if any *)
let oidc_login_link conf =
  if Gwd_oidc.enabled conf.base_env then
    let provider =
      match List.assoc_opt "oidc_provider_name" conf.base_env with
      | Some p when p <> "" -> p
      | _ -> "SSO"
    in
    let base_name =
      if conf.cgi then Printf.sprintf "b=%s&" conf.bname else ""
    in
    Printf.sprintf {|<li><a href="%s?%sm=OIDC_LOGIN">%s</a></li>|}
      (conf.command :> string)
      base_name
      (Utf8.capitalize_fst
         (Printf.sprintf (Util.ftransl conf "connect with %s") provider))
  else ""

(* the same request with w=w, which asks for the password of a wizard *)
let wizard_login_href conf =
  let req = Util.get_request_string conf in
  let req =
    if req = "" then
      (conf.command :> string)
      ^ if conf.cgi then Printf.sprintf "?b=%s" conf.bname else ""
    else req
  in
  let path, query =
    match String.index_opt req '?' with
    | Some i ->
        (String.sub req 0 i, String.sub req (i + 1) (String.length req - i - 1))
    | None -> (req, "")
  in
  let params =
    List.filter
      (fun kv -> kv <> "" && not (String.starts_with ~prefix:"w=" kv))
      (String.split_on_char '&' query)
  in
  path ^ "?" ^ String.concat "&" (params @ [ "w=w" ])

(* A page reserved to the wizards asked without being one: the status 401,
   and a page to connect as a wizard, coming back to the same request. *)
let wizard_required conf =
  Output.status conf Code.Unauthorized;
  Hutil.rheader conf (fun _ ->
      Output.print_sstring conf
        (Utf8.capitalize_fst (transl conf "page reserved to the wizards")));
  Output.printf conf {|<ul class="mt-3">
<li><a href="%s">%s</a></li>
%s</ul>
|}
    (Util.escape_html (wizard_login_href conf) :> string)
    (Utf8.capitalize_fst (transl conf "connect as a wizard"))
    (oidc_login_link conf);
  Hutil.trailer conf

let w_wizard fn conn conf base =
  if conf.wizard then fn conn conf base
  else if conf.just_friend_wizard then GWPARAM.output_error conf Code.Forbidden
  else wizard_required conf

(* The closures w_lock, w_base, w_person, print_page and handle_no_bpath
   are constructed once at module load time (treat_request being a value
   binding, not a function definition) and shared across every request.
   The actual per-request entry point is the [fun conf -> ...] at the
   end of this binding. *)
let treat_request =
  let w_lock =
    w_lock
      ~onerror:(fun _conn conf _ -> Update.error_locked conf)
      ~onbulk:(fun _conn conf _ st -> Update.error_bulk conf st)
  in
  let w_base =
    let none conf =
      if conf.bname = "" then GWPARAM.output_error conf Code.Bad_Request
      else (
        Notif.error
          ~title:(Util.transl conf "NOTIF_TT unknown base")
          (Printf.sprintf
             (Util.ftransl conf "NOTIF unknown base %s")
             (Util.escape_html conf.bname :> string));
        let conf = Notif.inject_pending conf in
        try Templ.output_simple conf Templ.Env.empty "index"
        with _ -> GWPARAM.output_error conf Code.Not_Found)
    in
    w_base ~none
  in
  let print_welcome _conn conf base =
    warn_old_base_format conf base;
    let conf = Notif.inject_pending conf in
    SrcfileDisplay.print_welcome conf base
  in
  let w_person = w_person ~none:print_welcome in
  let w_index = w_index ~none:print_welcome in
  let print_page conn conf l =
    w_base
      (if only_special_env conf.env then print_welcome
       else
         w_person @@ fun conn conf base p ->
         match p_getenv conf.env "ptempl" with
         | Some t when List.assoc_opt "ptempl" conf.base_env = Some "yes" ->
             Perso.interp_templ t conf base p
         | _ -> person_selected conn conf base p)
      conn conf l
  in
  let handle_no_bpath conn conf l =
    if conf.bname = "" then
      try Templ.output_simple conf Templ.Env.empty "index"
      with _ -> SrcfileDisplay.propose_base conf
    else print_page conn conf l
  in
  fun conn conf ->
    let bpath =
      if conf.bname = "" then None
      else
        let bpath = GWPARAM.bpath conf.bname in
        if Sys.file_exists bpath then Some bpath else None
    in
    let process () =
      if
        conf.wizard || conf.friend
        || List.assoc_opt "visitor_access" conf.base_env <> Some "no"
      then (
        let old_format () =
          match bpath with
          | Some f -> (
              match Driver.base_format_status_of_dir f with
              | Older _ -> true
              | Current | Unreadable _ -> false)
          | None -> false
        in
        if
          List.assoc_opt "wizards_cant_write" conf.base_env = Some "yes"
          && this_request_updates_database conf
        then
          w_base
            (fun conn conf base ->
              request_issue conn conf base ~level:`Error
                ~key:"wizards cant write")
            conn conf bpath
        else if this_request_edits conf && old_format () then
          w_base
            (fun conn conf base ->
              request_issue conn conf base ~level:`Error
                ~key:"old base format read only")
            conn conf bpath
        else if p_getenv conf.env "rnd" = Some "1" then
          w_base redirect_to_random_person conn conf bpath
        else
          let () =
            Registration.call_hooks (fun ~name hook ->
                if List.mem name conf.allowed_plugins then hook conn conf bpath)
          in
          let m = Option.value ~default:"" (p_getenv conf.env "m") in
          if not @@ try_plugin conn conf bpath m then
            ((if
                List.assoc_opt "counter" conf.base_env <> Some "no"
                && m <> "IM" && m <> "IM_C" && m <> "SRC" && m <> "DOC"
                && m <> "IMA"
              then
                match
                  if only_special_env conf.env then
                    SrcfileDisplay.incr_welcome_counter conf
                  else SrcfileDisplay.incr_request_counter conf
                with
                | _ -> ());
             let doc_aux conf base print =
               match Util.p_getenv conf.env "s" with
               | Some f ->
                   if Filename.check_suffix f ".txt" then
                     let f = Filename.chop_suffix f ".txt" in
                     SrcfileDisplay.print_source conf base f
                   else print conf f
               | _ -> request_issue conn conf base ~key:"missing doc param"
             in
             let w_base hdl = w_base (fun _conn -> hdl) conn in
             let w_person hdl = w_person (fun _conn -> hdl) conn in
             let w_index hdl = w_index (fun _conn -> hdl) conn in
             let w_lock hdl = w_lock (w_nonce (fun _conn -> hdl)) conn in
             let w_bulk hdl = w_bulk ~command:m (fun _conn -> hdl) conn in
             let w_wizard hdl = w_wizard (fun _conn -> hdl) conn in
             match m with
             | "" -> (
                 match bpath with
                 | Some bpath -> (
                     (* We attempt to load the database in order to detect issues. *)
                     try
                       Driver.with_database bpath ignore;
                       print_page conn
                     with
                     | Driver.Incompatible_format _ as exn -> raise exn
                     | _ -> handle_no_bpath conn)
                 | None -> handle_no_bpath conn)
             | "A" -> w_base @@ w_person @@ AscendDisplay.print
             | "ADD_FAM" -> w_wizard @@ w_base @@ UpdateFam.print_add
             | "ADD_FAM_OK" ->
                 w_wizard @@ w_lock @@ w_base @@ UpdateFamOk.print_add
             | "ADD_PAR" -> w_wizard @@ w_base @@ UpdateFam.print_add_parents
             | "ADD_PAR_OK" ->
                 w_wizard @@ w_lock @@ w_base @@ UpdateFamOk.print_add_parents
             | "ANOMA" -> w_wizard @@ w_base @@ AnomalyDisplay.print
             | "ANM" ->
                 w_base @@ fun conf _ ->
                 BirthdayDisplay.print_anniversaries conf
             | "AN" -> (
                 w_base @@ fun conf base ->
                 match p_getenv conf.env "v" with
                 | Some x ->
                     BirthdayDisplay.print_birth conf base (int_of_string x)
                 | _ -> BirthdayDisplay.print_menu_birth conf base)
             | "AD" -> (
                 w_base @@ fun conf base ->
                 match p_getenv conf.env "v" with
                 | Some x ->
                     BirthdayDisplay.print_dead conf base (int_of_string x)
                 | _ -> BirthdayDisplay.print_menu_dead conf base)
             | "AM" -> (
                 w_base @@ fun conf base ->
                 match p_getenv conf.env "v" with
                 | Some x ->
                     BirthdayDisplay.print_marriage conf base (int_of_string x)
                 | _ -> BirthdayDisplay.print_menu_marriage conf base)
             | "AS" ->
                 w_base @@ fun conf base ->
                 SrcfileDisplay.print conf base "advanced"
             | "AS_OK" -> w_base @@ AdvSearchOkDisplay.print
             | "BLASON_MOVE_TO_ANC" ->
                 w_wizard @@ w_lock @@ w_base @@ ImageCarrousel.print_main_c
             | "BLASON_STOP" ->
                 w_wizard @@ w_lock @@ w_base @@ ImageCarrousel.print_main_c
             | "C" -> w_base @@ w_person @@ CousinsDisplay.print
             | "CAL" -> w_base @@ CalendarDisplay.print_calendar
             | "CHANGE_WIZ_VIS" ->
                 w_wizard @@ w_lock @@ w_base
                 @@ WiznotesDisplay.change_wizard_visibility
             | "CHG_CHN" when conf.wizard ->
                 w_wizard @@ w_base @@ ChangeChildrenDisplay.print
             | "CHG_CHN_OK" ->
                 w_wizard @@ w_lock @@ w_base @@ ChangeChildrenDisplay.print_ok
             | "CHG_EVT_IND_ORD_OK" ->
                 w_wizard @@ w_lock @@ w_base @@ UpdateOrder.print_pevents
             | "CHG_EVT_FAM_ORD_OK" ->
                 w_wizard @@ w_lock @@ w_base @@ UpdateOrder.print_fevents
             | "CHG_FAM_ORD_OK" ->
                 w_wizard @@ w_lock @@ w_base @@ UpdateOrder.print_families
             | "CHG_TIT_ORD_OK" ->
                 w_wizard @@ w_lock @@ w_base @@ UpdateOrder.print_titles
             | "CHK_DATA" ->
                 w_wizard @@ w_base @@ w_index @@ CheckDataDisplay.print
             | "CHK_DIGEST" -> w_wizard @@ w_base @@ UpdateCheck.print
             | "CHK_DATA_OK" ->
                 w_wizard @@ w_lock @@ w_bulk @@ w_base @@ w_index
                 @@ CheckDataDisplay.print_chk_ok
             | "CONN_WIZ" ->
                 w_wizard @@ w_base @@ WiznotesDisplay.connected_wizards
             | "D" -> w_base @@ w_person @@ DescendDisplay.print
             | "DAG" -> w_base @@ DagDisplay.print conn
             | "DEL_FAM" -> w_wizard @@ w_base @@ UpdateFam.print_del
             | "DEL_FAM_OK" ->
                 w_wizard @@ w_lock @@ w_base @@ UpdateFamOk.print_del
             | "DEL_IMAGE" ->
                 w_wizard @@ w_lock @@ w_base @@ ImageCarrousel.print_del
             | "DEL_IMAGE_OK" ->
                 w_wizard @@ w_lock @@ w_base @@ ImageCarrousel.print_del_ok
             | "DEL_IMAGE_C_OK" ->
                 w_wizard @@ w_lock @@ w_base @@ ImageCarrousel.print_main_c
             | "DEL_IND" -> w_wizard @@ w_base @@ UpdateInd.print_del
             | "DEL_IND_OK" ->
                 w_wizard @@ w_lock @@ w_base @@ UpdateIndOk.print_del
             | "DOC" ->
                 w_base @@ fun conf base ->
                 doc_aux conf base (fun conf f ->
                     ImageDisplay.print_source conf base f)
             | "DOCH" ->
                 w_base @@ fun conf base ->
                 doc_aux conf base (fun conf _base ->
                     ImageDisplay.print_html conf)
             | "F" -> w_base @@ w_person @@ Perso.interp_templ "family"
             | "FIM" -> w_base @@ ImageDisplay.print_blason
             | "FOLDER_IMAGES" ->
                 w_base @@ fun conf _base ->
                 if conf.wizard then
                   ImageDisplay.print_folder_images_json conf
                     (Util.p_getenv conf.env "folder")
                 else Hutil.incorrect_request conf
             | "GALLERY" ->
                 w_base (fun conf base ->
                     match
                       (p_getenv conf.env "ref", p_getenv conf.env "ajax")
                     with
                     | Some "on", _ ->
                         let fnotes =
                           match p_getenv conf.env "f" with
                           | Some f ->
                               Option.value ~default:"" (NotesLinks.file_name f)
                           | None -> ""
                         in
                         NotesDisplay.print_what_links conf base fnotes
                     | _, Some "on" ->
                         Output.header conf
                           "Content-type: application/json; charset=utf-8";
                         Output.header conf "Connection: close";
                         NotesDisplay.print_gallery_json conf base
                     | _ -> NotesDisplay.print_gallery conf base)
             | "MOD_GALLERY" ->
                 w_wizard
                 @@ w_base (fun conf base ->
                     match p_getenv conf.env "ajax" with
                     | Some "on" ->
                         Output.header conf
                           "Content-type: application/json; charset=utf-8";
                         NotesDisplay.print_mod_gallery_json conf base
                     | _ -> NotesDisplay.print_mod_gallery conf base)
             | "MOD_GALLERY_OK" ->
                 w_wizard @@ w_lock @@ w_base
                 @@ NotesDisplay.print_mod_gallery_ok conn
             | "GWD_STATS" ->
                 w_wizard @@ w_base @@ fun conf _ -> StatsChart.print conf
             | "H" -> (
                 w_base @@ fun conf base ->
                 match p_getenv conf.env "v" with
                 | Some f -> SrcfileDisplay.print conf base f
                 | None -> request_issue conn conf base ~key:"missing v param")
             | "HIST" -> w_base @@ History.print
             | "HIST_CLEAN" ->
                 w_wizard @@ w_base
                 @@ fun conf _ -> HistoryDiffDisplay.print_clean conf
             | "HIST_CLEAN_OK" ->
                 w_wizard @@ w_lock @@ w_base
                 @@ fun conf _ -> HistoryDiffDisplay.print_clean_ok conf
             | "HIST_DIFF" -> w_base @@ HistoryDiffDisplay.print
             | "IMA" ->
                 w_base @@ fun conf _base -> ImageDisplay.print_album_image conf
             | "IM_C" -> w_base @@ ImageCarrousel.print_c ~saved:false
             | "IM_C_S" -> w_base @@ ImageCarrousel.print_c ~saved:true
             | "IM" -> w_base @@ ImageDisplay.print
             | "IMAGE_TO_BLASON" ->
                 w_wizard @@ w_lock @@ w_base @@ ImageCarrousel.print_main_c
             | "IMH" -> w_base @@ fun conf _ -> ImageDisplay.print_html conf
             | "ISOLATED" ->
                 w_base @@ fun conf base -> Perso.print_isolated conf base
             | "KILL_ANC" ->
                 w_wizard @@ w_lock @@ w_base
                 @@ MergeIndDisplay.print_kill_ancestors
             | "L" -> w_base @@ UpdateDataDisplay.print_list conn
             | "LB" -> w_base @@ BirthDeathDisplay.print_birth
             | "LD" -> w_base @@ BirthDeathDisplay.print_death
             | "LINKED" -> w_base @@ w_person @@ NotesDisplay.print_what_links_p
             | "LIST_IMAGES" -> w_wizard @@ w_base @@ ListImages.print
             | "LL" -> w_base @@ BirthDeathDisplay.print_longest_lived
             | "LM" -> w_base @@ BirthDeathDisplay.print_marriage
             | "MEDIA" -> w_base @@ Media.print
             | "MEDIA_DEL_OK" -> w_wizard @@ w_base @@ Media.print_delete
             | "MEDIA_LIST" -> w_wizard @@ w_base @@ Media.print_list
             | "MEDIA_MKDIR_OK" -> w_wizard @@ w_base @@ Media.print_mkdir
             | "MEDIA_SEND_OK" ->
                 w_wizard @@ w_lock @@ w_base @@ Media.print_send
             | "MISC_NOTES" -> w_base @@ NotesDisplay.print_misc_notes
             | "MISC_NOTES_SEARCH" ->
                 w_base @@ NotesDisplay.print_misc_notes_search
             | "MOD_DATA" when conf.wizard || conf.friend ->
                 w_base @@ w_index @@ UpdateDataDisplay.print_mod
             | "PLACE_TERMS" when p_getenv conf.env "fix" <> None ->
                 w_wizard @@ w_base @@ w_index @@ PlaceFixDisplay.print
             | "PLACE_TERMS" ->
                 w_wizard @@ w_base @@ w_index @@ PlaceTermsDisplay.print
             | "PLACE_TERMS_OK" when p_getenv conf.env "fix" <> None ->
                 w_wizard @@ w_lock @@ w_bulk @@ w_base @@ w_index
                 @@ PlaceFixDisplay.print_ok
             | "PLACE_TERMS_OK" ->
                 w_wizard @@ w_lock @@ w_bulk @@ w_base @@ w_index
                 @@ PlaceTermsDisplay.print_ok
             | "SOURCE_TERMS" ->
                 w_wizard @@ w_base @@ w_index
                 @@ PlaceTermsDisplay.print_sources
             | "SOURCE_TERMS_OK" ->
                 w_wizard @@ w_lock @@ w_bulk @@ w_base @@ w_index
                 @@ PlaceTermsDisplay.print_sources_ok
             | "OCCU_TERMS" ->
                 w_wizard @@ w_base @@ w_index
                 @@ PlaceTermsDisplay.print_occupations
             | "OCCU_TERMS_OK" ->
                 w_wizard @@ w_lock @@ w_bulk @@ w_base @@ w_index
                 @@ PlaceTermsDisplay.print_occupations_ok
             | "MOD_DATA_OK" ->
                 w_wizard @@ w_lock @@ w_bulk @@ w_base @@ w_index
                 @@ UpdateDataDisplay.print_mod_ok
             | "MOD_FAM" -> w_wizard @@ w_base @@ UpdateFam.print_mod
             | "MOD_FAM_OK" ->
                 w_wizard @@ w_lock @@ w_base @@ UpdateFamOk.print_mod
             | "MOD_IND" -> w_wizard @@ w_base @@ UpdateInd.print_mod
             | "MOD_IND_OK" ->
                 w_wizard @@ w_lock @@ w_base @@ UpdateIndOk.print_mod
             | "MOD_NOTES" -> w_wizard @@ w_base @@ NotesDisplay.print_mod
             | "MOD_NOTES_OK" ->
                 w_wizard @@ w_lock @@ w_base @@ NotesDisplay.print_mod_ok
             | "MOD_WIZNOTES" when conf.authorized_wizards_notes ->
                 w_base @@ WiznotesDisplay.print_mod
             | "MOD_WIZNOTES_OK" when conf.authorized_wizards_notes ->
                 w_lock @@ w_base @@ WiznotesDisplay.print_mod_ok
             | "MRG" -> w_wizard @@ w_base @@ w_person @@ MergeDisplay.print
             | "MRG_DUP" -> w_wizard @@ w_base @@ MergeDupDisplay.main_page
             | "MRG_DUP_IND_Y_N" ->
                 w_wizard @@ w_lock @@ w_base @@ MergeDupDisplay.answ_ind_y_n
             | "MRG_DUP_FAM_Y_N" ->
                 w_wizard @@ w_lock @@ w_base @@ MergeDupDisplay.answ_fam_y_n
             | "MRG_FAM" -> w_wizard @@ w_base @@ MergeFamDisplay.print
             | "MRG_FAM_OK" ->
                 w_wizard @@ w_lock @@ w_base @@ MergeFamOk.print_merge
             | "MRG_MOD_FAM_OK" ->
                 w_wizard @@ w_lock @@ w_base @@ MergeFamOk.print_mod_merge
             | "MRG_IND" ->
                 w_wizard @@ w_lock @@ w_base @@ MergeIndDisplay.print
             | "MRG_IND_OK" ->
                 (* Despite the _OK suffix, this one does not actually update databse *)
                 w_wizard @@ w_base @@ MergeIndOkDisplay.print_merge
             | "MRG_MOD_IND_OK" ->
                 w_wizard @@ w_lock @@ w_base
                 @@ MergeIndOkDisplay.print_mod_merge
             | "N" -> (
                 w_base @@ fun conf base ->
                 match p_getenv conf.env "v" with
                 | Some v ->
                     let alias_cache = Some.AliasCache.create () in
                     Some.search_surname_print conf base alias_cache
                       Some.surname_not_found v
                 | _ -> AllnDisplay.print_surnames conf base)
             | "NG" -> (
                 w_base @@ fun conf base ->
                 (* Backward compatibility for <= 6.07 *)
                 let env =
                   match p_getenv conf.env "n" with
                   | Some n -> (
                       match p_getenv conf.env "t" with
                       | Some "P" -> ("fn", Mutil.encode n) :: conf.env
                       | Some "N" -> ("sn", Mutil.encode n) :: conf.env
                       | _ -> ("v", Mutil.encode n) :: conf.env)
                   | None -> conf.env
                 in
                 let conf = { conf with env } in
                 match p_getenv conf.env "select" with
                 | Some "input" | None -> (
                     (* Read non-empty search input fields *)
                     let real_input label =
                       match p_getenv conf.env label with
                       | Some s -> if s = "" then None else Some s
                       | None -> None
                     in
                     match real_input "v" with
                     | Some n -> redirect_or_specify conn conf base n
                     | None -> (
                         match (real_input "fn", real_input "sn") with
                         | Some fn, Some sn ->
                             redirect_or_specify conn conf base (fn ^ " " ^ sn)
                         | Some fn, None ->
                             let conf =
                               {
                                 conf with
                                 env = ("p", Mutil.encode fn) :: conf.env;
                               }
                             in
                             SearchName.print conn conf base Some.specify
                         | None, Some sn ->
                             let conf =
                               {
                                 conf with
                                 env = ("sn", Mutil.encode sn) :: conf.env;
                               }
                             in
                             let alias_cache = Some.AliasCache.create () in
                             Some.search_surname_print conf base alias_cache
                               unknown sn
                         | None, None ->
                             request_issue conn conf base
                               ~key:"missing fn and sn for search"))
                 | Some i ->
                     let p = pget conf base (Driver.Iper.of_string i) in
                     Connection.http_redirect_temporarily conn
                       (Adef.(Util.commd conf ^^^ Util.acces conf base p)
                         :> string))
             | "NOTES" ->
                 w_base (fun conf base ->
                     match p_getenv conf.env "ref" with
                     | Some "on" ->
                         let fnotes =
                           match p_getenv conf.env "f" with
                           | Some f ->
                               Option.value ~default:"" (NotesLinks.file_name f)
                           | None -> ""
                         in
                         NotesDisplay.print_what_links conf base fnotes
                     | _ -> NotesDisplay.print conf base)
             | "NOTES_SEARCH" -> w_base @@ NotesSearchDisplay.print
             | "OK_ADD" -> w_wizard @@ w_base @@ AnomalyDisplay.print_ok_add
             | "OK_DEL" -> w_wizard @@ w_base @@ AnomalyDisplay.print_ok_del
             | "OK_FILE" -> w_wizard @@ w_base @@ AnomalyDisplay.print_ok_file
             | "OK_FOLD" -> w_wizard @@ w_base @@ AnomalyDisplay.print_ok_fold
             | "OA" -> w_base @@ BirthDeathDisplay.print_oldest_alive
             | "OE" -> w_base @@ BirthDeathDisplay.print_oldest_engagements
             | "P" -> (
                 w_base @@ fun conf base ->
                 match p_getenv conf.env "v" with
                 | Some v ->
                     (* m=P&v=fn is a legacy route now served by m=S&p=fn.
                        Rebuild conf.env stripping the legacy keys (m, v, t)
                        and reinjecting the canonical ones in a single
                        traversal. *)
                     let t_value =
                       match p_getenv conf.env "t" with
                       | Some t -> t
                       | None -> ""
                     in
                     let env_clean =
                       List.filter
                         (fun (k, _) -> k <> "m" && k <> "v" && k <> "t")
                         conf.env
                     in
                     let conf =
                       {
                         conf with
                         env =
                           ("m", Mutil.encode "S")
                           :: ("p", Mutil.encode v)
                           :: ("t", Mutil.encode t_value)
                           :: env_clean;
                       }
                     in
                     SearchName.print conn conf base Some.specify
                 | None ->
                     (* Alphabetic first-name index, sortable by F or A. *)
                     AllnDisplay.print_first_names conf base)
             | "PERSO" ->
                 w_base @@ w_person @@ Geneweb.Perso.interp_templ "perso"
             | "PNOC_LOOKUP" ->
                 w_base @@ fun conf base -> PersonPicker.lookup_print conf base
             | "POP_PYR" -> w_base @@ BirthDeathDisplay.print_population_pyramid
             | "PORTRAIT_MOVE_TO_BLASON" ->
                 w_wizard @@ w_lock @@ w_base @@ ImageCarrousel.print_main_c
             | "PORTRAIT_TO_BLASON" ->
                 w_wizard @@ w_lock @@ w_base @@ ImageCarrousel.print_main_c
             | "PLACES" -> w_base @@ PlaceDisplay.print_all_places_surnames
             | "R" -> (
                 w_base @@ fun conf base ->
                 let r_not_found conf q =
                   let title = transl conf "not found" |> Utf8.capitalize_fst in
                   Notif.warning ~title
                     (Printf.sprintf "%s: \"%s\"" title
                        (Util.escape_html q :> string));
                   let conf = Notif.inject_pending conf in
                   match find_person_in_env_pref conf base "e" with
                   | Some p -> RelationDisplay.print conf base p None
                   | None -> SrcfileDisplay.print_welcome conf base
                 in
                 let lookup =
                   PersonLookup.redirect_or_specify ~not_found:r_not_found
                     ~redirect_to_person:(person_selected_with_redirect conn)
                 in
                 match p_getenv conf.env "select" with
                 | Some "input" -> (
                     let c = SearchName.extract_name_components conf base in
                     match p_getenv conf.env "v" with
                     | Some n -> lookup conf base n
                     | None -> (
                         match (c.first_name, c.surname, c.person_name) with
                         | Some fn, Some sn, _ ->
                             lookup conf base (fn ^ " " ^ sn)
                         | Some fn, None, _ -> lookup conf base fn
                         | None, Some sn, _ -> lookup conf base sn
                         | None, None, Some pn -> lookup conf base pn
                         | None, None, None ->
                             request_issue conn conf base
                               ~key:"missing p and n for relation"))
                 | Some i when Option.is_some (int_of_string_opt i) ->
                     RelationDisplay.print conf base
                       (pget conf base (Driver.Iper.of_string i))
                       (find_person_in_env_pref conf base "e")
                 | _ -> (
                     (* All R-case logic must be in a single expression. *)
                     let p1_new = find_person_in_env conf base "1" in
                     let p2_new = find_person_in_env conf base "2" in
                     match (p1_new, p2_new) with
                     | Some p1, Some p2 ->
                         RelationDisplay.print conf base p1 (Some p2)
                     | _ -> (
                         (* Fallback on legacy parameter format. *)
                         let p1_old = find_person_in_env conf base "" in
                         let p2_old = find_person_in_env conf base "1" in
                         match (p1_old, p2_old) with
                         | Some p1, Some p2 ->
                             RelationDisplay.print conf base p1 (Some p2)
                         | Some p1, None ->
                             RelationDisplay.print conf base p1
                               (find_person_in_env_pref conf base "e")
                         | _ ->
                             request_issue conn conf base
                               ~key:"incorrect fallback for relation")))
             | "REQUEST" ->
                 w_wizard @@ fun _ _ ->
                 Output.status conf Code.OK;
                 Output.header conf "Content-type: text/plain";
                 Output.header conf "Connection: close";
                 List.iter
                   (fun s ->
                     Output.print_sstring conf s;
                     Output.print_sstring conf "\n")
                   conf.Config.request
             | "RESET_IMAGE_C_OK" ->
                 w_wizard @@ w_lock @@ w_base @@ ImageCarrousel.print_main_c
             | "RL" -> w_base @@ RelationLink.print
             | "RM" -> w_base @@ RelationMatrixDisplay.print conn
             | "RLM" -> w_base @@ RelationDisplay.print_multi conn
             | "S" | "SN" ->
                 w_base @@ fun conf base ->
                 SearchName.print conn conf base Some.specify
             | "SND_IMAGE_OK" ->
                 w_wizard @@ w_lock @@ w_base @@ ImageCarrousel.print_main_c
             | "SND_IMAGE_C" ->
                 w_base @@ w_person
                 @@ fun conf base p ->
                 Connection.http_redirect_temporarily conn
                   (Adef.(commd conf ^^^ "m=MEDIA&" ^<^ Util.acces conf base p)
                     :> string)
             | "SRC" -> (
                 w_base @@ fun conf base ->
                 match p_getenv conf.env "v" with
                 | Some f -> SrcfileDisplay.print_source conf base f
                 | _ -> request_issue conn conf base ~key:"missing v param")
             | "STAT" ->
                 w_base @@ fun conf _ -> BirthDeathDisplay.print_statistics conf
             | "STATS" -> w_base @@ Statistics.print
             | "TP" -> (
                 w_base @@ fun conf base ->
                 match Util.p_getenv conf.env "v" with
                 | Some f -> (
                     match Util.find_person_in_env conf base "" with
                     | Some p -> Perso.interp_templ ("tp_" ^ f) conf base p
                     | _ ->
                         Perso.interp_templ ("tp0_" ^ f) conf base
                           (Driver.empty_person base Driver.Iper.dummy))
                 | None -> request_issue conn conf base ~key:"missing v param")
             | "TT" -> w_base @@ TitleDisplay.print
             | "UNKNOWN" ->
                 w_wizard @@ w_base @@ w_index @@ UnknownPersons.print
             | "UNKNOWN_OK" ->
                 w_wizard @@ w_lock @@ w_base @@ w_index
                 @@ UnknownPersons.print_ok
             | "UPD" -> w_wizard @@ w_lock @@ w_base @@ UpdateField.print
             | "VIEW_WIZNOTES" when conf.authorized_wizards_notes ->
                 w_wizard @@ w_base @@ WiznotesDisplay.print_view
             | "WIZNOTES" when conf.authorized_wizards_notes ->
                 w_base @@ WiznotesDisplay.print
             | "WIZNOTES_SEARCH" when conf.authorized_wizards_notes ->
                 w_base @@ WiznotesDisplay.print_search
             | _ ->
                 w_base @@ fun conf base ->
                 Notif.error
                   ~title:
                     (Utf8.capitalize
                        (Util.transl conf "NOTIF_TT incorrect request"))
                   (Printf.sprintf
                      (Util.ftransl conf "NOTIF incorrect request %s")
                      (Util.escape_html m :> string));
                 let conf = Notif.inject_pending conf in
                 SrcfileDisplay.print_welcome conf base)
              conf bpath)
      else
        let title _ =
          Printf.sprintf "%s %s %s"
            (transl conf "base" |> Utf8.capitalize_fst)
            conf.bname
            (transl conf "reserved to friends or wizards")
          |> Output.print_sstring conf
        in
        Hutil.rheader conf title;
        let base_name =
          if conf.cgi then Printf.sprintf "b=%s&" conf.bname else ""
        in
        let user = transl_nth conf "user/password/cancel" 0 in
        let passwd = transl_nth conf "user/password/cancel" 1 in
        let referer =
          match Util.extract_value '?' (get_referer conf :> string) with
          | exception Not_found -> ""
          | referer when referer <> "" -> "&" ^ referer
          | _ -> ""
        in
        let oidc_login = oidc_login_link conf in
        let body =
          if conf.cgi then
            Printf.sprintf
              {|
            <input type="text" class="form-control" name="w"
              title="%s/%s %s" placeholder="%s:%s"
              aria-label="password input"
              aria-describedby="username:password" autofocus>
            <label for="w" class="sr-only">%s:%s</label>
            <div class="input-group-append">
              <button type="submit" class="btn btn-primary">OK</button>
            </div>|}
              (transl_nth conf "wizard/wizards/friend/friends/exterior" 2)
              (transl_nth conf "wizard/wizards/friend/friends/exterior" 0)
              passwd user passwd user passwd
          else
            Printf.sprintf
              {|
            <div>
              <ul>
              <li>%s%s <a href="%s?%sw=f%s"> %s</a></li>
              <li>%s%s <a href="%s?%sw=w%s"> %s</a></li>
              %s
              </ul>
            </div> |}
              (transl conf "access" |> Utf8.capitalize_fst)
              (transl conf ":")
              (conf.command :> string)
              base_name referer
              (transl_nth conf "wizard/wizards/friend/friends/exterior" 2)
              (transl conf "access" |> Utf8.capitalize_fst)
              (transl conf ":")
              (conf.command :> string)
              base_name referer
              (transl_nth conf "wizard/wizards/friend/friends/exterior" 0)
              oidc_login
        in
        Output.print_sstring conf
          (Printf.sprintf
             {|
        <form class="form-inline" method="post" action="%s">
          <div class="input-group mt-1">
            <input type="hidden" name="b" value="%s">
            %s
          </div>
        </form>
      |}
             (conf.command :> string)
             conf.bname body);
        Hutil.trailer conf
    in
    if conf.debug then (
      let b, r = Mutil.Bench.bench process in
      Log.debug (fun k -> k "[%s %d] %a" __FILE__ __LINE__ Mutil.Bench.pp b);
      r)
    else process ()

let treat_request conn conf =
  GWPARAM.nb_errors := 0;
  GWPARAM.errors_undef := [];
  GWPARAM.errors_other := [];
  try treat_request conn conf with
  | Update.ModErr _ -> Output.flush conf
  | Driver.Incompatible_format (file, found, expected) ->
      print_incompatible_base conf (file, found, expected)
