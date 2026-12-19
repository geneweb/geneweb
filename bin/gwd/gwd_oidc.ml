open Geneweb
open Config
module Server = Geneweb_http.Server
module Code = Geneweb_http.Code
module Header = Geneweb_http.Header
module Connection = Geneweb_http.Connection

let src = Logs.Src.create ~doc:"OIDC" "OIDC"

module Log = (val Logs.src_log src : Logs.LOG)

(* login state is bound to the browser via a signed cookie, not a server store *)

let session_cookie_name bname = "__Host-gw_oidc_" ^ bname
let login_cookie_name bname = "__Host-gw_oidc_login_" ^ bname

let login_cookie_sig secret ~bname ~state ~nonce ~verifier ~exp =
  let msg =
    String.concat "\000" [ bname; state; nonce; verifier; string_of_int exp ]
  in
  Digestif.SHA256.(
    to_hex (hmac_string ~key:secret ("gw-oidc-login-v1\000" ^ msg)))

(* constant-time HMAC comparison *)
let sig_ok expected_hex provided_hex =
  if String.length provided_hex <> String.length expected_hex then false
  else
    match Digestif.SHA256.of_hex_opt provided_hex with
    | None -> false
    | Some provided -> (
        match Digestif.SHA256.of_hex_opt expected_hex with
        | Some expected -> Digestif.SHA256.equal provided expected
        | None -> false)

let make_login_cookie secret ~bname ~state ~nonce ~verifier ~exp =
  let s = login_cookie_sig secret ~bname ~state ~nonce ~verifier ~exp in
  String.concat "." [ state; nonce; verifier; string_of_int exp; s ]

let parse_login_cookie secret ~bname value =
  match String.split_on_char '.' value with
  | [ state; nonce; verifier; exp_s; s ] -> (
      match int_of_string_opt exp_s with
      | Some exp
        when sig_ok
               (login_cookie_sig secret ~bname ~state ~nonce ~verifier ~exp)
               s
             && float_of_int exp >= Unix.time () ->
          Some (state, nonce, verifier)
      | _ -> None)
  | _ -> None

(* The session is a signed, self-contained cookie (no server-side store):
   base64url(base|acc|user|username|exp|deadline|p_mod) plus an HMAC keyed by
   secret_salt. [deadline] is the absolute session end (0 = none). *)

let session_cookie_sig secret payload =
  Digestif.SHA256.(
    to_hex (hmac_string ~key:secret ("gw-oidc-sess-v1\000" ^ payload)))

let valid_p_mod value =
  let n = String.length value in
  let rec check_pairs i =
    if i = n then true
    else
      let c = value.[i] and d = value.[i + 1] in
      c >= 'a' && c <= 'z' && d >= '0' && d <= '9' && check_pairs (i + 2)
  in
  n <= 30 && (value = "zz" || (n > 0 && n mod 2 = 0 && check_pairs 0))

let make_session_cookie secret ~bname ~acc ~user ~username ~exp ~deadline ~p_mod
    =
  let payload =
    Geneweb_oidc.Oidc.base64url_encode
      (String.concat "\000"
         [
           bname;
           String.make 1 acc;
           user;
           username;
           string_of_int exp;
           string_of_int deadline;
           p_mod;
         ])
  in
  payload ^ "." ^ session_cookie_sig secret payload

let parse_session_cookie secret ~bname value =
  match String.split_on_char '.' value with
  | [ payload; s ] when sig_ok (session_cookie_sig secret payload) s -> (
      match Geneweb_oidc.Oidc.base64url_decode payload with
      | Ok raw -> (
          match String.split_on_char '\000' raw with
          | [ b; acc; user; username; exp_s; deadline_s; p_mod ]
            when b = bname && String.length acc = 1 -> (
              match (int_of_string_opt exp_s, int_of_string_opt deadline_s) with
              | Some exp, Some deadline
                when float_of_int exp >= Unix.time ()
                     && (deadline = 0 || float_of_int deadline >= Unix.time ())
                ->
                  Some (acc.[0], user, username, deadline, p_mod)
              | _ -> None)
          | _ -> None)
      | Error _ -> None)
  | _ -> None

let extract_oidc_cookie request cookie_name =
  let cookie_hdr = Header.extract_param "cookie: " '\n' request in
  if cookie_hdr = "" then None
  else
    let prefix = cookie_name ^ "=" in
    let prefix_len = String.length prefix in
    let pairs = String.split_on_char ';' cookie_hdr in
    let rec find = function
      | [] -> None
      | pair :: rest ->
          let pair = String.trim pair in
          if
            String.length pair > prefix_len
            && String.sub pair 0 prefix_len = prefix
          then
            Some (String.sub pair prefix_len (String.length pair - prefix_len))
          else find rest
    in
    find pairs

let cookie_access ~secret request bname =
  if secret = "" then None
  else
    match extract_oidc_cookie request (session_cookie_name bname) with
    | None -> None
    | Some v -> parse_session_cookie secret ~bname v

type oidc_config = {
  provider_url : string;
  client_id : string;
  client_secret : string;
  redirect_uri : string;
  user_claim : string;
  role_claim : string;
  wizard_role : string;
  friend_role : string;
  person_key_claim : string;
  p_mod_claim : string;
}

let curl_available () =
  match Sys.getenv_opt "PATH" with
  | None -> false
  | Some path ->
      let sep = if Sys.win32 then ';' else ':' in
      let exe = if Sys.win32 then "curl.exe" else "curl" in
      String.split_on_char sep path
      |> List.exists (fun dir ->
          dir <> "" && Sys.file_exists (Filename.concat dir exe))

let enabled base_env =
  match List.assoc_opt "oidc_provider_url" base_env with
  | Some url -> url <> ""
  | None -> false

let missing_required_keys base_env =
  let present k =
    match List.assoc_opt k base_env with Some v -> v <> "" | None -> false
  in
  let has_secret =
    present "oidc_client_secret" || present "oidc_client_secret_file"
  in
  List.fold_right
    (fun (ok, label) acc -> if ok then acc else label :: acc)
    [
      (present "oidc_client_id", "oidc_client_id");
      (has_secret, "oidc_client_secret (or oidc_client_secret_file)");
      (present "oidc_redirect_uri", "oidc_redirect_uri");
    ]
    []

let read_oidc_config base_env =
  match List.assoc_opt "oidc_provider_url" base_env with
  | None | Some "" -> None
  | Some provider_url ->
      let get key default =
        try List.assoc key base_env with Not_found -> default
      in
      let client_id = get "oidc_client_id" "" in
      let client_secret =
        match List.assoc_opt "oidc_client_secret_file" base_env with
        | Some file when file <> "" -> (
            try
              let ic = open_in file in
              let s = String.trim (input_line ic) in
              close_in ic;
              s
            with Sys_error _ | End_of_file ->
              Log.warn (fun k ->
                  k "OIDC: cannot read oidc_client_secret_file %s" file);
              get "oidc_client_secret" "")
        | _ -> get "oidc_client_secret" ""
      in
      let redirect_uri = get "oidc_redirect_uri" "" in
      if client_id = "" || client_secret = "" || redirect_uri = "" then None
      else begin
        if not (curl_available ()) then
          Log.err (fun k ->
              k
                "OIDC is configured for this base but the curl binary was not \
                 found in PATH");
        Some
          {
            provider_url;
            client_id;
            client_secret;
            redirect_uri;
            user_claim = get "oidc_user_claim" "email";
            role_claim = get "oidc_role_claim" "";
            wizard_role = get "oidc_wizard_role" "";
            friend_role = get "oidc_friend_role" "";
            person_key_claim = get "oidc_person_key_claim" "";
            p_mod_claim = get "oidc_p_mod_claim" "";
          }
      end

let oidc_error_page conf msg =
  Log.warn (fun k -> k "authentication failed: %s" msg);
  let title = Util.transl conf "authentication error" |> Utf8.capitalize_fst in
  let body =
    Util.transl conf "authentication failed, retry or contact administrator"
    |> Utf8.capitalize_fst
  in
  let back = Util.transl conf "back" |> Utf8.capitalize_fst in
  Output.status conf Code.Bad_Request;
  Output.header conf "Content-type: text/html; charset=utf-8";
  Output.print_sstring conf "<html><head><title>";
  Output.print_sstring conf title;
  Output.print_sstring conf "</title></head><body><h1>";
  Output.print_sstring conf title;
  Output.print_sstring conf "</h1><p>";
  Output.print_sstring conf body;
  Output.print_sstring conf "</p><p><a href=\"";
  Output.print_sstring conf (Util.escape_html conf.command :> string);
  Output.print_sstring conf "\">";
  Output.print_sstring conf back;
  Output.print_sstring conf "</a></p></body></html>";
  Output.flush conf

let conf_secret conf = match conf.secret_salt with Some s -> s | None -> ""

(* Deferred, so that a cookie set before the request handler runs (session
   renewal) does not commit the response to 200 OK: the handler may still
   answer 404, 401, a redirect, or an image with its own status. *)
let set_cookie conn ~name ~value ~max_age =
  let max_age =
    match max_age with Some n -> Printf.sprintf "; Max-Age=%d" n | None -> ""
  in
  Connection.defer_header conn
    (Printf.sprintf
       "Set-Cookie: %s=%s; Path=/; HttpOnly; Secure; SameSite=Lax%s" name value
       max_age)

let set_login_cookie conn bname value =
  set_cookie conn ~name:(login_cookie_name bname) ~value ~max_age:(Some 600)

let clear_login_cookie conn bname =
  set_cookie conn ~name:(login_cookie_name bname) ~value:"" ~max_age:(Some 0)

let session_timeout base_env =
  match List.assoc_opt "oidc_session_timeout" base_env with
  | Some v -> (
      match int_of_string_opt (String.trim v) with
      | Some n when n > 0 -> n
      | _ -> !Cmd_legacy.login_timeout)
  | None -> !Cmd_legacy.login_timeout

let session_max_age base_env =
  match List.assoc_opt "oidc_session_max_age" base_env with
  | Some v -> (
      match int_of_string_opt (String.trim v) with
      | Some n when n > 0 -> n
      | _ -> 0)
  | None -> 0

let renew_session conn conf ~bname ~acc ~user ~username ~deadline ~p_mod =
  match conf_secret conf with
  | "" -> ()
  | secret ->
      let timeout = session_timeout conf.base_env in
      let exp = int_of_float (Unix.time ()) + timeout in
      let cookie =
        make_session_cookie secret ~bname ~acc ~user ~username ~exp ~deadline
          ~p_mod
      in
      set_cookie conn
        ~name:(session_cookie_name bname)
        ~value:cookie ~max_age:(Some timeout)

let send_redirect conf url =
  Output.header conf "Location: %s" url;
  (* empty body terminates the header block (bare headers do not) *)
  Output.header conf "Content-Length: 0";
  Output.print_sstring conf "";
  Output.flush conf

let handle_oidc_login conn conf base_env bname =
  match (conf_secret conf, read_oidc_config base_env) with
  | "", _ -> oidc_error_page conf "OIDC unavailable: no secret salt configured"
  | _, None ->
      if enabled base_env then
        oidc_error_page conf
          ("OIDC is enabled but incomplete, missing: "
          ^ String.concat ", " (missing_required_keys base_env))
      else oidc_error_page conf "OIDC not configured for this base"
  | _, Some cfg -> (
      match Geneweb_oidc.Oidc.discover cfg.provider_url with
      | Error e ->
          oidc_error_page conf
            (Format.asprintf "%a" Geneweb_oidc.Oidc.pp_error e)
      | Ok provider -> (
          match
            ( Geneweb_oidc.Oidc.generate_state (),
              Geneweb_oidc.Oidc.generate_nonce (),
              Geneweb_oidc.Oidc.generate_code_verifier () )
          with
          | exception (Sys_error _ | End_of_file) ->
              oidc_error_page conf "OIDC unavailable: no CSPRNG (/dev/urandom)"
          | state, nonce, verifier ->
              let exp = int_of_float (Unix.time ()) + 600 in
              let cookie =
                make_login_cookie (conf_secret conf) ~bname ~state ~nonce
                  ~verifier ~exp
              in
              let url =
                Geneweb_oidc.Oidc.authorization_url provider
                  ~client_id:cfg.client_id ~redirect_uri:cfg.redirect_uri ~state
                  ~nonce
                  ~code_challenge:(Geneweb_oidc.Oidc.code_challenge verifier)
              in
              Log.info (fun k -> k "login initiated: base=%s" bname);
              Output.status conf Code.Moved_Temporarily;
              set_login_cookie conn bname cookie;
              send_redirect conf url))

let handle_oidc_callback conn conf base_env from_addr bname =
  let ( let* ) = Result.bind in
  let err_str e = Format.asprintf "%a" Geneweb_oidc.Oidc.pp_error e in
  let result =
    let* () =
      if conf_secret conf = "" then
        Error "OIDC unavailable: no secret salt configured"
      else Ok ()
    in
    let* () =
      match Util.p_getenv conf.env "error" with
      | None -> Ok ()
      | Some err ->
          let desc =
            match Util.p_getenv conf.env "error_description" with
            | Some d -> err ^ ": " ^ d
            | None -> err
          in
          Error ("IdP returned error: " ^ desc)
    in
    let* code =
      match Util.p_getenv conf.env "code" with
      | Some c -> Ok c
      | None -> Error "Missing 'code' parameter in callback"
    in
    let* url_state =
      match Util.p_getenv conf.env "state" with
      | Some s -> Ok s
      | None -> Error "Missing 'state' parameter in callback"
    in
    (* matching the URL state against the login cookie is what stops login CSRF *)
    let* nonce, verifier =
      match extract_oidc_cookie conf.request (login_cookie_name bname) with
      | None -> Error "No login in progress"
      | Some v -> (
          match parse_login_cookie (conf_secret conf) ~bname v with
          | None -> Error "Invalid or expired login state"
          | Some (cookie_state, nonce, verifier) ->
              if String.equal url_state cookie_state then Ok (nonce, verifier)
              else Error "State does not match")
    in
    let* cfg =
      match read_oidc_config base_env with
      | Some cfg -> Ok cfg
      | None -> Error "OIDC not configured"
    in
    let* provider =
      Result.map_error err_str (Geneweb_oidc.Oidc.discover cfg.provider_url)
    in
    let* token_resp =
      Result.map_error err_str
        (Geneweb_oidc.Oidc.exchange_code provider ~client_id:cfg.client_id
           ~client_secret:cfg.client_secret ~redirect_uri:cfg.redirect_uri ~code
           ~code_verifier:verifier)
    in
    let* claims =
      Result.map_error err_str
        (Geneweb_oidc.Oidc.decode_and_validate_id_token ~client_id:cfg.client_id
           ~issuer:provider.issuer ~nonce token_resp.id_token)
    in
    let claim_string path = Geneweb_oidc.Oidc.claim_string claims path in
    let claim_value =
      match claim_string cfg.user_claim with
      | Some v -> v
      | None -> ( match claim_string "sub" with Some v -> v | None -> "")
    in
    let* () =
      if claim_value = "" then
        Error ("No '" ^ cfg.user_claim ^ "' claim found in id_token")
      else Ok ()
    in
    let has_role role =
      role <> "" && cfg.role_claim <> ""
      && Geneweb_oidc.Oidc.claim_has_value claims ~path:cfg.role_claim
           ~value:role
    in
    let acc =
      if has_role cfg.wizard_role then 'w'
      else if has_role cfg.friend_role then 'f'
      else 'v'
    in
    let person_key =
      if cfg.person_key_claim = "" then ""
      else
        match claim_string cfg.person_key_claim with Some v -> v | None -> ""
    in
    let display_name =
      match claim_string "name" with
      | Some v when v <> "" -> v
      | _ -> claim_value
    in
    let username =
      if person_key <> "" then display_name ^ "|" ^ person_key else display_name
    in
    let* () =
      if String.contains claim_value '\000' || String.contains username '\000'
      then Error "claim value contains a NUL byte"
      else Ok ()
    in
    let p_mod =
      if cfg.p_mod_claim = "" then ""
      else
        match claim_string cfg.p_mod_claim with
        | Some v when valid_p_mod v -> v
        | Some "" | None -> ""
        | Some v ->
            Log.warn (fun k ->
                k "OIDC: invalid p_mod in claim %s ignored: %S" cfg.p_mod_claim
                  v);
            ""
    in
    Ok (acc, claim_value, username, p_mod)
  in
  let base_url =
    if Connection.is_cgi conn then conf.command ^ "?b=" ^ bname else bname
  in
  match result with
  | Error msg -> oidc_error_page conf msg
  | Ok ('v', user, _, _) ->
      Log.info (fun k ->
          k "login as visitor (no role): base=%s user=%s from=%s" bname user
            from_addr);
      Output.status conf Code.Moved_Temporarily;
      clear_login_cookie conn bname;
      send_redirect conf base_url
  | Ok (acc, claim_value, username, p_mod) ->
      Log.info (fun k ->
          k "login: base=%s user=%s access=%c from=%s" bname claim_value acc
            from_addr);
      let now = int_of_float (Unix.time ()) in
      let timeout = session_timeout base_env in
      let max_age = session_max_age base_env in
      let exp = now + timeout in
      let deadline = if max_age > 0 then now + max_age else 0 in
      let cookie =
        make_session_cookie (conf_secret conf) ~bname ~acc ~user:claim_value
          ~username ~exp ~deadline ~p_mod
      in
      Output.status conf Code.Moved_Temporarily;
      clear_login_cookie conn bname;
      set_cookie conn
        ~name:(session_cookie_name bname)
        ~value:cookie ~max_age:(Some timeout);
      send_redirect conf base_url

let request_is_post request = Header.extract_param "POST " ' ' request <> ""

let handle_oidc_logout conn conf base_env _from_addr bname =
  let base_url =
    if Connection.is_cgi conn then conf.command ^ "?b=" ^ bname else bname
  in
  (* SameSite=Lax keeps the session cookie off cross-site POSTs (CSRF) *)
  let has_session =
    Option.is_some (cookie_access ~secret:(conf_secret conf) conf.request bname)
  in
  if not (has_session && request_is_post conf.request) then begin
    Output.status conf Code.Moved_Temporarily;
    send_redirect conf base_url
  end
  else begin
    Log.info (fun k -> k "logout: base=%s" bname);
    let logout_target =
      match read_oidc_config base_env with
      | None -> base_url
      | Some cfg -> (
          match Geneweb_oidc.Oidc.discover cfg.provider_url with
          | Error _ -> base_url
          | Ok provider -> (
              match
                Geneweb_oidc.Oidc.logout_url provider ~client_id:cfg.client_id
                  ~post_logout_redirect_uri:cfg.redirect_uri
              with
              | None -> base_url
              | Some url -> url))
    in
    Output.status conf Code.Moved_Temporarily;
    set_cookie conn
      ~name:(session_cookie_name bname)
      ~value:"" ~max_age:(Some 0);
    send_redirect conf logout_target
  end

let handle_mode conn conf mode =
  let base_env = conf.base_env
  and from_addr = conf.from
  and bname = conf.bname in
  match mode with
  (* refused on native Windows; Cygwin has /dev/urandom *)
  | Some ("OIDC_LOGIN" | "OIDC_CALLBACK" | "OIDC_LOGOUT") when Sys.win32 ->
      oidc_error_page conf "OIDC is not available on Windows";
      true
  | Some "OIDC_LOGIN" ->
      handle_oidc_login conn conf base_env bname;
      true
  | Some "OIDC_CALLBACK" ->
      handle_oidc_callback conn conf base_env from_addr bname;
      true
  | Some "OIDC_LOGOUT" ->
      handle_oidc_logout conn conf base_env from_addr bname;
      true
  | None ->
      (* only treat code+state as a callback for a login this browser started *)
      let has_state = Util.p_getenv conf.env "state" <> None in
      let has_code = Util.p_getenv conf.env "code" <> None in
      let has_error = Util.p_getenv conf.env "error" <> None in
      let in_login =
        extract_oidc_cookie conf.request (login_cookie_name bname) <> None
      in
      if
        has_state && (has_code || has_error) && in_login
        && Option.is_some (read_oidc_config base_env)
      then begin
        handle_oidc_callback conn conf base_env from_addr bname;
        true
      end
      else false
  | Some _ -> false
