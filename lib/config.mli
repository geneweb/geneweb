(** Authentication scheme data type *)
type auth_scheme_kind =
  | NoAuth
  | TokenAuth of token_auth_scheme
  | HttpAuth of http_auth_scheme

and token_auth_scheme = { ts_user : string; ts_pass : string }
(** Authentication via security token *)

(** Authentication via HTTP *)
and http_auth_scheme =
  | Basic of basic_auth_scheme
  | Digest of digest_auth_scheme

and basic_auth_scheme = {
  bs_realm : string;
  bs_user : string;
  bs_pass : string;
}
(** Basic authentication scheme inside {i Autorization} HTTP header *)

and digest_auth_scheme = {
  ds_username : string;
  ds_realm : string;
  ds_nonce : string;
  ds_meth : string;
  ds_uri : string;
  ds_qop : string;
  ds_nc : string;
  ds_cnonce : string;
  ds_response : string;
}
(** Digest authentication scheme inside {i Autorization} HTTP header *)

type output_conf = {
  status : Geneweb_http.Code.status -> unit;
  header : string -> unit;
  body : string -> unit;
  flush : unit -> unit;
}
(** HTTP printer, that prints and sends requests on the user's socket *)

type env = (string * Adef.encoded_string) list

type connections = {
  cn_total : int;
      (** wizards, plus friends and visitors with more than two requests *)
  cn_wizards : int;  (** distinct wizards *)
  cn_friends : int;  (** friends with more than two requests *)
  cn_wizard_list : (string * float) list;
      (** each wizard with the time of their last request *)
  cn_friend_list : (string * float) list;
      (** each named friend with the time of their last request *)
  cn_window : int;  (** size of the observation window, in seconds *)
}
(** Users connected to the base, as counted by the robot module of gwd *)

(** Geneweb configuration data type *)
type config = {
  from : string;
  api_mode : bool;
  manitou : bool;
  supervisor : bool;
  wizard : bool;
  is_printed_by_template : bool;
  debug : bool;
  query_start : float;
  friend : bool;
  oidc : bool;  (** the current session was established through OIDC (SSO) *)
  semi_public : bool;
  just_friend_wizard : bool;
  as_friend : bool;
      (** a wizard viewing the current page with friend rights only
          ([asfriend=on]); not propagated to links *)
  user : string;
  username : string;
  userkey : string;
  user_p_mod : string;
  consent : bool;
  user_iper : Geneweb_db.Driver.iper option;
  auth_scheme : auth_scheme_kind;
  command : string;
  indep_command : string;
  highlight : string;
  lang : string;
  vowels : string list;
  base_lang : string;
      (** Base reference language: [default_lang] of the .gwf, else the
          [--default-lang] server option. Independent of the browser. *)
  default_lang : string;
  browser_lang : string;
  default_sosa_ref : Geneweb_db.Driver.iper * Geneweb_db.Driver.person option;
  authorized_wizards_notes : bool;
  public_if_titles : bool;
  public_if_no_date : bool;
  setup_link : bool;
  access_by_key : bool;
  private_years : int;
  private_months_death : int;
      (** months after a death (or burial) from which the person is visible:
          [private_months_death] of the .gwf, else [private_years_death] years,
          else [private_years] years (12 months each) *)
  private_years_marriage : int;
  hide_names : bool;
  use_restrict : bool;
  no_image : bool;
  no_note : bool;
  bname : string;
  nb_of_persons : int;
  nb_of_families : int;
  cgi_passwd : string;
  env : env;
  uploads : string list;
      (* file fields of a multipart request: [env] holds their content *)
  mutable senv : env;
  mutable henv : env;
  base_env : (string * string) list (* content of .gwf file *);
  allowed_titles : string list Lazy.t;
  denied_titles : string list Lazy.t;
  request : string list;
  lexicon : (string, string) Hashtbl.t;
  charset : string;
  is_rtl : bool;
  left : string;
  right : string;
  auth_file : string;
  border : int;
  mutable n_connect : connections option;
  today : Adef.dmy;
  today_wd : int;
  time : int * int * int;
  ctime : float;
  mutable output_conf : output_conf;
  (* HTTP printer *)
  (* prefix for image urls: the value of -images_prefix in CGI mode,
     "images" otherwise *)
  gw_prefix : string;
  images_prefix : string;
      (* if true, the base name is in the b argument of the query string: ?b=BASE&...
         if false, the base name is the last element of the uri path: .../base?... *)
  etc_prefix : string;
      (* in CGI mode, provides location of etc files to Apache for direct loading *)
  cgi : bool;
  allowed_plugins : string list;
  secret_salt : string option;
      (** Secret salt generated at the server startup. The salt is used in
          form's digests to enhance security. *)
  predictable_mode : bool;
      (** Determine if we are in predictable mode. In this mode, output must not
          depend on random state. *)
  layout : Layout.t;  (** Files and directories of the base [bname]. *)
}
(** Geneweb configuration data type *)

val empty : config
(** A dummy {!type:config} value, with uninitialized fields. Used for testing
    purpose *)
