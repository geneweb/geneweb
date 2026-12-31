(* Copyright (c) 1998-2007 INRIA *)
open Config
open Def

val hash_file_cached : string -> string option
(** [hash_file_cached path] Like [hash_file], but memoizes by file modification
    time to avoid recomputing the hash on repeated calls. *)

val resolve_asset_file : Config.config -> string -> string
(** [resolve_asset_file conf name] Find and return the full filesystem path for
    asset [name] according to base directory and Secure.assets(). *)

val is_welcome : bool ref

val read_base_env : Layout.t -> string -> bool -> (string * string) list
(** [read_base_env layout gw_prefix debug] reads the configuration file of the
    base ({!Layout.gwf}). *)

val query_time : config -> float
(** [query_time conf] is the time elapsed since gwd started to handle the
    request of [conf], in seconds. *)

val time_debug : config -> unit
(** Prints the script showing in the "home" section the duration of the request
    and the number of errors of its templates ({!TemplError}), which it lists to
    the wizards. *)

val search_in_assets : string -> string
(** Checks that the file in argument belong to one of the asserts dir (defined
    in the Secure module) *)

val allowed_languages : (string * string) list -> string -> string list
(** [allowed_languages base_env base_lang]: the languages offered by a base,
    those of its variable [languages] and its default one; all the available
    ones when the variable is not set or names none of them. *)

val etc_file_name : Config.config -> string -> string

val open_etc_file : Config.config -> string -> (in_channel * string) option
(** [open_etc_file conf fname] search for template {i etc/fname.txt} inside the
    base directory or inside one of assets directories. Returns input channel
    and the path to given template. *)

val is_full_html_template : config -> string -> bool
(** [is_full_html_template conf fname] returns [true] if the template file
    [fname] contains <!DOCTYPE html> in its first 3 lines, indicating it's a
    complete HTML page rather than a fragment. This is used to determine whether
    HTTP headers should be sent before the template content. *)

val escache_value : Geneweb_db.Driver.base -> Adef.encoded_string
(** Returns the date of the base directory last update *)

val commit_patches : config -> Geneweb_db.Driver.base -> unit
(** Commits the patches and logs the modification *)

val commit_time : float ref
(** Seconds spent writing the patches in {!commit_patches}, added up until gwd
    resets it at the start of a write request. *)

val record_nonce : config -> unit
(** [record_nonce conf] records the nonce of the form posted, if any, as
    applied: the same form posted again is not applied twice ({!FormNonce}). *)

val update_wf_trace : config -> string -> unit

val get_referer : config -> Adef.escaped_string
(** Get referer (the page you came from to the current page) page from HTTP
    request *)

val clean_html_tags : string -> string
val clean_comment_tags : string -> string

val json_for_script : Yojson.Safe.t -> string
(** The JSON text to print in a [<script>] element: ['<'] is written [\u003c],
    otherwise a string with [</script>] would close the element. *)

val uri_encode : string -> string
val uri_decode : string -> string

val html : ?content_type:string -> config -> unit
(** Prints HTTP response headers with giving content type (default :
    {i text/html}) on the socket. *)

val unauthorized : config -> string -> unit
(** Prints HTTP response with code 401 (Unauthorized) and error page with giving
    message *)

val commd :
  ?excl:string list ->
  ?trim:bool ->
  ?pwd:bool ->
  ?henv:bool ->
  ?senv:bool ->
  config ->
  Adef.escaped_string
(** Returns link to the current command (database name after domain name and
    port in url) with query string that containts bindings from [conf.henv] and
    [conf.senv]. Doesn't add binding [(k,v)] when:
    - k = "oc" or "ocz" and v = "0"
    - v = "" *)

val prefix_base : config -> Adef.escaped_string
val prefix_base_password : config -> Adef.escaped_string

val hidden_env_aux : config -> (string * Adef.encoded_string) list -> unit
(** [hidden_env_aux env] Creates a hidden HTML input for every key and value in
    [env]. *)

val hidden_env : ?senv:bool -> config -> unit
(** [hidden_env conf] emits [conf.henv] then [conf.senv] as hidden form inputs.
    With [~senv:false], only [conf.henv] is emitted: use it on forms that start
    a new navigation rather than continue the current one. [conf.senv] carries
    the state of the computation in progress ([em], [ei], [et], [long],
    [spouse]); a search form that reconducts it resolves its result as a
    relationship target instead of displaying the person. *)

val hidden_textarea : config -> string -> Adef.encoded_string -> unit

val hidden_input : config -> string -> Adef.encoded_string -> unit
(** [hidden_input conf k v] *)

val hidden_input_s : config -> string -> string -> unit
(** [hidden_input_s conf k v] *)

val submit_input : config -> string -> Adef.encoded_string -> unit
(** [submit_input conf k v] *)

val nobtit :
  config ->
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.person ->
  Geneweb_db.Driver.title list
(** [nobtit conf base p] returns list of titles of [p] from the [base] that
    respects constraints imposed by [conf.allowed_titles] and
    [conf.denied_titles] *)

val authorized_age :
  config -> Geneweb_db.Driver.base -> Geneweb_db.Driver.person -> bool
(** Alias to !GWPARAM.p_auth *)

val age_days :
  Config.config ->
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.person ->
  int option
(** Returns age in days, calendar-aware via [Date.to_sdn].

    For dead persons whose death date is known and complete enough to derive an
    SDN, computes (death_sdn - birth_sdn). For other persons, computes
    (today_sdn - birth_sdn) using [conf.today].

    Returns [None] when birth date is missing, when neither birth nor death dmy
    holds enough day/month to derive an SDN with the appropriate calendar
    context, or when arithmetic raises.

    Calendar handling follows the project convention: for dmy with day > 0 &&
    month > 0, the dmy has been normalized to Gregorian and we pass
    [~from:Adef.Dgregorian]; for partial dmy, the original calendar tag is used.
*)

val start_with : string -> int -> string -> bool
(** [start_with s i p] check substring p within string s starting at i. performs
    a locercase_ascii before testing *)

val starts_with : string -> string -> bool
(** [starts_with s p] check substring p at start of string s. *)

val start_with_vowel : config -> string -> bool
val access_status : Geneweb_db.Driver.person -> string

val acces_n :
  config ->
  Geneweb_db.Driver.base ->
  Adef.escaped_string ->
  Geneweb_db.Driver.person ->
  Adef.escaped_string
(** Returns URL query string to access nth person (e.g. for person 2 in url:
    p2=foo&n2=bar&oc2=1 *)

val acces :
  config ->
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.person ->
  Adef.escaped_string

val family_acces :
  config ->
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.ifam ->
  Geneweb_db.Driver.person ->
  Adef.escaped_string
(** [family_acces conf base ifam ctx] returns the URL parameters giving the
    family [ifam] reached from its member [ctx]: the key of [ctx], the key of
    the spouse as [p2], [n2], [oc2], and [f], the rank of the family among the
    families of [ctx] with that spouse, omitted when 0; without a spouse key,
    [f] ranks all the families of [ctx]. Returns [i] and [ip] when [ctx] has no
    key (see {!acces}). *)

val accessible_by_key :
  config ->
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.person ->
  string ->
  string ->
  bool
(** [accessible_by_key conf base p fn sn] Tells if Geneweb_db.Driver.person
    could be accessed by his first name and surname

    i.e. current base configuration and user rights allow this and person's name
    is suitable for searching by key (e.g. `? ?` is not) *)

val geneweb_link :
  config -> Adef.escaped_string -> Adef.safe_string -> Adef.safe_string
(** [geneweb_link conf href s] Returns HTML link to actual geneweb's command
    (database name) with additional (to those defind by [commd]) argument [href]
    and [s] as textual content of the link. *)

val wprint_geneweb_link :
  config -> Adef.escaped_string -> Adef.safe_string -> unit
(** Prints on the socket link created by [geneweb_link]. *)

val is_restricted :
  config -> Geneweb_db.Driver.base -> Geneweb_db.Driver.iper -> bool
(** Tells if person is restrited to acccess. If mode `use_restrict` is disabled
    returns always [false]. *)

val is_hidden : Geneweb_db.Driver.person -> bool
(** Tells if person is hiden (if his surname is empty) *)

val is_public :
  config -> Geneweb_db.Driver.base -> Geneweb_db.Driver.person -> bool
(** [is_public conf base p] tells whether a visitor can see the data of [p] (see
    {!GWPARAM.p_auth}). *)

val private_txt : config -> string -> string

val pget_opt :
  config ->
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.iper ->
  Geneweb_db.Driver.person option
(** Returns person option with giving id from the base. Wrapper around
    `Geneweb_db.poi` defined such as:
    - Some ip: if user have permissions or `use_restrict` disabled.
    - None: if `conf.use_restrict` (option defined in .gwf file): checks that
      the user has enought rights to see corresponding person (see
      `authorized_age`). If the user does not have enought permissions, returns
      None. *)

val pget :
  config ->
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.iper ->
  Geneweb_db.Driver.person
(** Value of [pget_opt], map None to empty_person *)

val visible_in_search :
  config -> Geneweb_db.Driver.base -> Geneweb_db.Driver.person -> bool
(** Tells if a person read from a name index may appear in search results: first
    name and surname non-empty, not both ["?"] (a person with one name ["?"] is
    found by the other one), names that can be shown (see [GWPARAM.p_auth_sp]),
    and not restricted (see [is_restricted]). *)

val visible_in_search_ip :
  config -> Geneweb_db.Driver.base -> Geneweb_db.Driver.iper -> bool
(** [visible_in_search] on [Driver.poi base ip]. *)

val string_gen_person :
  Geneweb_db.Driver.base ->
  ( Geneweb_db.Driver.iper,
    Geneweb_db.Driver.iper,
    Geneweb_db.Driver.istr )
  gen_person ->
  (Geneweb_db.Driver.iper, Geneweb_db.Driver.iper, string) gen_person
(** Remplaces string ids inside person's entry by their actual string value. *)

val string_gen_family :
  Geneweb_db.Driver.base ->
  ( Geneweb_db.Driver.iper,
    Geneweb_db.Driver.ifam,
    Geneweb_db.Driver.istr )
  gen_family ->
  (Geneweb_db.Driver.iper, Geneweb_db.Driver.ifam, string) gen_family
(** Remplaces string ids inside family's entry by their actual string value. *)

val gen_person_text :
  ?escape:bool ->
  ?html:bool ->
  ?sn:bool ->
  ?p_first_name:(Geneweb_db.Driver.base -> Geneweb_db.Driver.person -> string) ->
  ?p_surname:(Geneweb_db.Driver.base -> Geneweb_db.Driver.person -> string) ->
  config ->
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.person ->
  Adef.safe_string
(** Returns person's first name and surname HTML description depending on :
    - his public name
    - his qualifiers If person is hiden returns ".....". If person's names are
      hiden or access to them is denied returns "x x"
    - if [html=false], doesn't encapsulates description in HTML tag <em>.
    - if [sn=false], doesn't display surname *)

val gen_person_title_text :
  (config ->
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.person ->
  Adef.safe_string ->
  Adef.safe_string) ->
  config ->
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.person ->
  Adef.safe_string
(** [gen_person_title_text reference paccess conf base p] returns HTML structure
    of person that describes person's first name surname and main title.
    [reference] is used to either encapsulate structure in the link (or other
    type of maniplations). *)

val main_title :
  config ->
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.person ->
  Geneweb_db.Driver.title option
(** Returns main person's title. If person doesn't have it, then returns first
    title from the list. *)

val titled_person_text :
  config ->
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.person ->
  Geneweb_db.Driver.title ->
  Adef.safe_string
(** [titled_person_text conf base p t] The name of [p] to print before its title
    [t]: the name under which [p] bears this title when it has one, else the
    name of [p] without its surname, or the end of it, when it is the domain of
    [t]. Where [t] does not follow, use {!gen_person_text}. *)

val one_title_text :
  Geneweb_db.Driver.base -> Geneweb_db.Driver.title -> Adef.safe_string
(** Returns HTML representation of title's identifier with its place (if exists)
*)

val person_title_text :
  config ->
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.person ->
  Adef.safe_string
(** Returns HTML structure of person that describes person's first name surname
    and main title. Calls [gen_person_title_text] with [no_reference]. *)

val person_title :
  config ->
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.person ->
  Adef.safe_string
(** Returns HTML representation of person's main title (or first title if main
    doesn't exists). If person doesn't have a title or if access to person isn't
    granted returns empty string *)

val child_of_parent :
  ?link:bool ->
  config ->
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.person ->
  Adef.safe_string
(** [child_of_parent ?link conf base p] is "son/daughter/child of <father> and
    <mother>" for [p] (lexicon entry ["son of %1 and %2"]), or of its only known
    parent, empty without parents. The father's surname is omitted when it is
    [p]'s. With [link], the parents are links to their pages. *)

val mod_ind_link :
  config ->
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.person ->
  Adef.safe_string ->
  Adef.safe_string
(** [mod_ind_link conf base p s] creates a hyperlink to the form modifying the
    person [p], given by key or by index as {!acces} does, with the text [s]. If
    [s] is empty, it defaults to print a wrench icon. Returns [s] alone for a
    hidden person, with [cgl=on], or when not a wizard. *)

val reference :
  config ->
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.person ->
  Adef.safe_string ->
  Adef.safe_string
(** [reference conf base p desc] returns HTML link to the person where [desc] is
    content of the link (generaly his first name and surname description). If
    person is hidden returns [desc] (do not create link).

    Relationship-selection parameters ([em], [ei], [et]) are propagated so that
    listing pages can be used to pick a target, and stripped where the
    relationship is being displayed and person links must lead to the person
    page: the [R], [RL] and [RLM] routes, and requests with no [m] at all, which
    is how [person_selected] reaches the relationship display from [senv]. *)

val reference_noid :
  config ->
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.person ->
  Adef.safe_string ->
  Adef.safe_string
(** Same as {!reference} without the [id] attribute; the same [em], [ei], [et]
    rule applies. *)

val no_reference :
  config ->
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.person ->
  Adef.safe_string ->
  Adef.safe_string
(** [reference conf Geneweb_db.Driver.base p desc] returns [desc] without
    creating a link *)

val referenced_person_title_text :
  config ->
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.person ->
  Adef.safe_string
(** Retruns HTML link to the person that contains its first name, surname and
    person's nobility title. Calls [gen_person_title_text] with [reference]. *)

val referenced_person_text :
  config ->
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.person ->
  Adef.safe_string
(** Returns HTML link to the person that contains its first name and surname. *)

val referenced_person_text_without_surname :
  config ->
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.person ->
  Adef.safe_string
(** Returns HTML link to the person that contains its first name. *)

val update_family_loop :
  config ->
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.person ->
  Adef.safe_string ->
  Adef.safe_string

val p_getenv : Config.env -> string -> string option
(** Returns value associated to the label in environnement *)

val p_mod : Config.config -> string
(** Layout of the person page: the [p_mod] of the request, else the preference
    of the signed-in user, else the [p_mod] of the base. An empty [p_mod] in the
    request asks for the layout of the base. *)

val p_getenv_notrim :
  (string * Adef.encoded_string) list -> string -> string option
(** [p_getenv_notrim env label] like [p_getenv] but preserves leading/trailing
    spaces *)

val p_getint : Config.env -> string -> int option
(** Returns integer value associated to the label in environnement *)

val limit_anc : config -> int
(** [limit_anc conf] is the largest number of generations of ancestors the tools
    show: [max_anc_level] of the [.gwf], 7 when unset. A bound set by the
    administrator for the load of the server and the privacy of the data, never
    a number of generations to show by default. *)

val limit_desc : config -> int
(** [limit_desc conf] is {!limit_anc} for the descendants: [max_desc_level] of
    the [.gwf], 5 when unset. *)

val limit_anc_tree : config -> int
(** [limit_anc_tree conf] bounds the trees of ancestors: [max_anc_tree] of the
    [.gwf], {!limit_anc} when unset, never above it. *)

val limit_desc_tree : config -> int
(** [limit_desc_tree conf] bounds the trees of descendants: [max_desc_tree] of
    the [.gwf], 4 when unset, never above {!limit_desc}. *)

val create_env : Adef.encoded_string -> Config.env
(** Create association list from the query part of a URL. (i.e. a list of
    key-value separated by `&` or `;`) *)

val is_upload : string list -> string -> bool
(** [is_upload uploads k]: [k] is one of the file fields [uploads] of a
    multipart request, or its [_name] or [_type] companion. *)

val link_env : Config.config -> Config.env -> Config.env
(** [link_env conf env] is [env] without the file fields of the request
    ([conf.uploads]): the content of a sent file has no place in the links of a
    page. *)

val string_of_place : config -> string -> Adef.escaped_string
val raw_string_of_place : config -> string -> string
val place_of_string : config -> string -> place option
val allowed_tags_file : string ref

val body_prop : config -> string
(** Returns additional attributes for <body> tag from [config] (defined in .gwf
    file). *)

val message_to_wizard : config -> unit
(** Prints all messages sent to wizard (or friend) on the socket. Messages are
    located in {i <basename>/etc/mess_wizzard.txt} (messages destinated to all
    wizards) and in {i <basename>/etc/mess_wizzard_<user>.txt} (messages
    destinated to considered wizard). *)

val hexa_string : string -> string

val surname_particle : Geneweb_db.Driver.base -> string -> string
(** [surname_particle base sn] Extract the particle of [sn] if there is one. The
    list of particles to use is defined in [base]. *)

val surname_without_particle : Geneweb_db.Driver.base -> string -> string
(** [surname_without_particle base sn] Remove the particle of [sn] if there is
    one. The list of particles to use is defined in [Geneweb_db.Driver.base]. *)

val specify_homonymous :
  config -> Geneweb_db.Driver.base -> Geneweb_db.Driver.person -> bool -> unit

val get_approx_birth_date_place :
  config ->
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.person ->
  Adef.date option * Adef.safe_string

val get_approx_death_date_place :
  config ->
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.person ->
  Adef.date option * Adef.safe_string

type ('a, 'b) format2 = ('a, unit, string, 'b) format4

val check_format : ('a, 'b) format2 -> string -> ('a, 'b) format2 option

val transl : config -> string -> string
(** Find translation of given keyword in [conf.lexicon]. Keywords used to be its
    english translation but can be any string. The mark at the end of a
    translation for its object, [" +before"] or a case ([" :a:"]), is left out:
    see {!transl_decline}. *)

val transl_nth : config -> string -> int -> string
(** [transl_nth conf w n] translate word [w] and returns [n]'th field of its
    translation (with [nth_field]). *)

val simple_decline : config -> string -> string

val transl_decline : config -> string -> string -> string
(** [transl_decline conf w s] is the translation of [w] with its object [s]:
    after it, or before it when the translation ends with [" +before"] ([add]:
    "Bild hinzufügen" in German), and in the case that ends the translation, if
    any ([:a:]). *)

val ftransl : config -> ('a, 'b) format2 -> ('a, 'b) format2
val ftransl_nth : config -> ('a, 'b) format2 -> int -> ('a, 'b) format2
val fcapitale : ('a, 'b) format2 -> ('a, 'b) format2

val nth_field : string -> int -> string
(** [nth_field str n] gets [n]'th field of string that separate its fields with
    "/". Example :
    - nth_field "a/b/</c>/d" 0 = a
    - nth_field "a/b/</c>/d" 1 = b
    - nth_field "a/b/</c>/d" 2 = </c>
    - nth_field "a/b/</c>/d" 3 = d *)

val nb_fields : string -> int
(** [nb_fields s] returns the number of ['/']-separated fields in [s], the
    lexicon variant count. Companion of {!nth_field}: [nb_fields "a/b/c" = 3].
*)

val format_args : string -> string list -> string
(** [format_args fmt args] replaces in order the [%s], [%t] and [%d] of [fmt] by
    [args]. An argument preceded by a case mark is declined ([":g:%s"]), another
    one is in the nominative. The result is to be given to {!translate_eval}. *)

val cftransl : config -> string -> string list -> string
(** [cftransl conf key args] is {!format_args} on the translation of [key]. *)

val translate_eval : string -> string

val transl_a_of_b : config -> string -> string -> string -> string
(** [transl_a_of_b conf a b b_raw] Translate "a of b" using [b_raw] for
    declension. i.e. if [b] is wrapped in html, [b_raw] should be that texte
    with no html, and [b_raw] should be [b] otherwise. *)

val transl_args : ?n:int -> config -> string -> (string * string) list -> string
(** [transl_args ?n conf key args] translates [key], keeping its [n]-th
    [/]-separated variant when given, and replaces each [%N] with the displayed
    text of the N-th [(text, raw)] argument. [[x|y]%N] picks [y] when [raw]
    starts with one of the base vowels, [x] otherwise, and [:c:%N] applies
    declension [c]. [raw] is [text] without its HTML. *)

val transl_a_of_gr_eq_gen_lev : config -> string -> string -> string -> string

val std_color : config -> Adef.safe_string -> Adef.safe_string
(** Colorise HTML element with [conf.highlight] color (wrap text in <span> with
    inline style). *)

val index_of_sex : sex -> int
(** Sex index used in translations (0 for male, 1 for female, 2 for neuter) *)

val death_text : config -> sex -> death -> string
(** [death_text conf sex death] is the vital status of a person, agreeing with
    [sex] ([Neuter] for a form valid for both, "mort(e)"): alive, don't know,
    died young, of course dead, or the reason of the death, "died" when it has
    none. The date is left out. *)

val string_of_pevent_name :
  config ->
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.istr gen_pers_event_name ->
  Adef.safe_string

val string_of_fevent_name :
  config ->
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.istr gen_fam_event_name ->
  Adef.safe_string
(** [string_of_fevent_name conf base fevent_name] *)

val string_of_witness_kind : config -> sex -> witness_kind -> Adef.safe_string
(** [string_of_witness_kind conf sex wk] Return the string corresponding to wk
    according to [sex] and [conf]. *)

val string_of_witness_kind_raw : witness_kind -> Adef.safe_string
(** [string_of_witness_kind_raw conf wk] Return the string corresponding to
    generic coding of wk . *)

val relation_txt :
  config -> sex -> Geneweb_db.Driver.family -> (('a -> 'b) -> 'b, 'a, 'b) format

val string_of_decimal_num : config -> float -> string

val person_exists :
  config -> Geneweb_db.Driver.base -> string * string * int -> bool
(** test if person exists using fn, sn, oc as arguments *)

val mark_if_not_public :
  config -> Geneweb_db.Driver.base -> string * string * int -> bool
(** used by Roglo to flag persons that should be public and are not. Active only
    if url contains red_if_not_public=on *)

val husband_wife :
  ?buf:Buffer.t ->
  config ->
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.person ->
  bool ->
  Adef.safe_string
(** returns a string listing the spouses of a person [bool] if true return all
    spouses otherwise the first one only optionally writes directly into the
    provided [Buffer.t] *)

val find_person_in_env :
  config -> Geneweb_db.Driver.base -> string -> Geneweb_db.Driver.person option
(** [find_person_in_env conf base suff] Reconstitutes the key of a person from
    [conf.env], using ["i" ^ suff] or ["n" ^ suff] + ["p" ^ suff] +
    ["oc" ^ suff] *)

val find_person_in_env_pref :
  config -> Geneweb_db.Driver.base -> string -> Geneweb_db.Driver.person option
(** [find_person_in_env_pref conf base prefix] Same as [find_person_in_env]
    except that it uses a prefix instead of a suffix. *)

val find_ctx_person_in_env :
  config -> Geneweb_db.Driver.base -> Geneweb_db.Driver.person option
(** [find_ctx_person_in_env conf base] returns the person a form is reached
    from: [ip] or [pp], [np], [ocp], else [i] or [p], [n], [oc]. *)

val find_family_in_env :
  config ->
  Geneweb_db.Driver.base ->
  (Geneweb_db.Driver.ifam * Geneweb_db.Driver.person option) option
(** [find_family_in_env conf base] returns the family given in [conf.env] with
    the person it is reached from: by index [i] with [ip], or by keys as
    {!family_acces} gives them. *)

val with_index_env :
  config ->
  Geneweb_db.Driver.ifam option ->
  Geneweb_db.Driver.person option ->
  config
(** [with_index_env conf ifam ctx] returns [conf] with [i] set to [ifam] and
    [ip] to [ctx] as indexes, for forms whose hidden fields and next steps read
    them. *)

(* Recherche le sosa uniquement dans le fichier gwf *)
val default_sosa_ref :
  config -> Geneweb_db.Driver.base -> Geneweb_db.Driver.person option

val find_sosa_ref :
  config -> Geneweb_db.Driver.base -> Geneweb_db.Driver.person option

val update_gwf_sosa :
  config ->
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.iper * (string * string * int) ->
  unit

val get_server_string : config -> string
(** Returns server host name with its port number (if different from 80). *)

val get_request_string : config -> string
(** Returns request string. Request string has format {i scriptname?querystring}
    where scriptname is a path to the script in URI. *)

val get_protocol : config -> string
(** Returns "https" if request came through HTTPS proxy (via X-Forwarded-Proto
    header) or if server port is 443, otherwise "http". *)

val create_topological_sort :
  config ->
  Geneweb_db.Driver.base ->
  (Geneweb_db.Driver.iper, int) Geneweb_db.Collection.Marker.t

val p_of_sosa :
  config ->
  Geneweb_db.Driver.base ->
  Geneweb_sosa.t ->
  Geneweb_db.Driver.person ->
  Geneweb_db.Driver.person option
(** [p_of_sosa conf base sosa p0] Get the sosa [sosa] of [p0] if it exists *)

val branch_of_sosa :
  config ->
  Geneweb_db.Driver.base ->
  Geneweb_sosa.t ->
  Geneweb_db.Driver.person ->
  Geneweb_db.Driver.person list option
(** [branch_of_sosa conf base sosa p0] Get all the lineage to go from [p0]'s
    ancestor with sosa number [sosa] to [p0] *)

val old_branch_of_sosa :
  config ->
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.iper ->
  Geneweb_sosa.t ->
  (Geneweb_db.Driver.iper * sex) list option
(** @deprecated Use [branch_of_sosa] instead *)

val old_sosa_of_branch :
  config ->
  Geneweb_db.Driver.base ->
  (Geneweb_db.Driver.iper * sex) list ->
  Geneweb_sosa.t
(** @deprecated Use [sosa_of_branch] instead *)

val only_printable : string -> string
(** Complete input sanitization: removes invisible Unicode chars, ASCII control
    chars, and trims. Used before saving user input *)

val only_printable_or_nl : string -> string
(** Same as [only_printable] but also accepts newlines. *)

type char_category = [ `Control | `Invisible | `Space | `ZeroWidth ]

type clean_options = {
  remove_control : bool;
  remove_invisible : bool;
  remove_zero_width : bool;
  normalize_spaces : bool;
  keep_newlines : bool;
  keep_tabs : bool;
}

val clean_string : ?options:clean_options -> string -> string
(** Generic string cleaning with configurable options. With [remove_control], C0
    controls and DEL become spaces and C1 controls, which stand for a character
    lost in a wrong decoding, are dropped. *)

val get_problem_char_name : int -> string option
(** Get Unicode character name for a problematic character code. *)

val get_problem_chars_codes : char_category -> int list
(** Get list of Unicode code points for given category. *)

val get_unicode_point : string -> int -> int * int
(** Parse UTF-8 char at position, returns (codepoint, bytes_count). *)

val relation_type_text : config -> relation_type -> int -> Adef.safe_string
val rchild_type_text : config -> relation_type -> int -> Adef.safe_string

val has_nephews_or_nieces :
  config -> Geneweb_db.Driver.base -> Geneweb_db.Driver.person -> bool

val doctype : Adef.safe_string

val group_by_initial : ('a -> string) -> 'a list -> (string * 'a list) list
(** [group_by_initial name list] cuts [list], sorted by [name] with
    [Gutil.alphabetic_order], into its letters ({!Collation.initial}), in the
    order of the list. *)

val print_alphab_list :
  config -> ?prefix:string -> ('a -> string) -> ('a -> unit) -> 'a list -> unit
(** [print_alphab_list conf ~prefix name print_elem list] prints [list], sorted
    by [name] with [Gutil.alphabetic_order]. A list of more than 20 elements is
    cut into its letters, with a link to each of them at the top; [prefix]
    begins their anchors. *)

val short_f_month : int -> string

(* Reading password file *)

type auth_user = { au_user : string; au_passwd : string; au_info : string }
(** Authenticated user from from authorization file. *)

val read_gen_auth_file : string -> string -> auth_user list
(** Read all authenticated users with their passwords from authorization file
    (associated to {i "wizard_passwd_file"} in [conf.base_env]) *)

val is_that_user_and_password : auth_scheme_kind -> string -> string -> bool
(** [is_that_user_and_password auth_sheme user paswd] verify if given user with
    his password correspond to the authentication scheme. *)

(* Searching *)

val apostrophe_length : string -> int -> int
(** [apostrophe_length s i] is the byte length of the apostrophe at byte [i] of
    [s]: 1 for ['], 3 for the typographic apostrophe ’ (U+2019), 0 if there is
    none. *)

val in_text : bool -> string -> string -> bool
(** [in_text case_sens s m] is [true] if [s] occurs in the text of [m] (outside
    HTML tags, wiki links compared on their displayed text). When [case_sens] is
    [false], the comparison ignores case and accents, and the typographic
    apostrophe ’ is equal to ['] (this also applies to {!find_in_text} and
    {!html_highlight}). *)

val start_equiv_with : bool -> string -> string -> int -> int option
(** [start_equiv_with case_sens s m i] is [Some j] if [s] occurs in [m] at
    exactly byte [i], [j] being the end of the occurrence, compared as by
    {!in_text}; [None] otherwise. [Some i] if [s] is empty. *)

val find_in_text : bool -> string -> string -> int -> (int * int) option
(** [find_in_text case_sens s m i] is the first occurrence of [s] in the plain
    text [m] starting at or after byte [i], as [Some (start, stop)] byte offsets
    ([stop] excluded). Comparison follows [in_text]: exact when [case_sens],
    otherwise insensitive to case, accents and apostrophe style. [None] if [s]
    is empty or not found. *)

val html_highlight : bool -> string -> string -> string

val columns_attrs : ?wide:bool -> 'a list -> string
(** [columns_attrs ?wide l] returns the attributes laying out a list of the
    length of [l] in as many columns as the page width allows, with at least 15
    elements per column, centered; [""] for a list fitting one column. [wide]
    (default [false]) widens the columns for longer elements such as persons. *)

val columns_style : ?wide:bool -> int -> string
(** [columns_style ?wide n] is {!columns_attrs} for a list of [n] lines, such as
    elements and their headings. *)

val wide_list : 'a list -> bool
(** [wide_list l] tells whether a list of the length of [l] needs more columns
    than a [container] holds, that is a [container-fluid] page. *)

val wprint_in_columns :
  config -> ('a -> string) -> ('a -> unit) -> 'a list -> unit
(** [wprint_in_columns conf order wprint_elem list] prints the sorted [list]
    with [wprint_elem]. A list longer than one column is grouped under the
    letters of [order] (see {!group_by_initial}), each heading counting as three
    elements, and laid out in columns (see {!columns_attrs}). *)

val is_hide_names : config -> Geneweb_db.Driver.person -> bool
(** Tells if the names of a [Private] person are hidden, with [conf.hide_names].
    It says nothing about the other living persons: to know whether the names of
    a person can be shown, use [GWPARAM.p_auth_sp]. *)

val reduce_list : int -> 'a list -> 'a list
(** [reduce_list n l] takes [n] first elements from the list [l] *)

val gen_print_tips : config -> Adef.safe_string -> unit
(** Print a tip with the specified text *)

val print_tips_relationship : config -> unit
(** Print a tip that tells to
    {i Click an individual below to calculate the family link.} *)

val images_prefix : config -> string
(** get value of images_prefix *)

val get_opt : config -> string -> bool -> bool
(** get option value for evar "im", "sp", "ma". Default value is defined by
    third param *)

val display_options : config -> Adef.escaped_string

val make_key :
  Geneweb_db.Driver.base ->
  ( Geneweb_db.Driver.iper,
    Geneweb_db.Driver.iper,
    Geneweb_db.Driver.istr )
  Def.gen_person ->
  string * string * int
(** make a tuple (first_name, surname, occ) apply Name.lower *)

val name_key : Geneweb_db.Driver.base -> string -> string
(** [name_key base name] is [name], with particles put at the end of the string
    instead of the beginning. *)

val escape_html : string -> Adef.escaped_string
(** [escape_html str] replaces '&', '"', '\'', '<' and '>' with their
    corresponding character entities (using entity number) *)

val event_symbol : Config.config -> string -> string
(** [event_symbol conf name] is the compact event marker for [name] (one of
    ["birth"], ["baptism"], ["marriage"], ["death"], ["burial"]) used by the m=L
    "list by place" view. Read from the base [.gwf] key [evt_symbol_<name>],
    falling back to the built-in defaults [o ~ & + x]. Independent from the
    date-display keys [birth_symbol]/[death_symbol]. The result is HTML-escaped.
    Exposed to templates as [%evt_symbol.<name>;]. *)

val is_script_url : string -> bool
(** [is_script_url s] tells if [s] contains ["javascript:"], whatever its case
    and the control characters inside it. *)

val safe_html : string -> Adef.safe_string
(** [safe_html s] sanitizes [s] element in order to fix ill-formed HTML input
    and to prevent XSS injection

    It removes any tag which is not allowed by geneweb. It removes all
    attributes starting with ["on"]. It removes any attribute when the value is
    refused by {!is_script_url}. Text is escaped using [escape_html]. *)

val string_with_macros :
  config -> (char * (unit -> string)) list -> string -> string
(** [string_with_macros conf env s] Return a string with "%x" macro (single
    letter) replaced by their value. Special case for %vxxx which expands to the
    value of var_xxx from base environment *)

val is_empty_name : Geneweb_db.Driver.person -> bool
(** [is_empty_name p] [false] if we knwon the first name or the last name of
    [p]. *)

val select_desc :
  config ->
  Geneweb_db.Driver.base ->
  int ->
  (Geneweb_db.Driver.iper * int) list ->
  (Geneweb_db.Driver.iper, Geneweb_db.Driver.person) Hashtbl.t
(** [select_desc conf base gen_desc ips] From [ips], a list matching ipers to a
    number of maximum generations, get spouses and descendants of ipers up to
    these corresponding generations. *)

val select_mascdesc :
  config ->
  Geneweb_db.Driver.base ->
  (Geneweb_db.Driver.iper * int) list ->
  int ->
  (Geneweb_db.Driver.iper, Geneweb_db.Driver.person) Hashtbl.t
(** [select_ascdesc conf base ips gen_desc] Get maximum ascendants with
    {!val:select_masc}, and get their desc with {!val:select_desc} *)

val sprintf_today : Config.config -> Adef.safe_string
(** [sprintf_today confo] Uses {!val:Mutil.sprintf_date} in order to print
    datetime defined in [conf]. *)

val name_with_roman_number : string -> string option
(** Convert arabic numerals to roman numerals. [Some result] is returned if
    there are numerals, [None] if not. *)

val cut_words : string -> string list
(** [cut_words str] Same output as
    [String.split_on_char ' ' s |> List.map String.trim |> List.filter ((<>)
     "")] *)

val designation :
  Geneweb_db.Driver.base -> Geneweb_db.Driver.person -> Adef.escaped_string
(** [designation base p] is [Gutil.designation base p |> escape_html] *)

val has_children : Geneweb_db.Driver.base -> Geneweb_db.Driver.person -> bool
val get_bases_list : ?format_fun:(string -> string) -> unit -> string list

val test_cnt_d : config -> string
(** tests if cnt_d exists and creaets it if needed *)

val extract_value : char -> string -> string
(** [extract_value delimiter s] Assuming that the string [s] is of the form
    [key=value], where = stands for a one char [delimiter], this function
    extracts the value.
    @raise Not_found if [s] does not contain exactly one delimiter. *)

val sys_to_note_link : string -> string
(** convert system path (a/b/c) to note_link format (a:b:c) *)

val note_link_to_sys : string -> string
(** convert note_link path (a:b:c) to system format (a/b/c) *)

val find_persons_in_env :
  config -> Geneweb_db.Driver.base -> (string * Geneweb_db.Driver.person) list
(** [find_persons_in_env conf base] returns the persons given in [conf.env] by
    index ([i1], [i2]...) or by key ([p1], [n1], [oc1]...), with their number as
    a string, in order. Persons not found or not visible are skipped; the list
    ends at the first number with neither [i] nor [n]. *)

val print_loading_overlay :
  Config.config -> ?custom_translation_key:string -> unit -> unit
(** [print_loading_overlay conf ?custom_translation_key ()] generates a loading
    overlay with a spinner and message. Uses the translation key
    [waiting overlay] by default, or the provided custom translation key. The
    overlay is initially hidden and can controlled via JavaScript functions. *)

type evar_button = { evar : string; text : string }

val evar_buttons : config -> string -> evar_button list -> string -> unit
(** evar_button conf query_string evar evar_text title_text creates a button to
    toggle evar *)

val url_set_aux : config -> string -> string list -> string list -> string
(** *)
