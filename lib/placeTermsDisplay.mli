val print : Config.config -> Geneweb_db.Driver.base -> unit
(** [m=PLACE_TERMS]: spellings to group.
    - no parameter: the clusters of spellings ({!PlaceTerms.clusters});
    - [c=<cluster key>]: the spellings of a cluster, the spelling to keep and
      the occurrences to merge;
    - [t=<term>]: every context and full place where [term] occurs, with a form
      to rename the checked occurrences;
    - [groups=on]: the places to complete ({!PlaceGroups});
    - [g=<istr>]: a group of places to complete, the complete place to keep and
      the places to replace by it; with [gt=<istr>&p<istr>=on...]: the preview
      of that change;
    - [fix=<rule>]: the places rewritten by a rule of bulk correction
      ({!PlaceFix}), with the form leading to [m=PLACE_TERMS_OK];
    - [s=<prefix>]: index of the terms whose lowered form starts with [prefix]
      (not linked from the pages);
    - [t=<term>] (or [t1], [t2]... for several)
      [&nt=<new term>&o<istr>.<depth>=on...]: preview of that renaming, with the
      form leading to [m=PLACE_TERMS_OK]. *)

val print_ok : Config.config -> Geneweb_db.Driver.base -> unit
(** [m=PLACE_TERMS_OK]: renames the checked occurrences (see {!PlaceRename}) and
    commits. *)

val print_sources : Config.config -> Geneweb_db.Driver.base -> unit
(** [m=SOURCE_TERMS]: sources to group, same layout as [m=PLACE_TERMS].
    - [part=w] (default) or [part=s]: the clusters of spellings of the wizards
      or of the sources ({!SourceTerms.clusters}), the sources chosen by the
      beginning of their key ([s=]);
    - [c=<cluster key>]: the spelling to keep and the spellings to replace;
    - [t1=...&nt=...]: preview, with the form leading to [m=SOURCE_TERMS_OK]. *)

val print_sources_ok : Config.config -> Geneweb_db.Driver.base -> unit
(** [m=SOURCE_TERMS_OK]: replaces the spellings in the source strings (see
    {!PlaceRename.apply}) and commits. *)

val print_occupations : Config.config -> Geneweb_db.Driver.base -> unit
(** [m=OCCU_TERMS]: occupations to group, same layout as [m=SOURCE_TERMS]; each
    occupation of a comma-separated list is a spelling of its own
    ({!OccuTerms.spans}).
    - no parameter: the clusters of spellings ({!OccuTerms.clusters}), computed
      once [bw=] or [all=on] is given;
    - [c=<cluster key>]: the spelling to keep and the spellings to replace;
    - [t1=...&nt=...]: preview, with the form leading to [m=OCCU_TERMS_OK]. *)

val print_occupations_ok : Config.config -> Geneweb_db.Driver.base -> unit
(** [m=OCCU_TERMS_OK]: replaces the spellings in the occupation strings (see
    {!PlaceRename.apply}, history action "mo") and commits. *)

(** {1 Shared with the bulk corrections ({!PlaceFixDisplay})} *)

val esc : string -> string
(** HTML-escaped. *)

val enc : string -> string
(** URL-encoded. *)

val prefix : Config.config -> string
(** The prefix of the URLs of the base. *)

val vis : Config.config -> string -> string
(** A place escaped, its invisible characters and the spaces at both ends marked
    as in m=CHK_DATA. *)

val place_edit_link : Config.config -> string -> string
(** The link to edit a place in the book of places (m=MOD_DATA). *)

val gwf_key : string
(** The .gwf key of the number of lines a page: ["terms_page_size"]. *)

type section = Places | Sources | Occupations

val print_plan :
  ?keys:bool ->
  ?range:int * int * int ->
  ?size:int ->
  Config.config ->
  Geneweb_db.Driver.base ->
  PlaceRename.usage ->
  PlaceRename.item list ->
  hidden:(unit -> unit) ->
  back:string ->
  old_html:(PlaceRename.item -> string) ->
  unit
(** The preview of a plan: a line a place, its new place editable, with the form
    leading to [m=PLACE_TERMS_OK]. With [keys]: the lines unchecked, Return and
    Shift+Return on a line, a confirmation of the lines checked. [range]: the
    page shown, the number of pages and of lines, when the items are a page of
    them; [size]: the lines shown at most. *)

val apply_confirmed :
  ?section:section ->
  ?field:PlaceRename.field ->
  ?valid:(string -> bool) ->
  ?shown_only:bool ->
  Config.config ->
  Geneweb_db.Driver.base ->
  PlaceRename.item list ->
  unit
(** Applies the items as confirmed on the preview, their new places as edited,
    and prints the result. *)

val header : ?section:section -> title:string -> Config.config -> unit
(** The header of the pages of a section: the book, then the pages of grouping
    and the bulk corrections. *)

val fix_href : Config.config -> PlaceFix.rule -> string
(** The page of a rule of bulk correction. *)

val bulk_allowed : Config.config -> bool
(** The wizard may use the bulk corrections: [bulk_corrections] of the .gwf
    lists his identifier, or is not set. *)
