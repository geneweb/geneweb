val commit_notes :
  Config.config -> Geneweb_db.Driver.base -> string -> string -> unit

val notes_links_db :
  Config.config ->
  Geneweb_db.Driver.base ->
  bool ->
  (Mutil.StrSet.elt
  * (Geneweb_db.Driver.iper, Geneweb_db.Driver.ifam) Def.NLDB.page list)
  list

val update_notes_links_db :
  Config.config ->
  Geneweb_db.Driver.base ->
  (Geneweb_db.Driver.iper, Geneweb_db.Driver.ifam) Def.NLDB.page ->
  string ->
  unit
(** [update_notes_links_db conf base page s] replaces [page]'s nldb entry with
    the links found in [s] and, if the linked-pages cache exists, adds or
    subtracts one for each key [page] starts or stops referencing. *)

val links_of_text : string -> string list * (Def.NLDB.key * Def.NLDB.ind) list
(** [links_of_text s] is the note pages and person links found in [s], as stored
    in nldb. *)

val has_links : string -> bool
(** Whether a text contains a double opening bracket, i.e. may hold a link
    indexed in nldb. *)

val notes_bearing_text_of_person :
  Geneweb_db.Driver.base ->
  (Geneweb_db.Driver.iper, _, Geneweb_db.Driver.istr) Def.gen_person ->
  string
(** Concatenation of the person's note-bearing fields, as scanned for links. *)

val notes_bearing_text_of_family :
  Geneweb_db.Driver.base ->
  (_, Geneweb_db.Driver.ifam, Geneweb_db.Driver.istr) Def.gen_family ->
  string
(** Concatenation of the family's note-bearing fields, as scanned for links. *)

val update_notes_links_person :
  ?old_text:string ->
  Config.config ->
  Geneweb_db.Driver.base ->
  (Geneweb_db.Driver.iper, _, Geneweb_db.Driver.istr) Def.gen_person ->
  unit
(** Re-scans a person's note-bearing fields into nldb. [?old_text] is the text
    [notes_bearing_text_of_person] returned before the edit ([""] for a person
    that did not exist); when given, the nldb rewrite is skipped if both texts
    hold the same links. Omit it to force a rescan. *)

val update_notes_links_family :
  ?old_text:string ->
  Config.config ->
  Geneweb_db.Driver.base ->
  (_, Geneweb_db.Driver.ifam, Geneweb_db.Driver.istr) Def.gen_family ->
  unit
(** Same as [update_notes_links_person] for a family. *)

val rebuild_links_db :
  ?progress:(int -> int -> unit) -> Geneweb_db.Driver.base -> string -> unit
(** [rebuild_links_db base bpath] rebuilds from scratch the notes links database
    and the linked pages cache of [base], whose directory is [bpath]. It scans
    the base notes, the wizard notes, the misc notes whose file name is a valid
    note name, and the fields of every person and family that
    {!update_notes_links_person} and {!update_notes_links_family} index when
    they are saved. The strings array of [base] is loaded. [progress i total] is
    called for each person and family; the sections and the linked pages are
    details of {!Console}. *)

val file_path : Config.config -> Geneweb_db.Driver.base -> string -> string

val read_notes :
  Geneweb_db.Driver.base -> string -> (string * string) list * string

val merge_possible_aliases :
  Config.config ->
  (('a, 'b) Def.NLDB.page * (string list * 'c list)) list ->
  (('a, 'b) Def.NLDB.page * (string list * 'c list)) list

val rename_in_text :
  string * string * int -> string * string * int -> string -> string
(** [rename_in_text oldk newk text] rewrites, in the explicit text of a
    [[fn/sn/oc/text]] link, the occurrences of the old first name and surname of
    [oldk] that changed in [newk]. Matching is on whole words, insensitive to
    case, accents and hyphenation ([Name.lower]); words glued by ['-'] or ['\'']
    to a neighbour are not matched, nor occurrences without a capital letter
    unless [text] is only the name; first name and surname are substituted in a
    single pass. [text] is returned unchanged if it is not valid UTF-8. *)

val rename_person_urls :
  Def.NLDB.key -> string * string * int -> string -> string
(** [rename_person_urls oldk newk s] rewrites in [s] the URLs whose query holds
    [p=fn&n=sn&oc=occ] designating [oldk] (lower-cased), whatever the mode [m=],
    so that they designate [newk]. The separators [&], [&amp;] and the legacy
    [;] are handled; a missing [oc] means 0, and is added if [newk] has a
    non-zero one. A name that does not change keeps its case. Other URLs, and
    those with a host or a [b=] field, are left untouched. *)

val update_ind_key :
  Config.config ->
  Geneweb_db.Driver.base ->
  (Geneweb_db.Driver.iper, Geneweb_db.Driver.ifam) Def.NLDB.page list ->
  Def.NLDB.key ->
  string * string * int ->
  (Geneweb_db.Driver.iper, Geneweb_db.Driver.ifam) Def.NLDB.page list
(** [update_ind_key conf base pgl oldk newk] rewrites the links to [oldk] in
    every page of [pgl] so they designate [newk]. [oldk] is lower-cased (as
    built by [Util.make_key]); [newk] carries the case-preserved first name and
    surname, since it is written back into the notes. Returns the pages of [pgl]
    whose text, as displayed, still contains the old full name: in the plain
    text, which is never rewritten, or in a link to the person whose display
    text could not be rewritten (see {!rename_in_text}), so that the user can
    check them. *)

val name_term : string -> string -> string
(** [name_term fn sn] is the [m=NOTES_SEARCH] term (word mode) for the full name
    [fn sn]: the words of [Name.lower fn] then [Name.lower sn] joined by ['?'],
    which matches any one character, so that the term ignores case, accents and
    the separators between words. [""] if [fn] or [sn] is empty after
    [Name.lower]. *)

val old_name_remains :
  string * string * int -> string * string * int -> string -> bool
(** [old_name_remains oldk newk text] is [true] if the name changed and the old
    first name and surname still appear together, in either order, in the plain
    text ({!NotesSearch.plain_text}) of [text], as found by the word-mode search
    of [m=NOTES_SEARCH]. Occurrences that belong to the new name are not
    counted. *)

val expand_sosa_links :
  Config.config ->
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.person ->
  string ->
  string
(** [expand_sosa_links conf base p s] replaces in [s] each [[[s:N]]] or
    [[[s:N/text]]] by a link [[[fn/sn/oc]]] or [[[fn/sn/oc/text]]] to the
    ancestor of Sosa number [N] of [p] ([p] is Sosa 1), or by [text], else [sN],
    if this ancestor is unknown or hidden. *)

val source :
  Config.config -> Geneweb_db.Driver.base -> string -> Adef.safe_string
(** [source conf base str] Interprets wiki syntax in a "source" context: the
    enclosing <p> tag of a single paragraph is removed. *)

val note :
  Config.config ->
  Geneweb_db.Driver.base ->
  (char * (unit -> string)) list ->
  string ->
  Adef.safe_string
(** [note conf base env str] Interprets wiki syntax in a "note" context:
    - [env] is available during [str] interpretation *)

val person_note :
  Config.config ->
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.person ->
  string ->
  Adef.safe_string
(** [person_note conf base person str] Interprets wiki syntax in a "note"
    context:
    - env is available during [str] interpretation with [i] variable bound to
      person image *)

val source_note_with_env :
  Config.config ->
  Geneweb_db.Driver.base ->
  (char * (unit -> string)) list ->
  string ->
  Adef.safe_string
(** [source_note_with_env conf base env str] Interprets wiki syntax in a
    "source" context, as [source], with a predefined env. *)

val wiki_of_source :
  Config.config ->
  Geneweb_db.Driver.base ->
  always_show_link:bool ->
  Geneweb_db.Driver.person ->
  string ->
  string
(** [wiki_of_source conf base ~always_show_link p s] renders source string [s]
    to HTML in the "NOTES" wiki context, marking links to non-public persons;
    [p] provides the [%i]/[%k] macro env and the person-existence check. *)

val links_to_ind :
  Config.config ->
  Geneweb_db.Driver.base ->
  ((Geneweb_db.Driver.iper, Geneweb_db.Driver.ifam) Def.NLDB.page
  * (string list * (Def.NLDB.key * Def.NLDB.ind) list))
  list ->
  Def.NLDB.key ->
  string option ->
  (Geneweb_db.Driver.iper, Geneweb_db.Driver.ifam) Def.NLDB.page list

val linked_pages_nbr :
  Config.config -> Geneweb_db.Driver.base -> Geneweb_db.Driver.iper -> int

val cache_linked_pages_name : string

val on_person_saved :
  Config.config ->
  Geneweb_db.Driver.base ->
  old_key:Def.NLDB.key ->
  ?old_text:string ->
  pgl:
    (unit ->
    (Geneweb_db.Driver.iper, Geneweb_db.Driver.ifam) Def.NLDB.page list) ->
  ( Geneweb_db.Driver.iper,
    Geneweb_db.Driver.iper,
    Geneweb_db.Driver.istr )
  Def.gen_person ->
  (Geneweb_db.Driver.iper, Geneweb_db.Driver.ifam) Def.NLDB.page list
(** [on_person_saved conf base ~old_key ?old_text ~pgl p], called right after
    [Driver.patch_person] for an existing person, re-indexes [p]'s note-bearing
    fields (see [update_notes_links_person] for [?old_text]); if [p]'s key
    differs from [old_key], rewrites the pages returned by [pgl ()] and updates
    the linked-pages cache. [pgl] is only forced on a rename. Returns the pages
    where the old name may remain (see [update_ind_key]), [[]] if no rename. *)

val json_extract_img : Config.config -> string -> string * string

val json_gallery_items_for_key :
  Config.config ->
  string ->
  Def.NLDB.key ->
  (int * string * string * string) list
(** [json_gallery_items_for_key conf s key] returns
    [(img_index_1based, img_url, img_file, desc)] for each gallery image whose
    map contains person [key]. *)

val safe_gallery : Config.config -> Geneweb_db.Driver.base -> string -> string

val linked_page_add :
  Config.config ->
  string ->
  (string * string) list ->
  string ->
  int ->
  ?suffix:string ->
  string ->
  Adef.safe_string ->
  Adef.safe_string
(** [linked_page_add conf pg nenv tag pos ?suffix v str] appends to [str] the
    text [v] of the header tag [tag] of the note [pg] (header [nenv]) for a
    person linked at position [pos] of the note: its part between braces, or the
    whole text, links to that position, followed by [suffix]. A NOTE text
    becomes a capitalized list item (a leading [<li>] of [v] is dropped), any
    other text a span appended after a comma; both have the class [linked-page]
    and a tooltip naming the note. *)

val get_linked_page_family :
  Config.config ->
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.ifam ->
  string ->
  Adef.safe_string
(** [get_linked_page_family conf base ifam tag] returns backlink HTML for family
    [ifam] and header tag [tag] (e.g. "MARIAGE"). *)

val mark_pnocs_validity : Geneweb_db.Driver.base -> string -> string
(** [mark_pnocs_validity base s] augments the gallery JSON [s]: every map entry
    that designates a person ([t] empty or ["p"]) and has both [fn] and [sn]
    non-empty receives an additional ["valid"] boolean field indicating whether
    the [(fn, sn, oc)] triple resolves to a person via [Driver.person_of_key]
    (lowercased keys, default [oc=0]). Entries for GeneWeb internal ([t="g"]) or
    external ([t="e"]) links, and entries with incomplete keys, are returned
    unchanged. Used by both the gallery viewer and the gallery editor to seed
    client-side validity state without requiring per-row API round-trips at page
    load. *)

val norm_type : string -> string
(** [norm_type t] is the note TYPE [t], the deprecated [album] being read as
    [gallery]. *)

val note_is_restricted :
  Config.config -> Geneweb_db.Driver.base -> (string * string) list -> bool
(** [note_is_restricted conf base nenv] is [true] if the note header [nenv] has
    a RESTRICT list that hides the note from the user. *)

val note_file : Geneweb_db.Driver.base -> string -> string option
(** [note_file base fnotes] is the file of the misc note [fnotes], relative to
    the base directory ([notes] for the base notes); the base directory ([notes]
    for the base notes); [None] for a name that [read_notes] would read as the
    base notes. *)

val is_gallery : (string * string) list -> bool
(** [is_gallery nenv] is [true] for a note header with [TYPE=gallery] (or the
    legacy [album]). *)

val include_pages :
  ?page:string -> Config.config -> Geneweb_db.Driver.base -> string -> string
(** [include_pages ?page conf base s] replaces each line [{{name}}] of [s] by
    the note page [name], rendered to HTML on one line (its new lines as
    ['\002']), itself with its inclusions. A page already included on the way,
    or [page], is not included again; a gallery or a page restricted to the user
    ([RESTRICT=]) gives nothing; a missing page leaves the line. *)
