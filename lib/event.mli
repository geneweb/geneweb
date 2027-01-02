(* NOTE : checkItem defined this as 'string event_same, instead of just istr
   .. why make it complicated *)
type 'a event_name =
  | Pevent of 'a Def.gen_pers_event_name
  | Fevent of 'a Def.gen_fam_event_name

type 'a event_item =
  'a event_name
  * Adef.cdate
  * Geneweb_db.Driver.istr
  * Geneweb_db.Driver.istr
  * Geneweb_db.Driver.istr
  * (Geneweb_db.Driver.iper * Def.witness_kind * Geneweb_db.Driver.istr) array
  * Geneweb_db.Driver.iper option
(** a representation of events *)

val compare_event_name : 'a event_name -> 'a event_name -> int
(** [compare_event_name n1 n2] is [1] when an event named [n1] cannot come
    before an event named [n2], [-1] when it must, [0] otherwise (the order
    checked by {!CheckItem}): the birth first; the private baptism before the
    baptism; the death, the funeral, then the cremation, the burial, the
    exhumation, the urn deposit, the scattering of ashes and the probate after
    any other event; the cremation before the burial, the urn deposit and the
    scattering of ashes; any other pair of these last six events not ordered, so
    that a body may be exhumed and buried again. *)

val compare : ('a -> 'b event_name) -> ('a -> Adef.cdate) -> 'a -> 'a -> int
(** [compare get_name get_date e1 e2] is the order of {!sort_events}: by date
    when both events have one and their periods differ, otherwise by name.
    Birth, private baptism, baptism, civil baptism, adult baptism, death,
    funeral, cremation, burial, exhumation, urn deposit, scattering of ashes and
    probate keep this order among themselves; a family event comes after a birth
    and before a death, a funeral, a cremation, a burial, an exhumation, an urn
    deposit, a scattering of ashes or a probate; any other pair is not ordered
    ([0]), so that a personal event may come before the birth or after the
    burial. *)

val pevent_key : Geneweb_db.Driver.pers_event -> string
(** [pevent_key e] identifies the personal event [e] by a digest of its content.
*)

val fevent_key : Geneweb_db.Driver.fam_event -> string
(** Same as {!pevent_key} for a family event. *)

val align_pevents :
  ('p, 's) Def.gen_pers_event list ->
  ('p, 's) Def.gen_pers_event list ->
  (('p, 's) Def.gen_pers_event option * ('p, 's) Def.gen_pers_event option) list
(** [align_pevents l1 l2] pairs the events of [l1] (before) with the events of
    [l2] (after) whatever their positions, so that an event inserted or moved
    does not shift the comparison of the others. Only events of the same name
    are paired: first those sharing the most fields (date, place, reason, note,
    source, witnesses), then in their order among the events of that name. An
    event of [l1] left without partner gives [(Some e, None)] (removed), an
    event of [l2] [(None, Some e)] (added). The result follows the order of
    [l2], each removed event coming before the partner of the next paired event
    of [l1], or at the end. *)

val align_fevents :
  ('p, 's) Def.gen_fam_event list ->
  ('p, 's) Def.gen_fam_event list ->
  (('p, 's) Def.gen_fam_event option * ('p, 's) Def.gen_fam_event option) list
(** Same as {!align_pevents} for family events. *)

val sort_events :
  ('a -> 'b event_name) -> ('a -> Adef.cdate) -> 'a list -> 'a list
(** Sort events (both personal and familial) by their date and their name *)

val main_pevent_kind : 'a Def.gen_pers_event_name -> int option
(** [main_pevent_kind name] is the summary field of a person given by the first
    event named [name]: [0] birth, [1] baptism, [2] death, [3] burial or
    cremation; [None] for any other event. *)

val attests_death : 'a Def.gen_pers_event_name -> bool
(** [attests_death name] tells whether a person having an event named [name] is
    dead: death, funeral, burial, cremation, exhumation, urn deposit, scattering
    of ashes or probate. *)

val relation_of_fevent_name :
  'a Def.gen_fam_event_name -> Def.relation_kind option
(** [relation_of_fevent_name name] is the relation given by a union event, as in
    {!UpdateFamOk.reconstitute_from_fevents}; [None] for a divorce, a
    separation, an annulment, a marriage dispensation, a census, a divorce
    filing, a marriage settlement or a custom event. *)

val fevent_name_of_relation : Def.relation_kind -> 'a Def.gen_fam_event_name
(** [fevent_name_of_relation r] is the union event giving the relation [r]. *)

val plain_relation : Def.relation_kind -> Def.relation_kind
(** [plain_relation r] is [r] without its "no sexes check" variant. *)

val events :
  ?auth:
    (Config.config ->
    Geneweb_db.Driver.base ->
    Geneweb_db.Driver.person ->
    bool) ->
  Config.config ->
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.person ->
  Geneweb_db.Driver.istr event_item list
(** [events conf base p] is the list of [p]'s events: none when [auth],
    {!Util.authorized_age} by default, refuses [p], and none of the events of a
    family when it refuses the spouse. *)

val main_events :
  Config.config ->
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.person ->
  (string * Geneweb_db.Driver.istr event_item) list
(** [main_events conf base p] is the main events of [p], each with a letter: [n]
    the birth, [b] the baptism, [m] the marriage or the union of each family,
    [d] the death, [s] the burial or the cremation. A dated baptism replaces a
    birth without date, as [nb], and a dated burial a death without date, as
    [ds]. Only the birth, and the death of a dead person, are given without
    date. None when {!Util.authorized_age} refuses [p], no marriage when it
    refuses the spouse. *)

val kin_events :
  Config.config ->
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.person ->
  (string
  * string
  * Geneweb_db.Driver.person
  * Geneweb_db.Driver.istr event_item)
  list
(** [kin_events conf base p] is the {!main_events} of the relatives of [p]:
    [(kin, letter, relative, event)] where [kin] is [parent], [sibling] (half
    ones included), [spouse] or [child]. The marriage of the parents is given
    once, with the father, and that of [p] and a spouse is not given. The birth
    without date of a parent or a spouse is left out. *)

val sorted_events :
  ?auth:
    (Config.config ->
    Geneweb_db.Driver.base ->
    Geneweb_db.Driver.person ->
    bool) ->
  Config.config ->
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.person ->
  Geneweb_db.Driver.istr event_item list
(** [sorted_events conf base p] is the list of {!events} of [p] sorted by
    {!compare}, an undated event being sorted with the date of the event before
    it in its own list (the personal events, or the events of one family), so
    that it keeps its stored place among dated events. The first event that
    {!attests_death}, when undated, is sorted with the first dated one of them,
    or else after all the other events: the death comes after a marriage. *)

val any_baptism :
  Geneweb_db.Driver.person -> Adef.cdate * Geneweb_db.Driver.istr
(** [any_baptism p] is the date and the place of the baptism of [p] when it has
    one of them, else those of its first private baptism (ondoiement) having
    one, else those of its first civil baptism having one, else the empty ones
    of the baptism. It stands for the baptism where a date or a place close to
    the birth is wanted (tables, searches): an adult baptism is not taken. *)
