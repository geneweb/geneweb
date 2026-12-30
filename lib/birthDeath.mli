val get_k : Config.config -> int
(** [get_k conf] returns the number of items to select: the [k] parameter, else
    the [latest_event] base parameter, else 20. *)

(** Which persons a list may show. [Allowed]: those whose data can be shown
    ({!GWPARAM.p_auth}). [Latest], for the latest births, deaths and marriages:
    also those whose names can be shown ({!GWPARAM.p_auth_sp}) when the event is
    less than a year old. It is on purpose that the friends see them with the
    date of the list, few of the persons of the latest events having given
    consent; their other dates stay hidden. *)
type view = Allowed | Latest

val select_person :
  ?view:view ->
  Config.config ->
  Geneweb_db.Driver.base ->
  (Geneweb_db.Driver.person -> Adef.date option) ->
  bool ->
  (Geneweb_db.Driver.person * Adef.dmy * Adef.calendar) list * int
(** [select_person conf base get_date find_oldest] select 20 persons from the
    base according to the one of their date (birth, death, marriage, specific
    event, etc.) that could be get with [get_date]. Returns sorted by date
    persons that have the latest (if [find_oldest] is false) or oldest
    (otherwise) date. Selection could be different depending on environement
    [conf.env]. These variables affect the selection: k - allows to modify
    default value (20) of selected persons by,bm,bd - allows to set reference
    date (all dates after the reference one aren't selected) Returns also the
    number of selected persons. Only the persons of [view] (default: [Allowed])
    are selected. *)

val select_families :
  ?view:view ->
  Config.config ->
  Geneweb_db.Driver.base ->
  int array ->
  (Geneweb_db.Driver.family -> (int * Adef.date) option) ->
  bool ->
  ((Geneweb_db.Driver.family * Adef.dmy * Adef.calendar) list * int) array
(** [select_families conf base limits get_date find_oldest] fills several lists
    of families in a single pass over the base. [get_date fam] returns the index
    of the list for [fam] and its date; list [i] keeps at most [limits.(i)]
    families. Each list is selected and sorted as by {!select_family}. *)

val select_family :
  ?view:view ->
  Config.config ->
  Geneweb_db.Driver.base ->
  (Geneweb_db.Driver.family -> Adef.date option) ->
  bool ->
  (Geneweb_db.Driver.family * Adef.dmy * Adef.calendar) list * int
(** Same as [select_person] but dealing with families: both parents must be in
    [view]. *)

val death_date : Geneweb_db.Driver.person -> Adef.date option
(** Returns person's death date (if exists) *)

val make_population_pyramid :
  nb_intervals:int ->
  interval:int ->
  limit:int ->
  at_date:Adef.dmy ->
  Geneweb_db.Driver.base ->
  int array * int array
(** [make_population_pyramid nb_intervals interval limit at_date base]
    Calculates population pyramid of all persons in the base, regardless of
    access rights (only counts are returned). Population pyramid consists of two
    separated arrays that regroups number of men's and women's born in each time
    interval. One array has a size [nb_intervals + 1] and every element is mber
    of persons born in the giving time interval that represents [interval]
    years. Calculation starts at the date [at_date] and persons that are
    considered in pyramid should be alive at this date. [limit] allows to limit
    persons by age (those that has age greater then limit aren't taken into the
    account) *)

val make_death_pyramid :
  nb_intervals:int ->
  interval:int ->
  limit:int ->
  from_year:int ->
  to_year:int ->
  Geneweb_db.Driver.base ->
  int array * int array
(** Counts deceased persons by age-at-death bucket. Only persons with both a
    Gregorian birth date and a death date falling in [from_year..to_year] are
    counted, regardless of access rights. *)
