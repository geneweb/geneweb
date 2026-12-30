(* Copyright (c) 1998-2007 INRIA *)

open Config

val get_wday : config -> Adef.date -> string
(** [get_wday conf date] Return the day of the week for this [date] *)

val code_dmy : config -> Adef.dmy -> string
(** Returns textual representation of the date translated to the current
    language. Uses different encodings depending on day's, month's and year's
    accessibility. Doesn't consider precision. *)

val string_of_dmy : Config.config -> Adef.dmy -> Adef.safe_string
(** Converts and translate date to the textual representation for the giving
    language. Considers precision. *)

val string_of_date : config -> Adef.date -> Adef.safe_string
(** If date is [Dgreg] calls for [string_of_dmy] to convert date to the string
    else returns content of [Dtext]. Difference between calendars is not taken
    into the acount. *)

val string_of_ondate : ?link:bool -> config -> Adef.date -> Adef.safe_string
(** Converts and translate date with considering different calendars with prefix
    "on" before dates (changes for other languages). Date precision is much more
    verbose then with [string_of_date]. Decline phrase if needed. If [link] is
    true then encapsulates result in HTML link to the page calendar's date
    converter. *)

val string_slash_of_date : config -> Adef.date -> Adef.safe_string
(** Returns date in format dd/mm/yyyy. Format could be different for other
    languages (defined by [!dates order] keyword in the lexicon). *)

val string_of_age : config -> Adef.dmy -> Adef.safe_string
(** Returns textual representation of the age represented by [dmy]. *)

val prec_year_text : config -> Adef.dmy -> string
(** Returns textual representation of date's precision and year. *)

val prec_text : config -> Adef.dmy -> string
(** Returns textual representation of date's precision *)

val month_text : Adef.dmy -> string
(** Returns textual representation of date's month number. *)

val year_text : config -> Adef.dmy -> string
(** Returns textual representation of date's year. *)

val certainly_dead_age : config -> int option
(** Base variable [certainly_dead_age]: number of years after the birth of a
    person beyond which its death is not written when nothing else is known of
    it ({!Lifespan.bare_death}). ["yes"] stands for {!Lifespan.max_age}, the age
    beyond which a person is recorded as dead. [None], always written, when
    unset, not positive or anything else. *)

val lives : config -> Geneweb_db.Driver.base -> Lifespan.t
(** What {!silent_death} finds in the families, to be shared by the persons of a
    page: a list is to be written with a single one. *)

val silent_death :
  ?lives:Lifespan.t ->
  config ->
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.person ->
  bool
(** [silent_death conf base p] tells whether the death of [p] is not written:
    nothing else is known of it and [p] is born, according to its dates or its
    family, more than {!certainly_dead_age} years ago. Without [lives], the
    search stops at its parents, spouses and children
    ({!Lifespan.proven_dead_nearby}). *)

val short_dates_text :
  ?lives:Lifespan.t ->
  config ->
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.person ->
  Adef.safe_string
(** Returns concatenation of person's birth and death dates (if exists).
    Precision is mentionned for each date. For example :

    * 1700-1780 (birth - death) * 1700- (birth - death but don't know when) *
    1700 (birth - alive, or {!silent_death}) * †1780 (unknown birth date -
    death) * † (unknown birth date - death but don't know when) *)

val short_dates_text_notag :
  ?lives:Lifespan.t ->
  config ->
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.person ->
  string

val short_marriage_date_text :
  config ->
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.family ->
  Geneweb_db.Driver.person ->
  Geneweb_db.Driver.person ->
  Adef.safe_string
(** Retruns year of marriage for given spouses with its precision. *)

val short_family_dates_text :
  config ->
  Geneweb_db.Driver.base ->
  bool ->
  Geneweb_db.Driver.family ->
  Adef.safe_string
(** Retruns years of marriage (yyy1-yyy2) for given family taking into account
    possible separation or divorce. *)

val death_symbol : config -> string
(** [death_symbol conf] Return the value associated to ["death_symbol"] in
    [.gwf] file if it is defined, or use ["†"] if it is not. *)

val string_of_date_aux :
  ?link:bool ->
  ?on:bool ->
  ?dmy:(Config.config -> Adef.dmy -> Adef.safe_string) ->
  ?sep:Adef.safe_string ->
  Config.config ->
  Adef.date ->
  Adef.safe_string
(** Same as [string_of_ondate] except :
    - Conversion function for [Def.dmy] could be passed in in [dmy] argument
    - Doesn't consider phrase declination as [string_of_ondate] does. *)

(**/**)
