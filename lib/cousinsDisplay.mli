val print :
  Config.config -> Geneweb_db.Driver.base -> Geneweb_db.Driver.person -> unit
(** Entry point for [m=C] (Cousins). Dispatches on [conf.env]:

    - [json_level=N] → JSON endpoint: writes the [N]-th level slice with
      [Content-type: application/json], consumed by [cousmenu.js] to pull levels
      incrementally.
    - [v1=1] and [v2=1], or [v1=0], or [v2=0] → renders the [cousins] template
      (close relatives: siblings, direct ancestors, direct descendants).
    - [v1] set together with any [v2] → classic HTML matrix rendered by
      [print_cousins], iterating Sosa branches up to [v1] and listing
      descendants down to [v2], capped by [max_cousins].
    - [t=AN] or [t=AD], wizard or friend only → anniversaries page over the
      relatives set via [BirthdayDisplay.gen_print].
    - otherwise → renders the [cousmenu] template (menu view) and inlines the
      level-0 cousins JSON in a [<script id="cousins-data">] block for
      [cousmenu.js] to bootstrap from. *)

val relatives :
  ?adopted:(Geneweb_db.Driver.person -> Geneweb_db.Driver.iper list) ->
  Config.config ->
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.person ->
  level:int ->
  max_deg:int ->
  (int * Geneweb_db.Driver.iper list * Geneweb_db.Driver.iper option)
  Geneweb_db.Driver.Iper.Map.t
(** [relatives conf base p ~level ~max_deg] maps [p], the relatives by blood of
    [p] up to the [max_deg]-th degree of kinship (0: no limit) and the spouses
    of them all to [(up_sosa, down_br, spouse)]: the Sosa number, from [p], of
    the ancestor they come down from, at most [level] generations up; the
    persons between them and this ancestor, included, from the last one; and,
    for a spouse who is not a relative by blood, the relative. At most three
    generations more are followed downwards than upwards. The children given by
    [adopted] for a person, none by default, are followed as the others. *)

val generations : int * Geneweb_db.Driver.iper list * 'a -> int * int
(** [generations link] is, for a [link] of {!relatives}, the number of
    generations up to the ancestor and down from it; their sum is the degree of
    kinship. *)
