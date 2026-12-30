exception Error_loop of Geneweb_db.Driver.person
exception Different_sexes of Geneweb_db.Driver.person * Geneweb_db.Driver.person

(* TODOOCP *)
val reparent_ind :
  Geneweb_db.Driver.base ->
  (CheckItem.base_warning -> unit) ->
  Geneweb_db.Driver.iper ->
  Geneweb_db.Driver.iper ->
  unit

val merged_access :
  Geneweb_db.Driver.person -> Geneweb_db.Driver.person -> Def.access
(** [merged_access p1 p2] is the access of [p1] merged with [p2] without a form:
    the one of [p1], unless [p2] is private. *)

val merge :
  Config.config ->
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.person ->
  Geneweb_db.Driver.person ->
  (Config.config ->
  Geneweb_db.Driver.base ->
  (Geneweb_db.Driver.iper * Geneweb_db.Driver.iper) list ->
  Geneweb_db.Driver.person ->
  Geneweb_db.Driver.person ->
  unit) ->
  (Config.config ->
  Geneweb_db.Driver.base ->
  (Geneweb_db.Driver.iper * Geneweb_db.Driver.iper) list ->
  Geneweb_db.Driver.ifam * Geneweb_db.Driver.family ->
  Geneweb_db.Driver.ifam * Geneweb_db.Driver.family ->
  Geneweb_db.Driver.person ->
  Geneweb_db.Driver.person ->
  unit) ->
  bool * CheckItem.base_warning list

val kill_ancestors :
  Config.config ->
  Geneweb_db.Driver.base ->
  bool ->
  Geneweb_db.Driver.person ->
  int ref ->
  int ref ->
  unit
