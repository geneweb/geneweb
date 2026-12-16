(* TODOOCP *)

val merge_carrousel :
  Config.config ->
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.person ->
  Geneweb_db.Driver.person ->
  ( Geneweb_db.Driver.iper,
    string * string * int * Update.create * string,
    string )
  Def.gen_person ->
  unit
(** [merge_carrousel conf base p1 p2 p] moves the image folders of [p1] and [p2]
    into the folder of the merged person [p], named after its key. The
    sub-folders are merged; a file whose name is already taken is renamed with a
    suffix ([-2], [-3]…) and its companion files may then keep their names. *)

val reconstitute :
  Config.config ->
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.person ->
  Geneweb_db.Driver.person ->
  ( Geneweb_db.Driver.iper,
    string * string * int * Update.create * string,
    string )
  Def.gen_person

val effective_mod_merge :
  Config.config ->
  Geneweb_db.Driver.base ->
  (Geneweb_db.Driver.iper, Geneweb_db.Driver.iper, string) Def.gen_person ->
  (Geneweb_db.Driver.iper, Geneweb_db.Driver.iper, string) Def.gen_person ->
  (Geneweb_db.Driver.iper, Update.key, string) Def.gen_person ->
  (Config.config ->
  Geneweb_db.Driver.base ->
  CheckItem.base_warning list ->
  ( Geneweb_db.Driver.iper,
    Geneweb_db.Driver.iper,
    Geneweb_db.Driver.istr )
  Def.gen_person ->
  (Geneweb_db.Driver.iper, Geneweb_db.Driver.ifam) Def.NLDB.page list ->
  string ->
  string ->
  int ->
  (Geneweb_db.Driver.iper, Geneweb_db.Driver.ifam) Def.NLDB.page list ->
  string ->
  string ->
  int ->
  (Geneweb_db.Driver.iper, Geneweb_db.Driver.ifam) Def.NLDB.page list ->
  'a) ->
  'a
