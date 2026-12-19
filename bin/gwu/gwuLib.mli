val out_dir : string ref
val old_gw : bool ref
val raw_output : bool ref
val separate_list : string list ref
val ancestors_of : string list ref
val descendants_of : string list ref
val aws : bool ref
val only_file : string ref
val sep_limit : int ref

val prepare_free_occ :
  ?select:(Geneweb_db.Driver.iper -> bool) -> Geneweb_db.Driver.base -> unit
(** Initializes the internal hashtables. Person whose identifier is not selected
    (`select p = false`) are ignored. *)

val gwplus_header : bool -> string
(** [gwplus_header old_evt_dup] is the header line of a .gw file in the gwplus
    syntax, followed by an empty line: [gwplus 2] when the main events are not
    repeated in the pevt and fevt blocks, so that an older gwc stops on it
    instead of losing their dates, [gwplus] otherwise. *)

val gwu :
  ?old_evt_dup:bool ->
  Gwexport.gwexport_opts ->
  bool ->
  Geneweb_db.Driver.base ->
  string ->
  string ->
  (string, (string -> unit) * bool ref * (unit -> unit)) Hashtbl.t ->
  (Geneweb_db.Driver.iper -> bool) * (Geneweb_db.Driver.ifam -> bool) ->
  unit
(** Prints the `.gw` file. The main events (birth, baptism, death, burial or
    cremation of a person, main union event of a family) are not repeated in the
    pevt and fevt blocks: only what the person and fam lines cannot hold
    (witnesses, notes) is written there, which a gwc older than this form does
    not read. A person alive without birth date, whom gwc would not tell from a
    person of unknown status, is marked [nd] in place of its death. With
    [~old_evt_dup:true] (default [false]), the main events are repeated and [nd]
    is left out, as before. *)
