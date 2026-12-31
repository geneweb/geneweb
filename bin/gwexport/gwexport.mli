type gwexport_charset = Ansel | Ansi | Ascii | Utf8

type gwexport_opts = {
  bases_dir : string; (* Specify the location of the bases directory. *)
  asc : int option; (* Maximum generation of the root's ascendants *)
  ascdesc : int option;
      (* Maximum generation of the root's ascendants descendants *)
  censor : int; (* Censors the base for 'n' years *)
  charset : gwexport_charset; (* The charset of the export *)
  desc : int option; (* Maximum generation of the root's descendants *)
  img_base_path : string; (* Unused by this module (and not set by options) *)
  keys : string list; (* Key reference of additional persons to select *)
  aws : bool; (* Export also siblings of exported persons *)
  mem : bool; (* Unused by this module *)
  no_notes : [ `nn | `nnn | `none ];
      (* Unused by this module
         S: Consider simple ADTs *)
  no_picture : bool; (* Unused by this module *)
  oc : string * (string -> unit) * (unit -> unit); (* Unused by this module *)
  parentship : bool;
      (* If asc, ascdesc and desc are not set & parenting = true, then
         select individuals involved in parentship between pair of keys
         (/!\ assumes the input are pairs of keys) *)
  picture_path : bool; (* Used in gwb2gedLib module *)
  source : string option; (* Unused by this module *)
  surnames : string list; (* Used to select persons by their surname *)
  verbose : bool; (* Used in gwus module *)
  test : bool;
      (* Used in gwu to print detailed etst data (use it only on small results) *)
  witnesses : bool;
      (* Export also the witnesses of the events of the selected persons and
         families (one level) *)
}

val default_opts : gwexport_opts
(** Default set of options *)

val out_file : string ref
(** Output file name, set by [-o] ([""] means the standard output). *)

val open_out_file : gwexport_opts -> gwexport_opts
(** Set [oc] to write to [!out_file], prefixed by [bases_dir] when relative, or
    to the standard output without [-o]. An existing file is emptied: to call
    once the base is open. *)

val speclist : gwexport_opts ref -> (Arg.key * Arg.spec * Arg.doc) list
(** Given a set of options, returns default command line arguments for selecting
    elements from a base. The output of this function is the first input of
    Arg.parse. *)
(* Used for gwd2ged and gwu. *)

val errmsg : Arg.usage_msg
(** Default error message. This is the third argument of Arg.parse. *)

val select :
  Geneweb_db.Driver.base ->
  gwexport_opts ->
  Geneweb_db.Driver.iper list ->
  (Geneweb_db.Driver.iper -> bool) * (Geneweb_db.Driver.ifam -> bool)
(** [select base opts ips] returns filters for [iper] and [ifam] to be used when
    exporting a portion of the [base]. *)
