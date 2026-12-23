type kind =
  | Commune
  | Delegated
  | Associated
  | District  (** A municipal district, such as ["Paris 1er"]. *)
  | Interrupted  (** A commune re-established later under the same code. *)

type commune = {
  code : string;
  name : string;
  postcodes : string list;
  since : string;
  until : string;
  current : string list;
  kind : kind;
}
(** A name borne by a commune under an INSEE code. [postcodes]: those of today;
    of a former commune, its own when La Poste knows it as a locality, otherwise
    all those of the communes holding its territory. [since]: the day the name
    appeared, [""] when it was already borne in 1943, or when no movement tells
    it (overseas). [until]: the day it ceased, excluded, [""] when still in
    force; ISO dates. [current]: the codes of the communes holding its territory
    today, [[]] when it is the one of the same code, or when they are unknown;
    those which held it until it was re-established when [kind] is
    [Interrupted]. [kind]: [Delegated] or [Associated] for a former commune that
    is one today, in the last period of its name. *)

type department = {
  prefix : string;
  label : string;
  first : int option;
  last : int option;
}
(** A name of the department, or overseas collectivity, or of the region, of the
    communes whose code starts with [prefix], and its years in force, both
    included. *)

type t = {
  year : string;  (** The edition of the COG, e.g. ["2026"]. *)
  departments : department list;  (** By prefix. *)
  regions : department list;
      (** By prefix, the last ones first; none overseas. *)
  communes : commune list;  (** By code, then by date. *)
}

val read : string -> t
(** [read dir] The communes of France since 1943, from the CSV files of the
    archive [cog_ensemble_<year>_csv.zip] of INSEE extracted in [dir]: the names
    since 1943, the movements linking them, the kinds of today, and the names of
    the overseas communes and collectivities; and from [019HexaSmal.csv], the
    postcodes of La Poste, in [dir] too. The names of the departments, since
    1790, and of the regions are those of {!Geneweb_geo.FrenchDivisions}. The
    communes of Algeria, Morocco and Tunisia are left out. Raises [Failure] when
    a column or a file [<name>_<year>.csv] is missing, [Sys_error] for another
    file. *)

val to_string : t -> string
(** The reference table, described by its header: tab-separated lines, the empty
    fields at their end left out. *)
