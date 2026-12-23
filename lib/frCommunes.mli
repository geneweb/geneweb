(** The communes of France since 1943, read from the reference table
    [etc/data/communes-fr.tsv], which [gwcog] writes and whose header describes
    the columns. Those of today are the communes in force, the delegated and
    associated ones, and the municipal districts (["Paris 16e"]). The former
    names are only used when no commune of today has the same: Avignon was also
    a commune of the Jura until 1972.

    Names are looked up by {!PlaceTerms.cluster_key}: case, accents, hyphens and
    spaces are ignored and "Saint" reads as "St". *)

type commune = {
  name : string;  (** official spelling, e.g. ["Saint-Malo"] *)
  dept_code : string;  (** e.g. ["35"], ["2A"], ["974"] *)
  dept : string;  (** department name, e.g. ["Ille-et-Vilaine"] *)
  former : bool;  (** absorbed or renamed since, e.g. ["Paramé"] *)
}

type t

val of_lines : string list -> t
(** The reference read from the lines of the table, those of the departments
    first. Ill-formed lines, and the communes whose department is not known, are
    ignored. A former commune, delegated and associated ones included, is in the
    department of the commune holding it. *)

val load : string -> t
(** [load file] reads the reference file. Raises [Sys_error] if it cannot be
    read. *)

val find_communes : ?former:bool -> t -> string -> commune list
(** [find_communes r term]: the communes of today whose name has the cluster key
    of [term] or, with [~former:true] and when there is none, the former ones.
    When some of them are spelled exactly [term] (once trimmed), only those are
    returned: ["Loiré"] does not find a commune ["Loire"]. *)
