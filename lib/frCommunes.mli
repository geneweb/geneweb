(** The communes, departments and regions of France, read from a reference file
    such as [etc/communes-fr.tsv] (Code officiel géographique de l'INSEE).

    Format of the file, UTF-8, one item per line:
    {v
    R<TAB>name             a region
    D<TAB>code<TAB>name    a department, followed by its communes
    name                   a commune of the department above
    v}
    Empty lines and lines starting with [#] are ignored.

    Names are looked up by {!PlaceTerms.cluster_key}: case, accents, hyphens and
    spaces are ignored and "Saint" reads as "St". *)

type commune = {
  name : string;  (** official spelling, e.g. ["Saint-Malo"] *)
  dept_code : string;  (** e.g. ["35"], ["2A"], ["974"] *)
  dept : string;  (** department name, e.g. ["Ille-et-Vilaine"] *)
}

type t

val empty : t
(** No commune, department nor region. *)

val of_lines : string list -> t
(** The reference read from the lines of a file. Ill-formed lines and communes
    before the first department are ignored. *)

val load : string -> t
(** [load file] reads the reference file. Raises [Sys_error] if it cannot be
    read. *)

val is_empty : t -> bool

val load_for_tool : string option -> t
(** [load_for_tool file]: the reference of [file], or by default of
    [etc/communes-fr.tsv] (or [gw/etc/communes-fr.tsv]) next to the running
    executable, for the command line tools. Without file, a warning is printed
    and the reference is {!empty}; an unreadable file is a fatal error. *)

val communes : t -> commune list
(** Every commune, once per department, sorted by department code then name. *)

val find_communes : t -> string -> commune list
(** [find_communes r term]: the communes whose name has the cluster key of
    [term]. When some of them are spelled exactly [term] (once trimmed), only
    those are returned: ["Loiré"] does not find a commune ["Loire"]. *)

val department : t -> string -> (string * string) option
(** [department r term]: the [(code, name)] of the department named or numbered
    [term] (["Manche"], ["manche"], ["50"]). A term spelled exactly as another
    name of the reference is not read as a variant: ["Loiré"] (a commune) is not
    the department ["Loire"]. *)

val is_region : t -> string -> bool
(** [term] is the name of a region, current or former (["Normandie"],
    ["Basse-Normandie"]). *)

val is_france : string -> bool
(** [term] is ["France"], whatever the case and accents. *)

val is_official : t -> string -> bool
(** [term] is spelled exactly as a commune, a department or a region of the
    reference, or as ["France"]. *)

val to_string : commune -> string
(** ["name (department)"], e.g. ["Granville (Manche)"]. *)
