(** The administrative divisions of France since 1790: the regions, the
    departments, current and former, and the former departments outside today's
    borders, with their official names over time. *)

type period = { since : int option; until : int option }
(** The years a name was in force, both included; [None]: unknown or not
    relevant ([since]), or still in force ([until]). *)

type name = { name : string; periods : period list }
(** An official name, as written in French, and the periods it was in force,
    oldest first; no period: in force since 1790, or since the creation of a
    region. *)

type kind = Country | Region | Department

type entity = {
  id : string;
  kind : kind;
  names : name list;
  code : string option;
  successors : string list;
  children : entity list;
}
(** [id]: unique; the code of a current department, otherwise ["r:"], ["d:"] or
    ["c:"] (region, department, country) followed by its first name. [names]:
    the current or last name first, then the former ones, the latest first.
    [code]: the official code of a current department. [successors]: the [id] of
    the departments that took over the territory of a former department, if they
    are current ones. [children]: the divisions inside it, in the order of
    presentation: mostly departments by code, then the former ones. *)

val france : entity
(** Metropolitan France: its 13 regions of 2016, each with the regions of
    1960-2015 it merged, if more than one, and their departments. A former
    department is under the region holding its territory today. The provisional
    names of 2016 are left out. The Grand Est also holds the annexed
    territories: the Reichsland Alsace-Lorraine (1871-1918) with its three
    districts, and the Elsass and Lothringen of 1940-1944. *)

val overseas : entity list
(** The overseas departments, current and former. *)

val abroad : entity list
(** The countries holding today the territory of former French departments, in
    alphabetic order, each with these departments: those of the Revolution and
    the Empire, under the country of their chief town, and those of Algeria. *)
