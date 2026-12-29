(** Errors of the templates met while a page is printed, reported by the bug
    icon under its hourglass ({!Util.time_debug}). *)

module Loc = Geneweb_templ.Loc

type t = {
  file : string;  (** path of the template, empty if unknown *)
  line : int;  (** line in this template, 0 if unknown *)
  message : string;
  detail : string;  (** the value found by the first occurrence, or empty *)
  count : int;  (** number of occurrences *)
}

val reset : unit -> unit
(** Forgets the errors, at the start of a request. *)

val add : ?loc:Loc.t -> ?detail:string -> string -> unit
(** [add ?loc ?detail message] records an error. *)

val add_unbound : ?argument:bool -> Loc.t -> string list -> unit
(** [add_unbound loc sl] records that the variable [sl] is unbound. With
    [~argument:true], it is the argument of a macro, which may be the name of a
    variable of [set_var] and [get_var] ([%apply;getvar(xx)]): it is no error if
    one has this name. *)

val all : unit -> t list
(** The errors of the page in the order of their first occurrence, those of the
    same message at the same place in one. *)
