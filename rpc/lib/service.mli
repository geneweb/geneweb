type error = [ Encoding.error | `Bad_arity ]

val pp_error : error Fmt.t

type 'a res = ('a, error) Lwt_result.t

module Desc : sig
  (* The type [(!'a, !'r) t] would be more precise, but OCaml 4.08 does
     not support the injectivity annotation. *)
  type ('a, 'r) t
  (** Type of the encoding of an arrow of type 'a. The parametric type [r] is
      the return type of the arrow. *)

  val eval : ('a, _) t -> 'a -> Yojson.Safe.t list -> Yojson.Safe.t res
  val arity : ('a, _) t -> int

  val pp_desc : ('a, 'r) t Fmt.t
  (** [pp_desc ppf e] printst the encoding [e] on the formatter [ppf] for
      debugging purposes. *)

  module Syntax : sig
    include module type of Encoding.Syntax

    val ret : 'a Encoding.t -> ('a res, 'a) t
    val ( @-> ) : 'a Encoding.t -> ('b, 'r) t -> ('a -> 'b, 'r) t
  end
end

type ('a, 'r) meth = private { name : string; desc : ('a, 'r) Desc.t; f : 'a }
(** Type of method. *)

val decl : string -> ('a, 'r) Desc.t -> 'a -> ('a, 'r) meth
(** [decl n desc f] declares the method [n] with description [desc] and the
    underlying function [f]. *)

type t
(** Type of a service. A service is just a heterogeneous set of methods. *)

type binding = private
  | Binding : ('a, 'r) Desc.t * 'a -> binding
      (** Internal binding used to store the methods. *)

val empty : t
(** An empty service. *)

val add : ('a, 'r) meth -> t -> t
(** [add meth s] adds the method [meth] in the service [s]. *)

val find : string -> t -> binding option
(** [find name s] finds the method [name] in the service [s]. *)

val fold : (string -> binding -> 'a -> 'a) -> t -> 'a -> 'a

module PingPong : sig
  val ping : (string res, string) meth
  val echo : (string -> string res, string) meth
  val srv : t
end

module Search : sig
  val entry : string -> string * int
  (** [entry line] is the text of an entry of an index and the number of its
      records in the base, 0 if unknown. An entry is the line of its dictionary:
      its text, followed by a tab and this number for those that [cache_files]
      counts. *)

  val make : fuel:int -> (string * Geneweb_search.Index.Default.t) list -> t
  (** [make ~fuel l] prepares a search service with a list [l] of inverted
      indexes, each with its name.

      The service exposes two methods:
      - [lookup name s size] searches the string [s] in the text of the entries
        of the index [name], and returns at most [size] of their lines.
      - [info] returns the list of loaded indexes with their cardinals.

      The [fuel] argument sets an upper bound on the number of results returned
      by the lookup operation. If the requested size exceeds this limit, the
      request is not fully honored and at most [fuel] results are returned. *)
end
