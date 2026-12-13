(** Index of the consanguinities of a base: the file {i consang.dat} of its
    directory, a header (magic number, dates of the last [consang] and of the
    last [consang -counts]) followed by one record of 20 bytes per person, in
    the order of their identifiers.

    A record holds the inbreeding coefficient of the person as a single
    precision float, so that the smallest values are kept, the number of
    implexes of its ancestry, and the numbers of its distinct ancestors and
    descendants with their generations. It is written in place: no patch of the
    base, and a lock of its own, {i consang.lck}, taken by the writers only. A
    record missing or left at zero stands for a person the index knows nothing
    about.

    The index is a snapshot dated by [consang]. A commit changing the ancestry
    of persons outdates their records only, and appends them to the journal
    {i consang.todo}: [consang] computes them again with their descendants,
    whose records keep the values of the snapshot meanwhile. *)

type consang =
  | Unset  (** No record: the coefficient stored in the base applies. *)
  | Outdated
      (** The ancestry changed since the coefficient was computed, the one
          stored in the base included. *)
  | Deferred
      (** A reader of the base gave up computing the coefficient: it is left to
          [consang]. *)
  | Known of float

type entry = {
  consang : consang;
  implexes : int option;
      (** Ancestors reached through several children, when counted. *)
  ancestors : (int * int) option;
      (** Distinct ancestors and the generations of the longest line, when
          counted. *)
  descendants : (int * int) option;
      (** Distinct descendants and the generations of the longest line, when
          counted. *)
}

val unset : entry

type t
(** Index of a base as it was opened. *)

val make : unchanged:(unit -> bool) -> string -> t
(** [make ~unchanged bpath] is the index of the base directory [bpath]. No file
    is opened. [unchanged ()] tells whether the base is still as it was read: a
    value computed from an earlier state is not stored. *)

val get : t -> int -> entry
(** [get t i] is the record of the person [i], {!unset} when the file is
    missing. The file is opened by the first call and kept until {!close}. *)

val close : t -> unit
(** [close t] closes the file opened by {!get}. *)

val remove : t -> unit
(** [remove t] deletes the files of the index and its journal. *)

val stamp : t -> float option
(** [stamp t] is the date of the last [consang] that updated the index, [None]
    when it never did. *)

val counts_stamp : t -> float option
(** [counts_stamp t] is the date of the last count of the lineages
    ([update ~counts:true]), [None] when it never was. *)

val pending : t -> int
(** [pending t] is the number of persons appended to the journal since the last
    [consang], a person counted once per commit changing its ancestry. *)

val update :
  ?counts:bool ->
  t ->
  ((int -> entry) -> (int -> entry -> unit) -> int list -> 'a) ->
  'a
(** [update t k] calls [k] with the reader and the writer of the records and the
    persons of the journal, the records being read and written in memory. The
    lock of the index is taken to read the file and the journal, then to write
    the file once [k] returned or raised: meanwhile, gwd reads the index and
    records its commits. The persons recorded meanwhile are outdated in the file
    written. When [k] returns, the index is dated and the journal read is
    removed; when it raises, the journal is kept for the next [update]. With
    [~counts:true] (default [false]), the journal is left as it is, [k] gets
    none, and the date set is the one of {!counts_stamp}. *)

val record : t -> int list -> unit
(** [record t roots] appends to the journal the persons [roots], whose ancestry
    changed, and outdates their coefficients, implexes and ancestors, under the
    lock of the index, waited for.

    @raise Unix.Unix_error
      or [Sys_error] if the journal or the index cannot be written. *)

val cache : t -> ((int -> entry) -> (int -> entry -> unit) -> unit) -> unit
(** [cache t k] calls [k] with the reader and the writer of the records, for
    values computed by a reader of the base: nothing is done when the lock is
    taken, when the base changed since {!make} or when the file cannot be
    written. *)
