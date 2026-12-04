(** Low-level database inspection, structural comparison, and test fixture generator. *)

module Io : sig
  val with_secure_in_bin : string -> (in_channel -> 'a) -> 'a
  (** [with_secure_in_bin path f] opens binary channel [path] via [Secure.open_in_bin],
      passes it to [f], and guarantees channel closure via [Fun.protect].
      @raise Sys_error if the file cannot be opened.
      @raise Secure.Failure if sandbox restrictions are violated. *)

  val with_base : string -> (Gwdb.base -> 'a) -> 'a
  (** [with_base bdir f] sets up the sandbox base directory, opens [bdir] with
      [Gwdb.open_base], passes it to [f], and guarantees [Gwdb.close_base]
      via [Fun.protect].
      @raise Gwdb.Database_error if opening the database fails.
      @raise Secure.Failure if sandbox restrictions are violated. *)
end

module Search_index : sig
  val dump_all : string -> unit
  (** [dump_all bdir] reads and prints all search indexes (.inx / .dat) and
      integrity files in [bdir]. *)
end

module Name_index : sig
  val verify : Gwdb.base -> int -> unit
  (** [verify base np] verifies primary name index consistency for [np] persons. *)
end

module Base_dump : sig
  val string_of_access : Def.access -> string
  (** [string_of_access acc] returns a string representation of privacy access. *)

  val string_of_nldb_page : (Gwdb.iper, Gwdb.ifam) Def.NLDB.page -> string
  (** [string_of_nldb_page page] returns a string representation of an NLDB page key. *)

  val dump_all : string -> unit
  (** [dump_all bdir] dumps summary statistics, persons, families, name indexes,
      search indexes, note links, and patch files for database [bdir]. *)

  val dump_stats : string -> unit
  (** [dump_stats bdir] dumps summary statistics for database [bdir] without
      loading database arrays. *)

  val dump_person : string -> int -> (unit, string) result
  (** [dump_person bdir iper] dumps the person with the given integer index [iper]
      via random-access disk seek without loading database arrays. *)

  val dump_family : string -> int -> (unit, string) result
  (** [dump_family bdir ifam] dumps the family with the given integer index [ifam]
      via random-access disk seek without loading database arrays. *)

  val dump_patches : string -> unit
  (** [dump_patches bdir] dumps synchro and regular patch files. *)

  val dump_notes_links : string -> unit
  (** [dump_notes_links bdir] dumps note links from NLDB in [bdir]. *)

  val dump_keys : ?max:int -> string -> unit
  (** [dump_keys ?max bdir] prints formatted dot-keys for named persons in [bdir],
      optionally sampling up to [max] keys evenly across the database. *)

  val dump_search_index : string -> unit
  (** [dump_search_index bdir] dumps search indexes in [bdir]. *)

  val verify_access_diff : string -> string -> (unit, string) result
  (** [verify_access_diff bdir1 bdir2] verifies that access rights between
      [bdir1] and [bdir2] are strictly identical across all persons.
      Returns [Ok ()] if identical, or [Error msg] if any differences exist. *)
end

module Diff : sig
  (** Result of comparing two databases structurally. *)
  type diff_result =
    | Equivalent
        (** Databases are structurally and semantically identical across all entities. *)
    | Count_mismatch of {
        persons1 : int;
        persons2 : int;
        families1 : int;
        families2 : int;
      }
        (** Databases differ in total person count ([persons1] vs [persons2]) or
            total family count ([families1] vs [families2]). *)
    | Content_mismatch of { person_diffs : int; family_diffs : int }
        (** Databases have equal entity counts but differ in person attributes
            ([person_diffs]) or family attributes ([family_diffs]). *)

  val is_equivalent : diff_result -> bool
  (** [is_equivalent res] returns [true] iff [res = Equivalent]. *)

  val compare_bases : string -> string -> diff_result
  (** [compare_bases bdir1 bdir2] structurally compares two databases across
      persons and families. Access rights, events, relationships, and attributes
      must be strictly identical across all entities. *)

  val compare_nldb : string -> string -> (unit, string) result
  (** [compare_nldb bdir1 bdir2] compares note links in NLDB logically
      between [bdir1] and [bdir2], ignoring file-level page ordering differences.
      Returns [Ok ()] if logically equivalent, or [Error msg] on mismatch. *)
end
