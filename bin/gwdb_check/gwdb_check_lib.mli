(** Low-level database comparison, structural diffing, and equivalence checking. *)

module Io : sig
  val with_secure_in_bin : string -> (in_channel -> 'a) -> 'a
  (** [with_secure_in_bin path f] safely opens a binary channel via [Secure.open_in_bin],
      ensuring channel closure on exit or failure. *)

  val with_base : string -> (Gwdb.base -> 'a) -> 'a
  (** [with_base bdir f] safely opens a database at [bdir], disabling fpoi cache,
      and guarantees that [Gwdb.close_base] is invoked upon completion. *)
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
  (** [is_equivalent res] returns [true] if [res = Equivalent], [false] otherwise. *)

  val compare_bases :
    ?ignore_origin_file:bool -> string -> string -> diff_result
  (** [compare_bases ?ignore_origin_file bdir1 bdir2] compares entity records
      (persons and families) between two database directories, returning a
      [diff_result]. When [ignore_origin_file] is [true], differences in family
      [origin_file] metadata are ignored. *)

  val compare_nldb : string -> string -> (unit, string) result
  (** [compare_nldb bdir1 bdir2] compares notes_links entries between two databases
      after normalizing entry ordering. Returns [Ok ()] if identical, or [Error msg]. *)

  val verify_access_diff : string -> string -> (unit, string) result
  (** [verify_access_diff bdir1 bdir2] verifies that person access rights between
      [bdir1] and [bdir2] are strictly identical. Returns [Ok ()] if identical, or [Error msg]. *)

  val compare_search_indexes : string -> string -> (unit, string) result
  (** [compare_search_indexes bdir1 bdir2] verifies logical equivalence of search indexes
      ([snames], [fnames], [snames_marital], etc.) and lookup queries
      ([Gwdb.persons_stream_of_surname_prefix], [Gwdb.persons_stream_of_first_name_prefix],
      [Gutil.person_ht_find_all]) across two databases. Returns [Ok ()] if identical,
      or [Error msg]. *)
end
