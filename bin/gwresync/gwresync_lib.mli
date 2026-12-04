(** Unified database synchronization and maintenance library. *)

module Privacy : sig
  val apply_cutoff_date :
    base:Gwdb.base -> cutoff_year:int -> verbosity:int -> bool
  (** Estimate dates and apply privacy access rules (Public / Private)
      based on a cutoff birth year. Returns [true] if any modifications were made. *)

  val apply_list :
    base:Gwdb.base -> access:Def.access -> file:string -> verbosity:int -> bool
  (** Apply explicit access override for persons listed in [file].
      Returns [true] if any person's access level changed. *)
end

module Integrity : sig
  val perform_fixes : base:Gwdb.base -> verbosity:int -> int
  (** Perform database integrity checks and repairs. Returns the count of fixes performed. *)
end

module CycleCheck : sig
  val detect_loop : base:Gwdb.base -> bool
  (** Check for ancestor-descendant cycle loops in the database.
      Returns [true] if a loop is detected. *)
end

module Consanguinity : sig
  val compute : base:Gwdb.base -> scratch:bool -> verbosity:int -> bool
  (** Calculate consanguinity values across the database. *)
end

module NotesIndexing : sig
  val compute : base:Gwdb.base -> bdir:string -> verbosity:int -> unit
  (** Index cross-references and links in database notes. *)
end

type options = {
  bname : string;
  fast : bool;
  cutoff_year : int option;
  whitelist_file : string;
  blacklist_file : string;
  no_consang : bool;
  verbosity : int;
}
(** Configuration parameters for database synchronization. *)

val default_options : options
(** Default options for synchronization. *)

val execute : options -> unit
(** [execute options] executes the complete database synchronization pipeline:
    1. Sets sandbox directory and acquires the database file lock.
    2. Opens the database [options.bname] (loading memory arrays if [options.fast] is true).
    3. Applies cutoff birth date privacy rules if [options.cutoff_year] is provided.
    4. Applies explicit whitelists and blacklists if files are provided.
    5. Performs integrity checks and repairs.
    6. Checks for graph cycles and computes consanguinity (unless [options.no_consang] is true).
    7. Indexes note cross-links.
    8. Atomically commits pending patches in memory without transient disk writes.
    9. Synchronizes databases, updates caches (sosa, visited), and releases locks. *)
