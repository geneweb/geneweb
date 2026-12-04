(** Low-level test fixture generator, patch injection, and preservation assertions. *)

type scenario_mode =
  | Light
  | Heavy
  | Vital_events
  | Identity
  | Topology
  | Notes
  | Full
  | Corrupt

val scenario_mode_of_string : string -> (scenario_mode, string) result
(** [scenario_mode_of_string s] parses a scenario mode string.
    Supported modes: ["light"], ["heavy"], ["vital_events"] / ["vitals"],
    ["identity"], ["topology"] / ["graph"], ["notes"], ["full"] / ["comprehensive"],
    ["corrupt"] / ["integrity"]. *)

val string_of_scenario_mode : scenario_mode -> string
(** [string_of_scenario_mode mode] returns the canonical string representation. *)

module Io : sig
  val with_base : string -> (Gwdb.base -> 'a) -> 'a
  (** [with_base bdir f] sets up the sandbox base directory, opens [bdir] with
      [Gwdb.open_base], passes it to [f], and guarantees [Gwdb.close_base]
      via [Fun.protect]. *)
end

module Patch : sig
  val apply_occupation : string -> int -> string -> unit
  (** [apply_occupation bdir iper new_occ] commits an occupation patch for person index [iper]. *)

  val apply_name : string -> int -> string -> string -> unit
  (** [apply_name bdir iper fn sn] commits a first name and surname patch for person index [iper]. *)

  val create_scenario : string -> scenario_mode -> (unit, string) result
  (** [create_scenario bdir mode] applies the specified test patch scenario.
      Returns [Ok ()] on success, or [Error msg] if [bdir] is empty. *)

  val assert_preserved : string -> scenario_mode -> (unit, string) result
  (** [assert_preserved bdir mode] verifies that patched fields, relationships,
      and lookup indexes remain intact in [bdir].
      Returns [Ok ()] on success, or [Error msg] if data loss is detected. *)
end

module Cli : sig
  val run : string array -> unit
  (** [run argv] parses command-line arguments and dispatches execution. *)
end
