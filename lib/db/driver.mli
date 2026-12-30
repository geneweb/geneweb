(* Copyright (c) 1998-2007 INRIA *)

type istr
(** String id *)

type ifam
(** Family id *)

type iper
(** Person id *)

module type Indexed = sig
  type t

  val dummy : t
  val is_dummy : t -> bool

  val hash : t -> int
  (** Compute a hash of an indexed value. This function is just the identity
      because a [t] value is already a hash.

      The hash should use only on values from a common database index. *)

  val equal : t -> t -> bool
  val compare : t -> t -> int
  val to_string : t -> string
  val of_string : string -> t
  val pp : t Fmt.t

  module Set : Set.S with type elt = t
  module Map : Map.S with type key = t
  module Table : Hashtbl.S with type key = t
end

module Istr : sig
  type t = istr

  include Indexed with type t := t

  val empty : t
  (** Identifier of the empty string (""). *)

  val quest : t
  (** Identifier of the question mark ("?") *)

  val is_empty : t -> bool
  val is_quest : t -> bool
end

module Ifam : Indexed with type t = ifam
module Iper : Indexed with type t = iper

(** {2 Database management} *)

type base
(** The database representation. *)

val make :
  string ->
  string list ->
  ((int, int, int) Def.gen_person array
  * int Def.gen_ascend array
  * int Def.gen_union array)
  * ((int, int, int) Def.gen_family array
    * int Adef.gen_couple array
    * int Def.gen_descend array)
  * string array
  * Def.base_notes ->
  (base -> 'a) ->
  'a
(** [make bpath particles arrays k] create a base at [bpath] with [arrays] as
    content and invokes the continuation [k] with it. *)

val load_database : string -> unit
(** [load_database bpath] loads the database at [bpath] into memory.

    The base is read-only and any attempt to modify its values will result in
    failure.

    A caveat of this function is that the allocated memory cannot be freed
    before the current process terminates. Under the hood, it uses the Ancient
    library to map the database into memory, outside the OCaml heap. As a
    result, the OCaml garbage collector cannot reclaim it and the delete
    function of Ancient is flawed. For this reason, this function should only be
    used with databases that are intended to remain in memory during the entire
    execution of the current process.

    @raise Failwith if the base has already been loaded. *)

exception Incompatible_format of string * string * string list
(** Raised by {!with_database} when the {i base} or {i patches} file was written
    in a format this executable cannot read:
    [(file, found_header, readable_headers)]. *)

val incompatible_format_message : string -> string -> string list -> string
(** English message for {!Incompatible_format} (logs, command-line tools). *)

val with_database : string -> (base -> 'a) -> 'a
(** [with_database bpath k] loads the database at [bpath] and invokes the
    continuation [k] with it.

    If the database at [bpath] has already been loaded into memory with
    [load_database], the function uses this in-memory base instead of reloading
    it, unless the base was built again since: it is then read on disk.

    If the database at [bpath] was not loaded in memory, it is unloaded after
    [k] is executed. *)

val sync : ?scratch:bool -> ?indexes:bool -> base -> unit
(** [sync scratch base] Ensure that everything is synced on disk.

    Depending on the backend, it may perform various operation such as indexes
    rebuilding, and it might be a lengthy operation.

    Use [scratch] (default false) to sync and rebuild the whole database: its
    misc notes ({i notes_d}) are then replaced by those of [base]. Otherwise,
    only changes that occured since the last [sync] call are treated, and
    {i notes_d} is left as it is. With [indexes] at [false] (default [true]),
    the indexes of the names, strings and dictionaries are not rewritten: only
    when the changes are none of theirs, as the consanguinity or the occurrence
    numbers (see {!Outbase.output}). *)

val reindex : string -> bool
(** [reindex bpath] rewrites the index of the dictionaries of the database at
    [bpath] (files {i base.inx} and {i base.dat}) from the files of the base,
    its patches left aside, and upgrades a base of format GnWb0025 to the
    current format. It returns [false], writing nothing, for a base of an
    earlier format, which must be rebuilt (gwu then gwc). The base must be
    locked by the caller. *)

(** {2 Unique identifiers} *)

type person
(** Person data structure *)

type family
(** Family data structure *)

type relation = (iper, istr) Def.gen_relation
(** Database implementation for [Def.gen_relation] *)

type title = istr Def.gen_title
(** Database implementation for [Def.gen_title] *)

type pers_event = (iper, istr) Def.gen_pers_event
(** Database implementation for [Def.pers_event] *)

type fam_event = (iper, istr) Def.gen_fam_event
(** Database implementation for [Def.fam_event] *)

type string_person_index
(** Data structure for optimised search throughout index by name (surname or
    first name). *)

val empty_person : base -> iper -> person
(** Returns unitialised person with the giving id. *)

val empty_family : base -> ifam -> family
(** Returns unitialised family with the giving id. *)

val patched : base -> Iper.Set.t * Ifam.Set.t
(** [patched base] is the set of persons and of families modified since the base
    was last written: those of the {i patches} file. *)

val iper_exists : base -> iper -> bool
(** Tells if person with giving id exists in the base. *)

val ifam_exists : base -> ifam -> bool
(** Tells if family with giving id exists in the base. *)

(** {2 Getters}
    Getters are used to extract information about person and family. If
    corresponding information part isn't present, driver load it from the disk
    and cache it so further gets will return result immediately. *)

val get_access : person -> Def.access
(** Get privacy settings that define access to person's data *)

val get_aliases : person -> istr list
(** Get person's aliases ids *)

val get_baptism : person -> Adef.cdate
(** Get person's baptism date *)

val get_baptism_note : person -> istr
(** Get person's baptism note id *)

val get_baptism_place : person -> istr
(** Get person's baptism place id *)

val get_baptism_src : person -> istr
(** Get person's baptism source id *)

val get_birth : person -> Adef.cdate
(** Get person's birth date *)

val get_birth_note : person -> istr
(** Get person's birth note id *)

val get_birth_place : person -> istr
(** Get person's birth place id *)

val get_birth_src : person -> istr
(** Get person's birth source id *)

val get_burial : person -> Def.burial
(** Get information about person's burial *)

val get_burial_note : person -> istr
(** Get person's burial note id *)

val get_burial_place : person -> istr
(** Get person's burial place id *)

val get_burial_src : person -> istr
(** Get person's burial source id *)

val get_children : family -> iper array
(** Get array of family's children ids *)

val get_comment : family -> istr
(** Get family's comment (notes) id *)

val get_consang : person -> Adef.fix
(** Get person's consanguinity degree with his ascendants *)

val get_death : person -> Def.death
(** Get person's death status *)

val get_death_note : person -> istr
(** Get person's death note id *)

val get_death_place : person -> istr
(** Get person's death place id *)

val get_death_src : person -> istr
(** Get person's death source id *)

val get_divorce : family -> Def.divorce
(** Get family's divorce status *)

val get_separation : family -> Def.divorce
(** Get family's separation status *)

val get_family : person -> ifam array
(** Get array of family's ids to which a person belongs as parent (person's
    union) *)

val get_father : family -> iper
(** Get family's father id (from the family's couple) *)

val get_fevents : family -> fam_event list
(** Get family's event list *)

val get_first_name : person -> istr
(** Get person's first name id *)

val get_first_names_aliases : person -> istr list
(** Get list of person's first name aliases ids *)

val get_fsources : family -> istr
(** Get family's sources id *)

val get_ifam : family -> ifam
(** Get family's id *)

val get_image : person -> istr
(** Get id of path to person's image *)

val get_iper : person -> iper
(** Get person's id *)

val get_marriage : family -> Adef.cdate
(** Get family's marriage date *)

val get_marriage_note : family -> istr
(** Get family's marriage note id *)

val get_marriage_place : family -> istr
(** Get family's marriage place id *)

val get_marriage_src : family -> istr
(** Get family's marriage source id *)

val get_mother : family -> iper
(** Get family's mother id (from the family's couple) *)

val get_notes : person -> istr
(** Get person's notes id *)

val get_occ : person -> int
(** Get person's occurence number *)

val get_occupation : person -> istr
(** Get person's occupation id *)

val get_origin_file : family -> istr
(** Get family's origin file (e.g. a .gw or .ged filename) id *)

val get_parent_array : family -> iper array
(** Get family's parents ids (father and mother from family's couple) *)

val get_parents : person -> ifam option
(** Get person's family id to which his parents belong (as family's couple) *)

val get_pevents : person -> pers_event list
(** Get person's event list *)

val get_psources : person -> istr
(** Get person's sources id *)

val get_public_name : person -> istr
(** Get person's public name id *)

val get_qualifiers : person -> istr list
(** Get list of person's qualifiers ids *)

val get_related : person -> iper list
(** Get person's related persons ids *)

val get_relation : family -> Def.relation_kind
(** Get relation kind between couple in the family *)

val get_rparents : person -> relation list
(** Get person's relations with not native parents *)

val get_sex : person -> Def.sex
(** Get person's sex *)

val get_surname : person -> istr
(** Get person's surname id *)

val get_surnames_aliases : person -> istr list
(** Get person's surname aliases ids *)

val get_titles : person -> title list
(** Get list of person's nobility titles *)

val get_witnesses : family -> iper array
(** Get array of family's witnesses ids *)

val gen_couple_of_family : family -> iper Adef.gen_couple
(** Extract [gen_couple] from [family]. *)

val gen_descend_of_family : family -> iper Def.gen_descend
(** Extract [gen_descend] from [family]. *)

val gen_family_of_family : family -> (iper, ifam, istr) Def.gen_family
(** Extract [gen_family] from [family]. *)

val gen_person_of_person : person -> (iper, iper, istr) Def.gen_person
(** Extract [gen_person] from [person]. *)

val gen_ascend_of_person : person -> ifam Def.gen_ascend
(** Extract [gen_ascend] from [person]. *)

val gen_union_of_person : person -> ifam Def.gen_union
(** Extract [gen_union] from [person]. *)

val family_of_gen_family :
  base ->
  (iper, ifam, istr) Def.gen_family
  * iper Adef.gen_couple
  * iper Def.gen_descend ->
  family
(** Create [family] from associated values. *)

val person_of_gen_person :
  base ->
  (iper, iper, istr) Def.gen_person * ifam Def.gen_ascend * ifam Def.gen_union ->
  person
(** Create [person] from associated values. *)

val poi : base -> iper -> person
(** Create uninitialised person with giving id *)

val foi : base -> ifam -> family
(** Create uninitialised family with giving id *)

val sou : base -> istr -> string
(** Returns string that has giving id from the base *)

val no_person : iper -> (iper, iper, istr) Def.gen_person
(** Returns unitialised [gen_person] with giving id *)

val no_ascend : ifam Def.gen_ascend
(** Returns unitialised [gen_ascend] *)

val no_union : ifam Def.gen_union
(** Returns unitialised [gen_union] *)

val no_family : ifam -> (iper, ifam, istr) Def.gen_family
(** Returns unitialised [gen_family] with giving id *)

val no_descend : iper Def.gen_descend
(** Returns unitialised [gen_descend] *)

val no_couple : iper Adef.gen_couple
(** Returns unitialised [gen_couple] *)

val nb_of_persons : base -> int
(** Returns number of persons inside the database *)

val nb_of_real_persons : base -> int
(** Returns number of defined persons (without bogus definition "? ?") inside
    the database *)

val nb_of_families : base -> int
(** Returns number of families inside the database *)

val nb_of_strings : base -> int
(** Returns the number of strings (istr) in the database, read from the header.
    Counts all string kinds (names, places, sources, ...), so it is an upper
    bound on the number of distinct place strings. *)

val bname : base -> string
(** Returns database name *)

val patch_person : base -> iper -> (iper, iper, istr) Def.gen_person -> unit
(** Modify/add person with the giving id in the base. When a name, title or the
    sex changes, new names are added to the patched name index for the person
    and for the spouses and children of his families. Modification stay blocked
    until call of [commit_patches]. *)

val reindex_names : base -> iper -> unit
(** [reindex_names base ip] adds to the patched name index the names of person
    [ip], of his spouses and of his children, as they stand in the patches. Call
    it after changing the couples, unions or children of [ip] without changing
    his names: the misc names of a wife include her husbands' surnames, those of
    a child his father's title places. *)

val patch_ascend : base -> iper -> ifam Def.gen_ascend -> unit
(** Modify/add ascendants of a person with a giving id. Modification stay
    blocked until call of [commit_patches]. *)

val patch_union : base -> iper -> ifam Def.gen_union -> unit
(** Modify/add union of a person with a giving id. Modification stay blocked
    until call of [commit_patches]. *)

val patch_family : base -> ifam -> (iper, ifam, istr) Def.gen_family -> unit
(** Modify/add family with a giving id. Modification stay blocked until call of
    [commit_patches]. *)

val patch_descend : base -> ifam -> iper Def.gen_descend -> unit
(** Modify/add descendants of a family with a giving id. Modification stay
    blocked until call of [commit_patches]. *)

val patch_couple : base -> ifam -> iper Adef.gen_couple -> unit
(** Modify/add couple of a family with a giving id. Modification stay blocked
    until call of [commit_patches]. *)

val insert_string : base -> string -> istr
(** Modify/add string with a giving id. If string already exists return its id.
    Modification stay blocked until call of [commit_patches]. *)

val replace_string : base -> string -> string -> istr
(** [replace_string base old_s new_s] rewrites in place the string of the id of
    [old_s], so every record pointing to that id now reads [new_s], and returns
    that id. If [old_s] does not exist, [new_s] is inserted as by
    {!insert_string}. If [new_s] already exists, nothing is changed and the id
    of [new_s] is returned: an id different from the one of [old_s] means the
    references to [old_s] must be moved by the caller. Modification stay blocked
    until call of [commit_patches]. *)

val find_string : base -> string -> istr option
(** [find_string base s] is the id of [s] if it exists in [base] (pending
    patches included), without inserting it. *)

val commit_patches : ?write_to_disk:bool -> base -> unit
(** Commit blocked modifications (patches) and, unless [write_to_disk] is
    [false] (default [true]), update the "patches" and "nb_persons" files on
    disk. Use [~write_to_disk:false] only when [sync] follows, since [sync]
    rewrites the whole base and removes the "patches" file. The index of the
    consanguinities ({!ConsangIndex}) is outdated for the persons whose parents
    change and for those becoming or no longer named "? ?", recorded in its
    journal for [consang] to compute them again with their descendants. *)

val consang_index : base -> iper -> ConsangIndex.entry
(** [consang_index base ip] is the record of [ip] in the index of the
    consanguinities of [base]. *)

val consanguinity : base -> iper -> float option
(** [consanguinity base ip] is the consanguinity of [ip] in the index of the
    consanguinities, [None] when it is outdated there. A person the index does
    not have yet takes the value of the base, written by the former versions of
    [consang]. *)

val update_consang_index :
  ?counts:bool ->
  base ->
  ((iper -> ConsangIndex.entry) ->
  (iper -> ConsangIndex.entry -> unit) ->
  iper list ->
  'a) ->
  'a
(** See {!ConsangIndex.update}. *)

val cache_consang_index :
  base ->
  ((iper -> ConsangIndex.entry) -> (iper -> ConsangIndex.entry -> unit) -> unit) ->
  unit
(** See {!ConsangIndex.cache}. *)

val consang_stamp : base -> float option
(** See {!ConsangIndex.stamp}. *)

val counts_stamp : base -> float option
(** See {!ConsangIndex.counts_stamp}. *)

val consang_pending : base -> int
(** See {!ConsangIndex.pending}. *)

val commit_notes : base -> string -> string -> unit
(** [commit_notes fname s] Update content of the notes/extended page file
    [fname] if exists. *)

val commit_wiznotes : base -> string -> string -> unit
(** [commit_wiznotes fname s] Update content of the wizard notes page file
    [fname] if exists. *)

val new_iper : base -> iper
(** Retruns new unused person's id *)

val new_ifam : base -> ifam
(** Retruns new unused family's id *)

val insert_person : base -> iper -> (iper, iper, istr) Def.gen_person -> unit
(** Same as [patch_person] *)

val insert_ascend : base -> iper -> ifam Def.gen_ascend -> unit
(** Same as [patch_ascend] *)

val insert_union : base -> iper -> ifam Def.gen_union -> unit
(** Same as [patch_union] *)

val insert_family : base -> ifam -> (iper, ifam, istr) Def.gen_family -> unit
(** Same as [patch_family] *)

val insert_family_with_couple_and_descendants :
  base ->
  (iper, ifam, istr) Def.gen_family ->
  iper Adef.gen_couple ->
  iper Def.gen_descend ->
  ifam
(** [insert_family base f c d] Add a new family with its couple and descendants
    the in the [base]. Allocate and returns the fresh new id for this family.
    [f] SHOULD be defined using [dummy_ifam]. *)

val insert_descend : base -> ifam -> iper Def.gen_descend -> unit
(** Same as [patch_couple] *)

val insert_person_with_union_and_ascendants :
  base ->
  (iper, iper, istr) Def.gen_person ->
  ifam Def.gen_ascend ->
  ifam Def.gen_union ->
  iper
(** [insert_person base p a u] Add a new person with its union and ascendants in
    the [base]. Allocate and returns the fresh new id for this person. [p]
    SHOULD be defined using [dummy_iper]. *)

val insert_couple : base -> ifam -> iper Adef.gen_couple -> unit
(** Same as [patch_descend] *)

val delete_person : base -> iper -> unit
(** Remplace person with the giving id by bogus definition and clear person's
    data structure. *)

val delete_person_rec : base -> iper -> unit
(** [delete_person_rec base iper] recursively deletes data as follows:
    - If data to be deleted is linked and useful, it is replaced by empty data.
      Otherwise, it is deleted.
    - If empty data is linked to deleted data, it is clean up as well. *)

val delete_family_rec : base -> ifam -> unit
(** [delete_family_rec base iper] recursively deletes data as follows:
    - If data to be deleted is linked and useful, it is replaced by empty data.
      Otherwise, it is deleted.
    - If empty data is linked to deleted data, it is clean up as well. *)

val delete_ascend : base -> iper -> unit
(** Clear person's ascendants data structure *)

val delete_family : base -> ifam -> unit
(** Remplace family with the giving id by dummy family and clear family's data
    structure. *)

val delete_descend : base -> ifam -> unit
(** Clear family's descendants data structure *)

val delete_couple : base -> ifam -> unit
(** Clear family's couple data structure *)

val person_of_key : base -> string -> string -> int -> iper option
(** [person_of_key first_name surname occ] returns person from his key
    information (first name, surname and occurence number) *)

val persons_of_name : base -> string -> iper list
(** Return list of person ids that have giving name (could be one of the mix).
*)

val persons_of_first_name : base -> string_person_index
(** Returns data structure that allows to make optimised search throughout index
    by first name *)

val persons_of_surname : base -> string_person_index
(** Returns data structure that allows to make optimised search throughout index
    by surname *)

val spi_first : string_person_index -> string -> istr
(** Returns first [first/sur]name id starting with that string *)

val spi_next : string_person_index -> istr -> istr
(** Retruns next [first/sur]name id that follows giving name's id by
    Gutil.alphabetical order *)

val spi_find : string_person_index -> istr -> iper list
(** Retruns all persons id having that [first/sur]name. *)

val spi_count : string_person_index -> istr -> int
(** [spi_count spi istr] Number of persons having that [first/sur]name, read
    from the index of the dictionaries without listing them on a base of the
    current format. *)

(** {2 Dictionaries}

    Queries over the index of the dictionaries ({!Dict}), written by gwc in
    {i base.inx} and {i base.dat} and corrected by the committed patches. A
    prefix selects the entries whose key ({!Dict.key}) starts with it: those
    whose displayed text starts with it. Entries come in the order of their
    keys. *)

val dict_size : base -> Dict.t -> string -> int
(** [dict_size base dict prefix] Number of entries starting with [prefix]. *)

val dict_groups : base -> Dict.t -> string -> (string * int) list
(** [dict_groups base dict prefix] The entries starting with [prefix] grouped by
    the character following it: the prefix of each group, one character longer
    than [prefix], and its number of entries. The entries displayed exactly as
    [prefix] (a place with its suburbs, a surname with or without a particle)
    form a group whose prefix is [prefix]. *)

val dict_entries : base -> Dict.t -> string -> istr list
(** [dict_entries base dict prefix] The entries starting with [prefix]. *)

val dict_entries_count : base -> Dict.t -> string -> (istr * int) list
(** [dict_entries_count base dict prefix] The entries starting with [prefix],
    each with its {!dict_count}, read in order: much faster than calling
    {!dict_count} for each entry. *)

val dict_exact_count : base -> Dict.t -> string -> (istr * int) list
(** [dict_exact_count base dict prefix] The entries displayed exactly as
    [prefix], the group of [prefix] itself in {!dict_groups}, each with its
    {!dict_count}. *)

val dict_records : base -> Dict.t -> istr -> iper list * ifam list
(** [dict_records base dict istr] The persons and the families using [istr] in
    the fields of [dict]. *)

val dict_has : base -> Dict.t -> bool
(** [dict_has base dict] Whether the index of [base] has the section of [dict]:
    an index written before [dict] was defined has not, until the base is
    rebuilt. *)

val dict_version : base -> (string * string) option
(** [dict_version base] The directory of [base] and the version of what the
    [dict_*] queries answer from: the index of the dictionaries and the patches
    correcting it. Two bases opened with the same directory and version give the
    same answers, so a result computed from these queries can be kept by the
    process and reused (see {!Geneweb.DictMemo}). [None] when the version is not
    known: no patches file, or patches committed through [base] since it was
    opened. *)

val dict_count : base -> Dict.t -> istr -> int
(** [dict_count base dict istr] Number of persons and families using [istr] in
    the fields of [dict], without reading them. *)

val dict_select :
  base ->
  Dict.t ->
  (istr -> bool) ->
  ((iper -> unit) -> unit) * ((ifam -> unit) -> unit)
(** [dict_select base dict select] Iterators, in increasing order, over the
    persons and over the families using an entry of [dict] whose string id
    satisfies [select], marked with one byte per person and per family from the
    index of the dictionaries. On a base without index (of an earlier format, or
    whose {i base.inx} is missing), [select] is not called and they iterate over
    all the persons and families. *)

val half_unknown : base -> Dict.t -> iper list
(** [half_unknown base dict] The persons whose name of [dict] ([First_name] or
    [Surname]) is ["?"] while the other one is not: such a person is never found
    by its key. Read from the index of the dictionaries, without loading the
    persons. Empty for the other dictionaries, and on a base without index. *)

val base_visible_get : base -> (person -> bool) -> iper -> bool
(** [base_visible_get base fct ip] get visibility of person [ip] ([true] for not
    visible (restrited)) from the [base]. If file {i restrict} is present then
    read it to get visibility information. If person's visibility isn't known,
    then set it with [fct]. Used when mode `use_restrict` is ativated *)

val base_visible_write : base -> unit
(** Write updated visibility information to the {i restricted} file; nothing on
    a read-only base, the file being a cache. *)

val base_particles : base -> Re.re
(** Return regular expression that matches all defined in the [base] particles.
*)

val base_strings_of_first_name : base -> string -> istr list
(** [base_strings_of_first_name base x] Return the list of first names (as
    [istr]) being equal or to [x] using {!val:Name.crush_lower} comparison. [x]
    could be also a substring of the matched first name. *)

val base_strings_of_surname : base -> string -> istr list
(** [base_strings_of_surname base x] Return the list of surnames (as [istr])
    being equal to [x] using {!val:Name.crush_lower} comparison. [x] could be
    also a substring of the matched surname. *)

val load_ascends_array : base -> unit
(** Load array of ascendants in the memory and cache it so it could be accessed
    instantly by other functions unless [clear_ascends_array] is called. *)

val load_unions_array : base -> unit
(** Load array of unions in the memory and cache it so it could be accessed
    instantly by other functions unless [clear_unions_array] is called. *)

val load_couples_array : base -> unit
(** Load array of couples in the memory and cache it so it could be accessed
    instantly by other functions unless [clear_couples_array] is called. *)

val load_descends_array : base -> unit
(** Load array of descendants in the memory and cache it so it could be accessed
    instantly by other functions unless [clear_descends_array] is called. *)

val load_strings_array : base -> unit
(** Load array of strings in the memory and cache it so it could be accessed
    instantly by other functions unless [clear_strings_array] is called. *)

val load_persons_array : base -> unit
(** Load array of persons in the memory and cache it so it could be accessed
    instantly by other functions unless [clear_persons_array] is called. *)

val load_families_array : base -> unit
(** Load array of families in the memory and cache it so it could be accessed
    instantly by other functions unless [clear_families_array] is called. *)

val clear_ascends_array : base -> unit
(** Remove array of ascendants from the memory *)

val clear_unions_array : base -> unit
(** Remove array of unions from the memory *)

val clear_couples_array : base -> unit
(** Remove array of couples from the memory *)

val clear_descends_array : base -> unit
(** Remove array of descendants from the memory *)

val clear_strings_array : base -> unit
(** Remove array of strings from the memory *)

val clear_persons_array : base -> unit
(** Remove array of persons from the memory *)

val clear_families_array : base -> unit
(** Remove array of families from the memory *)

val base_notes_read : base -> string -> string
(** [base_notes_read base fname] read and return content of [fname] note (either
    database note either extended page). *)

val base_wiznotes_read : base -> string -> string
(** [base_wiznotes_read base fname] read and return content of [fname] note
    (either database note either extended page). *)

val base_notes_are_empty : base -> string -> bool
(** Says if note has empty content *)

val base_notes_origin_file : base -> string
(** Retruns origin file (.gw file) of the note *)

val base_notes_dir : base -> string
(** Directory where extended pages are stored *)

val base_wiznotes_dir : base -> string
(** Directory where wizard notes are stored *)

val date_of_last_change : base -> float
(** Returns last modification time of the database on disk *)

(** {2 Useful collections} *)

val ipers : base -> iper Collection.t
(** Collection of person's ids *)

val persons : base -> person Collection.t
(** Collection of persons *)

val ifams : ?select:(ifam -> bool) -> base -> ifam Collection.t
(** Collection of family's ids *)

val families : ?select:(family -> bool) -> base -> family Collection.t
(** Collection of families *)

(** {2 Useful markers} *)

val iper_marker : iper Collection.t -> 'a -> (iper, 'a) Collection.Marker.t
(** [iper_marker c v] create marker over collection of person's ids and
    initialise it for every element with [v] *)

val ifam_marker : ifam Collection.t -> 'a -> (ifam, 'a) Collection.Marker.t
(** [ifam_marker c v] create marker over collection of family's ids and
    initialise it for every element with [v] *)

val current_base_format : string
(** Header of the {i base} files written by this version. *)

val base_format : base -> string
(** Header of the {i base} file of an open base. A base of an earlier format
    than {!current_base_format} is converted on every read: it works, but more
    slowly, until it is rebuilt (gwu then gwc). *)

val base_format_of_dir : string -> string
(** Header of the {i base} file of the database at [bpath], read without opening
    the database; [""] if it cannot be read. *)

type base_format_status = Database.base_format_status =
  | Current  (** Written by this version. *)
  | Older of string
      (** Header of an earlier format, read with conversion on every access:
          rebuild the base (gwu then gwc). *)
  | Unreadable of string
      (** Header of a {i base} or {i patches} format this version cannot read
          (written by another version), or [""] if the {i base} file cannot be
          read at all. *)

val base_format_status_of_dir : string -> base_format_status
(** Whether the database at [bpath] can be read by this version, from the
    headers of its {i base} and {i patches} files only, without opening it. *)

val check_nldb_format : base -> [ `Ok | `BadFormat | `NoFile ]
(** Check notes_links file format without reading content. *)

val read_nldb : base -> (iper, ifam) Def.NLDB.t
(** TODOOCP : doc *)

val nldb_is_empty : base -> bool
(** [nldb_is_empty base] is [read_nldb base = []], without reading the database:
    true when the file is missing, has an unsupported format, or holds no link.
*)

val write_nldb : base -> (iper, ifam) Def.NLDB.t -> unit

val person_misc_names : base -> person -> (person -> title list) -> string list
(** [person_misc_names base p nobtit] computes various mix between all kind of
    names of a person's entry [p] from the database [base]. [nobtit] is used to
    return a title entries for passed in argument person. *)

val p_first_name : base -> person -> string
(** Returns first name of person. *)

val p_first_name_raw : base -> person -> string
(** Returns first name of person with declension data. *)

val p_surname : base -> person -> string
(** Returns surname of person *)

val p_surname_raw : base -> person -> string
(** Returns surname of person with declension data *)

val children_of_p : base -> person -> iper list
(** Returns list of children ids for every family for giving person *)

val nobtitles :
  base -> string list Lazy.t -> string list Lazy.t -> person -> title list
(** [nobtitles base allowed_titles denied_titles p] returns list of titles of a
    person [p] that apprears in [allowed_titles] and doesn't appears in
    [denied_titles]. If [allowed_titles] is empty the every title is allowed *)
