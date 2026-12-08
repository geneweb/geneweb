val save_mem : bool ref
(** Flag that enables memory saving by calling gc sometimes *)

val set_index_budget : int -> unit
(** [set_index_budget bytes] Size of the landmarks of each dictionary in the
    index written by {!output} and {!output_index} (see {!BaseIndex.output}).
    Default: {!BaseIndex.default_budget}. *)

val output :
  ?indexes:bool ->
  ?renumbered:bool ->
  ?replace_notes_d:bool ->
  Dbdisk.dsk_base ->
  unit
(** [output ~indexes ~renumbered ~replace_notes_d base] uses data section of the
    [base] to store database on the disk in the files:

    - {i base} main file that stores all the arrays of the database
    - {i base.acc} direct accesses to arrays inside {i base} (list of offsets
      for every array)
    - {i names.inx} 3 different name indexes :

    - For all kind of mix between person's names. Associate hash value of the
      name to the array of persons (index of its entry) containing the given
      name
    - sub-strings of surname. Associate hash value of the sub-string to the
      array of string indexes of the names that contains mentionned sub string.
    - sub-strings of first name. Same storage principe as for surname
      sub-strings.
    - {i names.acc} direct accesses to arrays inside {i names.inx}.
    - {i strings.inx} strings index. Associate hash of the string to the index
      of its entry in the base's string array. Save also previus value in the
      case of collision of hash.
    - {i base.inx} and {i base.dat} index of the dictionaries (first names,
      surnames, places, sources...), see {!BaseIndex}. Its sections of first
      names and surnames replace {i fnames.*} and {i snames.*} of earlier
      formats, which are removed.
    - {i notes} text file containing data base notes.
    - {i notes_d} directory containing .txt for each extended page, replaced by
      the pages of [base] with [replace_notes_d] (a base built from scratch),
      left as it is otherwise (default [false]): the pages saved by gwd are
      already there.
    - {i particles.txt} text file with autorised name's particles.

    With [indexes] at [false] (default [true]), {i names.*}, {i strings.inx} and
    {i base.inx}/{i base.dat} are left as they are: only for changes that no
    index holds, the consanguinity or the occurrence numbers of persons.

    With [renumbered] (default [true]), the persons and families of [base] may
    not have the numbers of those of the base on the disk (new base, garbage
    collection): the base gets a new identity ({!BaseId}) and
    {i synchro_patches} is removed. At [false], both are kept. *)

val output_index : Dbdisk.dsk_base -> unit
(** [output_index base] writes the files {i base.inx} and {i base.dat} of [base]
    alone (see {!output}). A base of format GnWb0025, which only lacks them, is
    upgraded to the current format: its header is rewritten and its files
    {i snames.*} and {i fnames.*} are removed.

    @raise Invalid_argument for a base of an earlier format. *)
