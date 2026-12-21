type dsk_person = (int, int, int) Def.gen_person
type dsk_ascend = int Def.gen_ascend
type dsk_union = int Def.gen_union
type dsk_family = (int, int, int) Def.gen_family
type dsk_couple = int Adef.gen_couple
type dsk_descend = int Def.gen_descend
type dsk_title = int Def.gen_title

type 'a record_access = {
  load_array : unit -> unit;
  get : int -> 'a;
  get_nopending : int -> 'a;
  mutable len : int;
  output_array : out_channel -> unit;
  clear_array : unit -> unit;
}

type string_person_index = {
  find : int -> int list;
  cursor : string -> int;
  next : int -> int;
  count : int -> int;
}

type dict_index = {
  dict_size : Dict.t -> string -> int;
  dict_groups : Dict.t -> string -> (string * int) list;
  dict_entries : Dict.t -> string -> int list;
  dict_entries_count : Dict.t -> string -> (int * int) list;
  dict_exact_count : Dict.t -> string -> (int * int) list;
  dict_refs : Dict.t -> int -> int list;
  dict_count : Dict.t -> int -> int;
  dict_first : Dict.t -> string -> int option;
  dict_after : Dict.t -> int -> int option;
  (* Whether the index has the section of a dictionary: an index written
     before a dictionary was defined has not. *)
  dict_has : Dict.t -> bool;
  dict_version : unit -> string option;
}

type perm = RDONLY | RDRW

type base_data = {
  persons : dsk_person record_access;
  ascends : dsk_ascend record_access;
  unions : dsk_union record_access;
  families : dsk_family record_access;
  couples : dsk_couple record_access;
  descends : dsk_descend record_access;
  strings : string record_access;
  particles_txt : string list;
  particles : Re.re Lazy.t;
  bnotes : Def.base_notes;
  bpath : string;
  perm : perm;
  consang : ConsangIndex.t;
}

type base_func = {
  person_of_key : string -> string -> int -> int option;
  persons_of_name : string -> int list;
  strings_of_sname : string -> int list;
  strings_of_fname : string -> int list;
  persons_of_surname : string_person_index;
  persons_of_first_name : string_person_index;
  dict_index : dict_index;
  patch_person : int -> dsk_person -> unit;
  patch_ascend : int -> dsk_ascend -> unit;
  patch_union : int -> dsk_union -> unit;
  patch_family : int -> dsk_family -> unit;
  patch_couple : int -> dsk_couple -> unit;
  patch_descend : int -> dsk_descend -> unit;
  patch_name : string -> int -> unit;
  insert_string : string -> int;
  replace_string : string -> string -> int;
  find_string : string -> int option;
  commit_patches : ?write_to_disk:bool -> unit -> unit;
  commit_notes : string -> string -> unit;
  commit_wiznotes : string -> string -> unit;
  nb_of_real_persons : unit -> int;
  iper_exists : int -> bool;
  ifam_exists : int -> bool;
  patched : unit -> int list * int list;
}

type base_version =
  | GnWb0020
  | GnWb0021
  | GnWb0022
  | GnWb0023
  | GnWb0024
  | GnWb0025
  | GnWb0026

type dsk_base = { data : base_data; func : base_func; version : base_version }
