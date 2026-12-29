(* Copyright (c) 2006-2007 INRIA *)
val particles_file : string ref
(** File containing particles definitions. Default is etc/particles.txt
    priorities: 1/ particles.txt if exists in bname.gwb 2/ value of -particles
    argument 3/ etc/particles.txt *)

val verbose : bool ref
(** Global variable that indicates either servers should be in verbose mode. *)

val list_iter_first : (bool -> 'a -> unit) -> 'a list -> unit
(** [list_iter_first f l] iter over first element with [f true] and over others
    with [f false]. *)

val strip_all_trailing_spaces : string -> string
(** Remove all trailing spaces in string *)

(* [decline dform dformat] encode name that could be declined (like in the czech language)
   and its declination form in more comprehensible for computer format.
   Declination form [dform] is one of the follows:
   - 'n' for nominative
   - 'a' for accusative
   - 'g' for genitif
   Declination format [dformat] describes how does a name changes throughout different
   declination forms comparing to the nominative form.
   See {{: https://geneweb.tuxfamily.org/wiki/declension }Declination in Geneweb} for more details.
   Example 1: [decline 'a' "Vladana:a:Vladanu:g:Vladany"] returns encoding "@(@(a)@(a?Vladanu:g?Vladany:Vladana))."
   Example 2: [decline 'a' "Vladana:a:-u:g:-y"] returns encoding "@(@(a)Vladan@(a?u:g?y:a))"
   @deprecated *)
val decline : char -> string -> string

val nominative : string -> string
(** Encodes name for nominative declination format.
    @deprecated *)

val mkdir_p : ?perm:int -> string -> unit
(** [mkdir_p ?perm dir] Create the directory [dir]. No error if existing, make
    parent directories as needed. *)

val lock_file : string -> string
(** Returns the name of a lock file (with extension .lck). Result is generally
    used as an argument for [Lock.control] function. *)

val initial : string -> int
(** Returns position of first capital letter in the name (0 if no capitals). *)

val input_particles : string -> string list
(** [input_particles fname] read file and returns list of lines. Empty lines are
    skipped. *)

val surnames_pieces : string -> string list
(** Divide surnames on pieces. Every separated word that contains at least 4
    character forms one piece. Words that contains less than 4 characters or
    words "saint" and "sainte" are considered as the particles and are attached
    to the another word to form a piece. If string contains less than two
    pieces, returns an empty list. *)

val utf_8_of_iso_8859_1 : string -> string
(** Convert encoded string with ISO 8859-1 to UTF 8 *)

val iso_8859_1_of_utf_8 : string -> string
(** Convert encoded string with UTF 8 to ISO 8859-1 *)

val roman_of_arabian : int -> string
(** Convert arabic number (int) to roman (string). Number should be < 4000. *)

val arabian_of_roman : string -> int
(** Convert roman number (string) to arabic (int). Number should be less or
    equal to MMMCMXCIX (3999). *)

val fallback : (string * string) list ref

val read_fallback : string -> string -> unit
(** reads a file lexicon.gwf which defines a possible fallback language for each
    of the available languages. Most of the lines of this file are commented and
    can be uncommented by the user who can place the new file in bases/etc/lang
*)

val input_lexicon :
  string -> (string, string) Hashtbl.t -> (unit -> in_channel) -> unit
(** [input_lexicon lang ht open_file] open {i lexicon.txt} file with
    [open_file ()], parse it and fill [ht] where key is the keyword and value is
    a coresponding traduction associated to a [lang] language code. The second
    parameter defines a set of fallback languages if a translation is not
    available in a given language. If traduction line has a form [->: kw] it
    associates to the current section name the value associated to [kw] section
    name inside [ht] (keyword alias). *)

module StrSet : Set.S with type elt = string
(** Set of strings *)

val tr : char -> char -> string -> string
(** [tr c1 c2 str] Return a new string which is the same as [str] with all
    occurences of [c1] replaced by [c2]. If [str] does not contain [c1] [str] is
    returned untouched. *)

val unsafe_tr : char -> char -> string -> string
(** [unsafe_tr c1 c2 str] Update [str] in place. Replace all occurences of [c1]
    by [c2]. *)

val start_with_wildcard : string -> int -> string -> bool
(** [start_with_wildcard prefix off str] Test if [str] starts with [prefix] (at
    offset [off]). Occurences of ['_'] in [prefix] will match both ['_'] and
    [' '] in [str] and trailing ['_'] of [prefix] is treated as an optional
    ['_'] [' '].

    Raise [Invalid_argument] if [off] is not a valid index in [str]. *)

val contains : string -> string -> bool
(** [contains str sub] Test [sub] is contained in [str]. *)

val compile_particles : string list -> Re.re
(** [compile_particles list] Compile [list] so it can be used with
    [get_particle] or [compare_after_particle] function. *)

val get_particle : Re.re -> string -> string
(** [get_particle particles name] Return [p] where [p] is in [particles] and is
    prefix of [name]. If no such [p] exists, empty string [""] is returned. *)

val surname_components : Re.re -> string -> string list
(** [surname_components particles s] The components of the surname [s] under
    which it is also indexed: its words, separated by spaces and hyphens,
    without the particles [particles] (see {!get_particle}) found at the start
    of any word, then the runs of several consecutive words between two
    particles. Words of fewer than three bytes ("La", "Le") and the words
    "saint" and "sainte" are left out, but kept in the runs; [s] itself is left
    out. With the particles "de " and "du ", ["de Lagoutte du Vivier"] gives
    ["Lagoutte"; "Vivier"] and ["de La Tour"] gives ["La Tour"; "Tour"]. *)

val compare_after_particle : Re.re -> string -> string -> int
(** [compare_after_particle particles s1 s2] compare strings [s1] [s2] starting
    from the first character after particle's match. If they are equal, compare
    particles. *)

val rm : string -> unit
(** [rm fname] Remove [fname]. If [fname] does not exists, do nothing. On
    Windows, tried again for a second while another program holds the file. A
    file that disappears in the meantime is no error. *)

val mv : string -> string -> unit
(** [mv src dst] Move [src] to [dst]. If [src] does not exists, do nothing.
    Tried again as {!rm}. *)

val string_of_int_sep : string -> int -> string
(** [string_of_int_sep "," 1000000] is ["1,000,000"] *)

val list_compare : ('a -> 'a -> int) -> 'a list -> 'a list -> int
(** [list_compare cmp l1 l2] Comparison function for lists, using [cmp] to
    compare each elements *)

val array_find_map : ('a -> 'b option) -> 'a array -> 'b option
(** [array_find_map f a] applies [f] to the elements of [a] in order, and
    returns the first result of the form [Some v], or [None] if none exist. TODO
    OCaml 4.13; use Stdlib *)

val check_magic : string -> in_channel -> bool
(** [check_magic magic ic] Read (and consume) the [magic] string at the
    beggining of [ic] and return [true]. If [ic] does not start with [magic],
    reset the reading position of [ic] to where is was before you call
    [check_magic] and return [false]. *)

val executable_magic : string
(** Magic string are either get from {i GW_EXECUTABLE_MAGIC} environement
    variable either generated from the md5sum of the running executable. It can
    be used for volatile files which can be easily corrupted by any change in
    program or data representation. *)

val random_magic : string
(** Magic string generated from 30 random bits. It should be different each time
    you launch the program. *)

val array_except : 'a -> 'a array -> 'a array
(** [array_except value array] Return a new array containing all the elements
    from [array] except the first occurence of [value] *)

val default_particles : string list
(** List of default particles used in GeneWeb *)

val array_forall2 : ('a -> 'b -> bool) -> 'a array -> 'b array -> bool
(** [array_forall2 p a b] Checks if all elements of the arrays satisfy the
    predicate [p]. That is, it returns
    [(p a1 b1) && (p a2 b2) && ... && (p an bn)]. Raise Invalid_argument if the
    two lists are determined to have different lengths. *)

val list_replace : 'a -> 'a -> 'a list -> 'a list
(** [list_replace old_v new_v list] Return the same list as [list] were the
    first occurence of [old_v] has been replaced by [new_v]. If [old_v] is
    unbound, the list is returned unchanged. *)

val input_file_ic : in_channel -> string
(** Read the content of a file. Starts from the position where it is when
    calling [input_file_ic], and read until the end of the file.

    This function avoid crashes with text files on Windows platform.

    If the channel is opened on a file that is not a regular file, the result is
    meaningless. *)

val normalize_utf_8 : string -> string
(** [normalize_utf_8 s] Return [s] normalized using
    {{:http://www.unicode.org/glossary/#normalization_form_c}NFC} with all
    malformed UTF-8 character replaced by
    {{:http://unicode.org/glossary/#replacement_character}the replacement
     character} *)

val list_map_sort_uniq : ('a -> 'b) -> 'a list -> 'b list
(** [list_map_sort_uniq f l] apply [f] to every element and return sorted with
    Merge Sort algorithm list where every element is unique. *)

val list_rev_map_append : ('a -> 'b) -> 'a list -> 'b list -> 'b list
(** [list_rev_map_append f l1 l2] apply [f] to every element in [l1], reverse it
    and concat with [l2]. *)

val read_or_create_value :
  ?magic:string -> ?wait:bool -> string -> (unit -> 'a) -> 'a
(** [read_or_create_value ?magic fname create]

    If [fname] exists (and starts and ends with [magic] if this one is
    provided), return the unmarshalled value. If it does not, or does not start
    with [magic], or if unmarshalling raise an exception, [create] function is
    used to produce the value to be marshalled.

    On Windows, file is not locked. *)

module Bench : sig
  type t
  (** Results of a benchmarks. *)

  val pp : t Fmt.t
  (** [pp ppf t] prints on one line the elapsed and CPU times, the memory
      allocated and the number of major collections, e.g.
      ["7.011711s (~7.011244s CPU), 3.1 GB allocated, 5 major GC"]. *)

  val bench : (unit -> 'a) -> t * 'a
  (** [bench f] executes [f] and returns its result and its benchmark. The GC
      counters are read by [Gc.quick_stat]: [Gc.stat] would walk the whole heap,
      a cost counted in the time of every request. *)
end

val encode : string -> Adef.encoded_string
(** [encode s] Encodes the string [s] in another string where spaces and special
    characters are coded. This allows to put such strings in html links <a
    href=...>. This is the same encoding done by Web browsers in forms. *)

val decode : Adef.encoded_string -> string
(** [decode s] Does the inverse job than [code], restoring the initial string.
    The heading and trailing spaces are stripped. *)

val gen_decode : bool -> Adef.encoded_string -> string
(** Like above but heading and trailing spaces are stripped only if bool
    parameter is [true]. [decode] = [gen_decode true]. *)

val sprintf_date : Unix.tm -> Adef.safe_string
(** Print a date using "%04d-%02d-%02d %02d:%02d:%02d" format Example :
    2021-12-13 22:35:08. *)

val epoch_of_date : string -> int option
(** [epoch_of_date s] is the epoch of [s], a local time printed by
    {!val:sprintf_date}, or [None] if [s] has another format. *)

val rev_input_line : in_channel -> int -> bytes ref * int ref -> string * int
(** [rev_input_line ic pos (rbytes, rpos)] Read characters in reverse order from
    the given input channel, until a newline character is encountered. Return
    the string of all characters read, without the newline character (nor the
    carriage return of a CRLF ending) at the end, and the position of the first
    character of the returned line (to be used with next [rev_input_line] call).

    [rpos] and [rbytes] are intermediate between [ic] and reading functions. At
    the beginig when [!rpos = 0] and [rbytes] is empty, initialise buffer with
    the size = 1024, then reads last 1024 characters from [ci]. When [rpos]
    comes down to 0, resize buffer *2 and reads 2048 characters before 1024 last
    characters. [rpos] and [rbytes] must be the same in each subsequents calls

    Raises [End_of_file] if the beginning of the file is reached at the
    beginning of line. *)

val search_asset_opt : string -> string option
(** [search_asset fname] Searches for a file in assets directories. i.e.
    directories previously registered with [Secure.add_assets] *)

val rm_rf : string -> unit
(** [rm_rf dir] Remove directory [dir] and everything inside [dir]. *)

val filter_map : ('a -> 'b option) -> 'a list -> 'b list
(** [filter_map fn list] is a combination of map and filter. Not tail-recursive.
*)

val groupby :
  key:('a -> 'k) -> value:('a -> 'v) -> 'a list -> ('k * 'v list) list
(** [groupby ~key ~value list] Group the elements returning the same key
    together. Ordering of elements is unspecified. *)

val digest : string -> string
(** [digest s] Returns the (128 bits long, using MD5 algorithm) digest of [s].
*)

val empty_person : 'string -> 'string -> (unit, _, 'string) Def.gen_person
(** [empty_person empty quest] returns a Def.gen_person with [first_name] and
    [surname] initialized to [quest], other 'string field initialized to
    [empty], and only empty arrays/lists. *)

val empty_family : 'string -> (_, unit, 'string) Def.gen_family
(** [empty_family empty] returns a Def.gen_person with string field initialized
    initialized with [empty] and only empty arrays/lists. *)

val good_name : string -> bool
(** test the base name fir accepted characters: a..z, A..Z, - *)
