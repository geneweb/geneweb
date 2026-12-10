(** Lines of large files compared as multisets, with a bounded memory: the lines
    are sorted by blocks written to temporary files, then merged. *)

type reader
(** The lines of a file, sorted in byte order. *)

val sorted :
  tmp_dir:string ->
  ?block:int ->
  ?progress:(int -> int -> unit) ->
  normalise:(string -> string option) ->
  string ->
  reader
(** [sorted ~tmp_dir ~normalise file] reads [file] and sorts its lines, after
    [normalise] (a line is dropped when it gives [None]), by blocks of at most
    [block] bytes (default 128 MB) written into [tmp_dir]. [progress read size]
    is called while reading, in bytes. *)

val lines : reader -> int
(** Number of lines kept. *)

val compare :
  reader -> reader -> lost:(string -> unit) -> added:(string -> unit) -> unit
(** [compare r1 r2 ~lost ~added] calls [lost] for each line of [r1] missing from
    [r2] and [added] for each line of [r2] missing from [r1], repeated lines
    being counted, then closes the readers and removes their temporary files. *)
