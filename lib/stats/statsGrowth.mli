(** Growth of a base, for the chart of [m=STATS].

    The file [<base>.gwb/config/stats.txt] holds one measure per line,
    ["date:count"], the date being [YYYY], [YYYY-MM] or [YYYY-MM-DD]. Several
    measures may share a line, separated by spaces, commas or semicolons, and
    ["#"] starts a comment. Each computation of the statistics records the
    number of persons of the day, so that the file builds the curve and gives
    the recent progression. *)

type point = { year : int; month : int; day : int; count : int }
(** A measure: [count] persons at this date. [month] and [day] are 0 when
    unknown. *)

val file_name : string
(** ["stats.txt"]. *)

val parse : string -> point list
(** [parse text] is the list of the measures of [text], in their order.
    Malformed items are ignored. *)

val to_string : point -> string
(** [to_string p] is ["YYYY-MM-DD:count"], or its shorter form for a partial
    date. *)

val date_string : point -> string
(** [date_string p] is the date part of {!to_string}. *)

val sdn : point -> int
(** [sdn p] is the day number of [p]: the 15th of its month when the day is
    unknown, July 1st when the month is. *)

val record : today:Adef.dmy -> count:int -> string list -> string list option
(** [record ~today ~count lines] adds the measure of [today] to the lines of the
    file: it replaces the last measure when that one is of [today], else it is
    appended. [None] when the file already holds this measure. *)

val rate : days:int -> today:Adef.dmy -> count:int -> point list -> int option
(** [rate ~days ~today ~count points] is the progression of [count] over a
    period of [days] days ending [today], brought back to [days] days. It is
    measured from the point whose age is the closest to [days], between half and
    twice [days]; [None] without such a point. *)

val update :
  dir:string -> seed:string option -> today:Adef.dmy -> count:int -> point list
(** [update ~dir ~seed ~today ~count] records [count] for [today] in the file
    [dir/stats.txt], creating it from the measures of [seed] (the former base
    variable [stats_growth]) when it does not exist, and returns all the
    measures, sorted by date, [today]'s included. A file that cannot be written
    is left as is. *)
