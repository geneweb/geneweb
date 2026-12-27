(** Lives on a common time axis: the days when a person may be, or must be,
    alive.

    The days are given by their SDN, [min_int] and [max_int] standing for no
    bound as in {!Lifespan.interval}. *)

type interval = int * int

val position : interval -> (int * bool) option
(** [position interval] is the day where a date is drawn, and whether it is
    exact to the year: the middle of the interval, its only bound when it has a
    single one, [None] without any. *)

type t = {
  first : int;  (** Earliest possible birth, [min_int] when unknown. *)
  from : int;  (** Birth at the latest. *)
  upto : int;  (** Death at the earliest. *)
  last : int;  (** Latest possible death, [max_int] when unknown. *)
}

val life : born:interval -> died:interval -> interval list -> t option
(** [life ~born ~died seen] is the span of a life; [from] and [upto] are always
    known. [seen] are the dates when the person was alive (unions, births of
    children): they are only used in place of an unknown birth or death, so that
    a life without recorded death lasts at least until the last of them, and
    those out of the known bounds are left out. [None] without any date. *)

val birth : t -> int
(** [birth life] is the day taken for the birth: the middle of the days when it
    may be, the latest of them when the earliest is unknown. *)

val year : int -> float
(** [year sdn] is the Gregorian year of the day [sdn] and its part elapsed, in
    hundredths. *)
