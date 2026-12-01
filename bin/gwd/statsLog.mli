(** Periodic statistics of a base, appended by gwd to [<base>_stats.txt] in the
    counter directory of the base ({!Layout.cnt}).

    Enabled by [stats_period=n] in the [.gwf] file of the base, [n] being the
    period in minutes; absent or [0] disables it.

    gwd has no timer: at the end of each request, {!record} adds the request
    duration and byte counts to an accumulator ([<base>_qtime.txt], shared by
    the worker processes) and, once the period has elapsed since the last
    snapshot, appends a new one. Without any request, no snapshot is taken.

    Each snapshot is a tab-separated line (a header line is written when the
    file is created): date (UTC, ISO 8601), timestamp, number of persons
    (without "? ?"), number of families, connected users, wizards and friends
    (see {!Geneweb.Config.connections}), robot window (seconds), number of timed
    requests since the previous snapshot, their mean and maximum durations
    (seconds), bytes received and sent since the previous snapshot. Bytes are
    those exchanged by gwd itself (behind a reverse proxy, between the proxy and
    gwd); static files served outside a base request (css, js, fonts) are not
    counted.

    When the file {!Geoip.file} exists, each snapshot also appends to
    [<base>_countries.txt] the countries of the connected users: a tab-separated
    line with the date, the timestamp and the country codes with their number of
    users, ["CC:n"] separated by spaces (see {!Robot.addresses}). Only the
    counts are kept, not the addresses. *)

val record :
  Geneweb.Config.config ->
  window:int ->
  bytes_in:int ->
  bytes_out:int ->
  float option ->
  unit
(** [record conf ~window ~bytes_in ~bytes_out duration] records a request on the
    base of [conf] that received [bytes_in] and sent [bytes_out] bytes;
    [duration] is [None] for a request not included in the durations (binary
    content). Takes a snapshot if one is due. [window] is the robot observation
    window, in seconds. Does nothing when the statistics are disabled or the
    base does not exist; errors are ignored. *)

type outcome =
  | Held  (** the request held the lock *)
  | Locked  (** refused: the lock was still held at the deadline *)
  | Bulk  (** refused at once: the lock was held by a long bulk task *)

val record_write :
  Geneweb.Config.config ->
  outcome ->
  start:float ->
  wait:float ->
  hold:float ->
  commit:float ->
  unit
(** [record_write conf outcome ~start ~wait ~hold ~commit] records a write
    request on the base of [conf], when the statistics are enabled, in the file
    of the month of [start] ({!writes_file}): its first try of the lock at
    [start], the seconds waited for the lock until it was held or refused
    ([wait]), held ([hold], [0] when refused) and spent writing the patches
    ([commit], see {!Geneweb.Util.commit_time}). Called with the lock held for
    [Held], so that the sizes of the files [patches] and [synchro_patches]
    recorded with it are those it left. Errors are logged. *)

val writes_file : Geneweb.Config.config -> int * int -> string
(** [writes_file conf (y, m)] is the path of the file of the write requests of
    the month [m] of the year [y] (local time) on the base of [conf], in the
    counter directory of the base: a header line, then one tab-separated line
    per request: date (UTC, ISO 8601), timestamp of the first try of the lock
    (with milliseconds), command ([m]), outcome ([held], [locked] or [bulk]),
    seconds waited, held and spent writing the patches, sizes in bytes of the
    files [patches] and [synchro_patches]. *)

val stats_file : Geneweb.Config.config -> string
(** [stats_file conf] is the path of the snapshot file of the base of [conf]. *)

val countries_file : Geneweb.Config.config -> string
(** [countries_file conf] is the path of the country file of the base of [conf].
*)
