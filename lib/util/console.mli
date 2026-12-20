(** Output of the command line tools, on the error output: a title, one line per
    step with its status, its result and its duration, the diagnostics of the
    step indented under it, and a summary.

    {v
    gwc · a2 → bases/a2.gwb
    ✓ Compile        1 file                                                  2 s
    ✗ Link           2 errors                                               12 s
        Error: Person already defined: "Jean.1 WEIẞ"
      ↳ linking again with the former folding
    v}

    On a terminal whose [TERM] is set, the statuses are coloured symbols (✓ ⚠ ✗
    ·) and the durations are dimmed; elsewhere (a file, the log of gwsetup, the
    console of Windows), they are words ([ok], [warn], [error], [info]) and the
    other symbols are in ASCII. [NO_COLOR] disables the colours, [FORCE_COLOR]
    enables them (e.g. for mintty). On any terminal, a running step shows a
    transient line, with a progress bar if [progress_bars] is set. *)

val colored : tty:bool -> bool
(** Whether to colour an output, [tty] telling if it is a terminal: only if
    [TERM] is set, which excludes the console of Windows. [NO_COLOR] and
    [FORCE_COLOR] take precedence. *)

val verbosity : int ref
(** [0] (quiet): only the errors and the warnings, with their steps; [1]
    (default): all the steps, the title and the summary; [2] (verbose): the
    details too, and no transient line. *)

val progress_bars : bool ref
(** Show the progress of a step in its transient line. *)

type status = Ok | Warn | Error | Info

val count : int -> string
(** [count 187160] is ["187 160"]. *)

val plural : int -> string -> string -> string
(** [plural n one many] is [count n] followed by [one] if [n = 1], by [many]
    otherwise. *)

val join : string list -> string
(** Join the non-empty strings with [" · "]. *)

val title : string -> string -> string -> unit
(** [title tool bname bpath] prints the title of a tool run on a base, [bpath]
    with [/] as separator on every system. *)

val line : status -> string -> string -> unit
(** [line status label result] prints a line without duration, for an event that
    is not a step. *)

val step : string -> unit
(** [step label] starts a step: its diagnostics are kept until [finish]. *)

val progress : int -> int -> unit
(** [progress i total] shows the progress of the current step. *)

val finish : ?status:status -> string -> unit
(** [finish ~status result] prints the line of the current step, with its result
    and its duration, then its diagnostics. The status is [Error] if the step
    has errors, [Warn] if it has warnings and [status] is [Ok] (the default);
    their numbers precede the result. A step not finished when the program exits
    is finished with [Error]. *)

val diag : ('a, Format.formatter, unit, unit) format4 -> 'a
(** Print a diagnostic, possibly in several parts of lines, under the current
    step (indented, empty lines dropped), or at once without step. *)

val error : ('a, Format.formatter, unit, unit) format4 -> 'a
(** [diag] prefixed with ["Error: "], counted by the step. *)

val warning : ('a, Format.formatter, unit, unit) format4 -> 'a
(** [diag] prefixed with ["Warning: "], counted by the step. *)

val detail : ('a, Format.formatter, unit, unit) format4 -> 'a
(** [diag] when verbose, nothing otherwise. *)

val activity : string -> unit
(** [activity s] tells what the current step is doing: [s] replaces the
    transient line of the step, is a [detail], and ends the line of the step
    (["stopped at: s"]) if the program exits before its end. *)

val consequence : ('a, Format.formatter, unit, unit) format4 -> 'a
(** Print, after a step, a consequence of it after an arrow (↳), its other lines
    indented. *)

val summary : status -> string -> string -> unit
(** [summary status label result] prints the last line of a tool, with the time
    elapsed since its start. *)
