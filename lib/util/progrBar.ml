(* $Id: progrBar.ml,v 5.4 2007-02-01 10:28:55 ddr Exp $ *)

(* bar size in characters *)
let size = 60
let draw_rep = 5
let draw = "|/-\\"
let empty = ref '.'
let full = ref '#'
let draw_len = String.length draw
let pb_cnt = size * draw_rep * draw_len
let default_width = 60
let default_empty = '.'
let default_full = '#'
let stdout_is_tty = Unix.isatty Unix.stdout
let stderr_is_tty = Unix.isatty Unix.stderr

(* GW_PROGRESS=<file>: the progress is also written to this file, one line
   "<label>\t<done>\t<total>", replaced at most every half second, whatever
   the terminal and the verbosity: gwsetup reads it to show the progress of
   the tool it runs *)
let report_file =
  match Sys.getenv_opt "GW_PROGRESS" with
  | Some f when f <> "" -> Some f
  | _ -> None

let report_last = ref 0.
let report_label = ref ""

let report ?(force = false) label cur total =
  match report_file with
  | None -> ()
  | Some f ->
      let now = Unix.gettimeofday () in
      if force || (cur >= total && total > 0) || now -. !report_last >= 0.5
      then (
        report_last := now;
        try
          let tmp = f ^ ".tmp" in
          Out_channel.with_open_bin tmp (fun oc ->
              Printf.fprintf oc "%s\t%d\t%d\n" label cur total);
          Sys.rename tmp f
        with Sys_error _ -> ())

let set_label label =
  report_label := label;
  report ~force:true label 0 0

type t = {
  ppf : Format.formatter;
  width : int;
  empty : char;
  full : char;
  disabled : bool;
  mutable last_output : float;
}

let progress t current total =
  report !report_label current total;
  if not @@ t.disabled then
    let now = Unix.gettimeofday () in
    if now -. t.last_output < 0.2 then ()
    else (
      t.last_output <- now;
      let filled = current * t.width / total in
      let bar =
        Format.asprintf "%s%s"
          (String.make filled t.full)
          (String.make (t.width - filled) t.empty)
      in
      Format.fprintf t.ppf "\r[%s] %d%%" bar (current * 100 / total);
      Format.pp_print_flush t.ppf ())

let finish t =
  Format.fprintf t.ppf "\r[%s] 100%%@." (String.make t.width t.full)

let with_bar ?(width = default_width) ?(empty = default_empty)
    ?(full = default_full) ?(disabled = false) ppf f =
  let disabled = disabled || not stdout_is_tty in
  let t = { ppf; width; empty; full; disabled; last_output = 0. } in
  if not disabled then (
    Format.pp_print_flush t.ppf ();
    Fun.protect ~finally:(fun () -> finish t) @@ fun () -> f t)
  else f t

let start () =
  report ~force:true !report_label 0 1;
  if stderr_is_tty then (
    for _i = 1 to size do
      Printf.eprintf "%c" !empty
    done;
    Printf.eprintf "\013")

let run cnt max_cnt =
  report !report_label (cnt + 1) max_cnt;
  if stderr_is_tty then (
    let pb_cnt = if max_cnt < pb_cnt then size * draw_len else pb_cnt in
    let already_disp = cnt * size / max_cnt in
    let to_disp = (cnt + 1) * size / max_cnt in
    for _i = already_disp + 1 to to_disp do
      Printf.eprintf "%c" !full
    done;
    let already_disp = cnt * pb_cnt / max_cnt in
    let to_disp = (cnt + 1) * pb_cnt / max_cnt in
    (if cnt = max_cnt - 1 then Printf.eprintf " \008"
     else if to_disp > already_disp then
       let k = to_disp mod draw_len in
       let k = if k < 0 then draw_len + k else k in
       Printf.eprintf "%c\008" draw.[k]);
    flush stderr)

let suspend () =
  if stderr_is_tty then (
    Printf.eprintf "%c\n" !full;
    flush stderr)

let restart cnt max_cnt =
  start ();
  for i = 0 to cnt do
    run i max_cnt
  done

let finish () =
  if stderr_is_tty then (
    Printf.eprintf "\n";
    flush stderr)
