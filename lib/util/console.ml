let verbosity = ref 1
let progress_bars = ref false
let start = Unix.gettimeofday ()
let tty = Unix.isatty Unix.stderr

let colored ~tty =
  (match Sys.getenv_opt "NO_COLOR" with Some s -> s = "" | None -> true)
  &&
  match Sys.getenv_opt "FORCE_COLOR" with
  | None | Some ("" | "0") -> (
      tty
      &&
      match Sys.getenv_opt "TERM" with
      | None | Some ("" | "dumb") -> false
      | Some _ -> true)
  | Some _ -> true

let styled = colored ~tty
let sym fancy plain = if styled then fancy else plain
let sgr code s = if styled then "\027[" ^ code ^ "m" ^ s ^ "\027[0m" else s

type status = Ok | Warn | Error | Info

let mark = function
  | Ok -> sym (sgr "32" "✓") "ok   "
  | Warn -> sym (sgr "33" "⚠") "warn "
  | Error -> sym (sgr "31" "✗") "error"
  | Info -> sym (sgr "2" "·") "info "

let width = 80
let label_width = 14

let length s =
  let n = ref 0 in
  String.iter (fun c -> if Char.code c land 0xC0 <> 0x80 then incr n) s;
  !n

let pad s n = s ^ String.make (max 0 (n - length s)) ' '

let count n =
  let s = string_of_int (abs n) in
  let b = Buffer.create 16 in
  if n < 0 then Buffer.add_char b '-';
  String.iteri
    (fun i c ->
      if i > 0 && (String.length s - i) mod 3 = 0 then Buffer.add_char b ' ';
      Buffer.add_char b c)
    s;
  Buffer.contents b

let plural n one many = count n ^ " " ^ if n = 1 then one else many
let join l = String.concat (sym " · " ", ") (List.filter (( <> ) "") l)

let duration d =
  let s = int_of_float d in
  if d < 1. then "<1 s"
  else if s < 60 then Printf.sprintf "%d s" s
  else if s < 3600 then Printf.sprintf "%d min %d s" (s / 60) (s mod 60)
  else Printf.sprintf "%d h %d min" (s / 3600) (s mod 3600 / 60)

let transient = ref false

let clear () =
  if !transient then (
    prerr_string ("\r" ^ String.make (width - 1) ' ' ^ "\r");
    transient := false)

let show s =
  prerr_string ("\r" ^ s);
  flush stderr;
  transient := true

let print_line status label detail time =
  clear ();
  let left =
    if detail = "" then label else pad label label_width ^ " " ^ detail
  in
  let right =
    match time with
    | None -> ""
    | Some d ->
        let d = duration d in
        let used = length (sym "✓" "error") + 1 + length left + length d in
        String.make (max 1 (width - used)) ' ' ^ sgr "2" d
  in
  prerr_endline
    (mark status ^ " " ^ (if status = Error then sgr "1" left else left) ^ right);
  flush stderr

let shown status = !verbosity >= 1 || status = Error || status = Warn

let title tool bname bpath =
  if !verbosity >= 1 then
    prerr_endline
      (sgr "1"
         (tool ^ sym " · " " " ^ bname ^ sym " → " " -> "
         ^ String.map (function '\\' -> '/' | c -> c) bpath))

let line status label detail =
  if shown status then print_line status label detail None

let summary status label detail =
  if shown status then
    print_line status label detail (Some (Unix.gettimeofday () -. start))

type step = {
  label : string;
  start : float;
  mutable errors : int;
  mutable warnings : int;
  mutable last : float;
  mutable activity : string;
}

let current = ref None
let pending = Buffer.create 1024

let step label =
  current :=
    Some
      {
        label;
        start = Unix.gettimeofday ();
        errors = 0;
        warnings = 0;
        last = 0.;
        activity = "";
      };
  ProgrBar.set_label label;
  if tty && !verbosity = 1 then show (sgr "2" (label ^ sym " …" " ..."))

let progress i total =
  Option.iter (fun st -> ProgrBar.report st.label i total) !current;
  match !current with
  | Some st when !progress_bars && tty && !verbosity = 1 && total > 0 ->
      let now = Unix.gettimeofday () in
      if now -. st.last >= 0.2 then (
        st.last <- now;
        let i = min i total in
        let n = 30 * i / total in
        show
          (pad st.label label_width ^ " " ^ String.make n '#'
          ^ sgr "2" (String.make (30 - n) '.')
          ^ Printf.sprintf " %3d%%" (100 * i / total)))
  | _ -> ()

let finish ?(status = Ok) detail =
  match !current with
  | None -> ()
  | Some st ->
      current := None;
      ProgrBar.report ~force:true st.label 1 1;
      let status =
        if st.errors > 0 then Error
        else if st.warnings > 0 && status = Ok then Warn
        else status
      in
      let detail =
        join
          [
            (if st.errors > 0 then plural st.errors "error" "errors" else "");
            (if st.warnings > 0 then plural st.warnings "warning" "warnings"
             else "");
            detail;
          ]
      in
      if shown status then
        print_line status st.label detail
          (Some (Unix.gettimeofday () -. st.start))
      else clear ();
      List.iter
        (fun l -> if String.trim l <> "" then prerr_endline ("    " ^ l))
        (String.split_on_char '\n' (Buffer.contents pending));
      Buffer.clear pending;
      flush stderr

let () =
  at_exit (fun () ->
      Option.iter
        (fun st ->
          finish ~status:Error
            (if st.activity = "" then "" else "stopped at: " ^ st.activity))
        !current;
      clear ())

let emit s =
  match !current with
  | Some _ -> Buffer.add_string pending s
  | None ->
      clear ();
      prerr_string s;
      flush stderr

let diag fmt = Format.kasprintf emit fmt

let error fmt =
  Format.kasprintf
    (fun s ->
      Option.iter (fun st -> st.errors <- st.errors + 1) !current;
      emit ("Error: " ^ s))
    fmt

let warning fmt =
  Format.kasprintf
    (fun s ->
      Option.iter (fun st -> st.warnings <- st.warnings + 1) !current;
      emit ("Warning: " ^ s))
    fmt

let detail fmt = Format.kasprintf (fun s -> if !verbosity >= 2 then emit s) fmt

let activity s =
  Option.iter
    (fun st ->
      st.activity <- s;
      if tty && !verbosity = 1 then
        show (pad st.label label_width ^ " " ^ sgr "2" s))
    !current;
  if !verbosity >= 2 then emit (s ^ "\n")

let consequence fmt =
  Format.kasprintf
    (fun s ->
      clear ();
      List.iteri
        (fun i l ->
          prerr_endline ((if i = 0 then sym "  ↳ " "  -> " else "    ") ^ l))
        (String.split_on_char '\n' (String.trim s));
      flush stderr)
    fmt
