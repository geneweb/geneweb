type point = { year : int; month : int; day : int; count : int }

let file_name = "stats.txt"

let digits s =
  s <> "" && String.for_all (fun c -> c >= '0' && c <= '9') s

let int_of_digits s = if digits s then int_of_string_opt s else None

let days_in_month year month =
  match month with
  | 2 ->
      if (year mod 4 = 0 && year mod 100 <> 0) || year mod 400 = 0 then 29
      else 28
  | 4 | 6 | 9 | 11 -> 30
  | _ -> 31

(* "YYYY[-MM[-DD]]:count" *)
let parse_item s =
  match String.index_opt s ':' with
  | None -> None
  | Some i -> (
      let date = String.sub s 0 i in
      let count = String.sub s (i + 1) (String.length s - i - 1) in
      let point y m d =
        match (int_of_digits y, int_of_digits count) with
        | Some year, Some count when String.length y = 4 -> (
            match (Option.map int_of_digits m, Option.map int_of_digits d) with
            | None, None -> Some { year; month = 0; day = 0; count }
            | Some (Some month), None when month >= 1 && month <= 12 ->
                Some { year; month; day = 0; count }
            | Some (Some month), Some (Some day)
              when month >= 1 && month <= 12 && day >= 1
                   && day <= days_in_month year month ->
                Some { year; month; day; count }
            | _ -> None)
        | _ -> None
      in
      match String.split_on_char '-' date with
      | [ y ] -> point y None None
      | [ y; m ] -> point y (Some m) None
      | [ y; m; d ] -> point y (Some m) (Some d)
      | _ -> None)

let strip_comment line =
  match String.index_opt line '#' with
  | Some i -> String.sub line 0 i
  | None -> line

let parse_line line =
  strip_comment line
  |> String.map (fun c ->
         match c with ',' | ';' | '\t' | '\r' -> ' ' | c -> c)
  |> String.split_on_char ' '
  |> List.filter_map parse_item

let parse text = List.concat_map parse_line (String.split_on_char '\n' text)

let date_string p =
  if p.month = 0 then Printf.sprintf "%04d" p.year
  else if p.day = 0 then Printf.sprintf "%04d-%02d" p.year p.month
  else Printf.sprintf "%04d-%02d-%02d" p.year p.month p.day

let to_string p = Printf.sprintf "%s:%d" (date_string p) p.count

let sdn p =
  let month, day =
    if p.month = 0 then (7, 1) else if p.day = 0 then (p.month, 15)
    else (p.month, p.day)
  in
  Date.to_sdn ~from:Adef.Dgregorian
    { Adef.day; month; year = p.year; prec = Adef.Sure; delta = 0 }

let point_of_today today count =
  { year = today.Adef.year; month = today.month; day = today.day; count }

let same_date a b = a.year = b.year && a.month = b.month && a.day = b.day

let record ~today ~count lines =
  let p = point_of_today today count in
  (* [after]: the lines after the last measure, in their order; [before]:
     the lines before it, reversed *)
  let rec split after rev =
    match rev with
    | [] -> None
    | line :: before -> (
        match parse_line line with
        | [] -> split (line :: after) before
        | items -> Some (after, items, before))
  in
  match split [] (List.rev lines) with
  | Some (_, [ q ], _) when same_date p q && q.count = count -> None
  | Some (after, [ q ], before) when same_date p q ->
      Some (List.rev_append before (to_string p :: after))
  | Some _ | None -> Some (List.rev (to_string p :: List.rev lines))

let rate ~days ~today ~count points =
  let now = sdn (point_of_today today count) in
  let lo = (days + 1) / 2 and hi = 2 * days in
  let best =
    List.fold_left
      (fun best p ->
        let age = now - sdn p in
        if age < lo || age > hi then best
        else
          match best with
          | Some (a, _) when abs (a - days) < abs (age - days) -> best
          | Some (a, _) when abs (a - days) = abs (age - days) && a >= age ->
              best
          | Some _ | None -> Some (age, p.count))
      None points
  in
  Option.map
    (fun (age, c) ->
      Float.to_int
        (Float.round
           (float_of_int (count - c) *. float_of_int days /. float_of_int age)))
    best

let header =
  [
    "# Growth of the base, for m=STATS: one \"date:count\" per line,";
    "# date YYYY, YYYY-MM or YYYY-MM-DD. gwd records the number of";
    "# persons of the day at each computation of the statistics.";
  ]

let read_lines file =
  match
    Secure.with_open_in_bin file (fun ic ->
        really_input_string ic (in_channel_length ic))
  with
  | text ->
      let lines = String.split_on_char '\n' text in
      let lines =
        match List.rev lines with "" :: rest -> List.rev rest | _ -> lines
      in
      Some lines
  | exception Sys_error _ -> None

let write_lines dir file lines =
  let tmp = Printf.sprintf "%s.%d.tmp" file (Unix.getpid ()) in
  try
    Filesystem.create_dir ~parent:true dir;
    Secure.with_open_out_bin tmp (fun oc ->
        List.iter
          (fun l ->
            output_string oc l;
            output_char oc '\n')
          lines;
        flush oc);
    Sys.rename tmp file
  with Sys_error _ | Unix.Unix_error _ | Failure _ -> (
    try Sys.remove tmp with Sys_error _ -> ())

let update ~dir ~seed ~today ~count =
  let file = Filename.concat dir file_name in
  let lines =
    match read_lines file with
    | Some lines -> lines
    | None ->
        List.rev_append (List.rev header)
        @@ List.map to_string
            (List.stable_sort
               (fun a b -> compare (sdn a) (sdn b))
               (parse (Option.value ~default:"" seed)))
  in
  let lines =
    if today.Adef.year <= 0 then lines
    else
      match record ~today ~count lines with
      | Some lines ->
          write_lines dir file lines;
          lines
      | None -> lines
  in
  List.stable_sort
    (fun a b -> compare (sdn a) (sdn b))
    (List.concat_map parse_line lines)
