let file bpath = Filename.concat bpath "base_id"

let read bpath =
  match Secure.with_open_in_bin (file bpath) In_channel.input_line with
  | Some id when id <> "" -> Some id
  | Some _ | None -> None
  | exception Sys_error _ -> None

let renew bpath =
  let id = Printf.sprintf "%.6f-%d" (Unix.gettimeofday ()) (Unix.getpid ()) in
  let tmp = file bpath ^ ".tmp" in
  Secure.with_open_out_bin tmp (fun oc -> output_string oc (id ^ "\n"));
  Sys.rename tmp (file bpath);
  id

let ensure bpath = match read bpath with Some id -> id | None -> renew bpath
