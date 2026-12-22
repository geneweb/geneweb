open Geneweb

let src = Logs.Src.create ~doc:"Login guard" "LOGIN"

module Log = (val Logs.src_log src : Logs.LOG)

let max_failures = 10

(* in seconds; the message "NOTIF too many login failures" tells 15 minutes *)
let window = 900.
let file () = GWPARAM.adm_file "login_failures"

(* The loopback address is not limited: it is the one of every client behind a
   local proxy missing from --trusted-proxy. An IPv6 client owns a whole /64
   network. *)
let key addr =
  match Ipaddr.of_string addr with
  | Error _ -> None
  | Ok a -> (
      match (Ipaddr.to_v4 a, a) with
      | Some v4, _ ->
          if Ipaddr.V4.compare v4 Ipaddr.V4.localhost = 0 then None
          else Some (Ipaddr.V4.to_string v4)
      | None, Ipaddr.V6 v6 ->
          if Ipaddr.V6.compare v6 Ipaddr.V6.localhost = 0 then None
          else
            Some
              (Ipaddr.V6.to_string
                 (Ipaddr.V6.Prefix.network (Ipaddr.V6.Prefix.make 64 v6)))
      | None, Ipaddr.V4 _ -> None)

let read tm =
  let parse line =
    match String.split_on_char ' ' line with
    | [ t; k ] -> (
        match float_of_string_opt t with
        | Some t when tm -. t < window -> Some (t, k)
        | Some _ | None -> None)
    | _ -> None
  in
  match Secure.with_open_in_text (file ()) In_channel.input_all with
  | s -> List.filter_map parse (String.split_on_char '\n' s)
  | exception Sys_error _ -> []

let count k l = List.length (List.filter (fun (_, k') -> k' = k) l)

let blocked tm addr =
  match key addr with
  | None -> false
  | Some k -> count k (read tm) >= max_failures

let record tm addr user =
  Log.warn (fun k -> k "login failure from %s (%s)" addr (String.escaped user));
  match key addr with
  | None -> ()
  | Some k -> (
      let on_exn _exn _bt = () in
      Lock.control ~on_exn ~wait:true
        ~lock_file:(GWPARAM.adm_file "login_failures.lck")
      @@ fun () ->
      let l = (tm, k) :: read tm in
      if count k l = max_failures then
        Log.warn (fun f -> f "logins from %s refused for a while" k);
      try
        Secure.with_open_out_gen
          [ Open_wronly; Open_creat; Open_trunc; Open_text ] 0o600 (file ())
          (fun oc ->
            List.iter (fun (t, k) -> Printf.fprintf oc "%.0f %s\n" t k) l)
      with Sys_error _ -> ())
