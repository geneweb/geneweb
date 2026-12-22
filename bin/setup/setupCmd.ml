(* What gwsetup runs, described before it runs.

   A plan is the list of the steps of one gwsetup operation: the tools it
   runs and the files it moves or removes. The confirmation page prints the
   plan and the operation then executes the same plan, so the commands shown
   are the commands run. *)

(* POSIX shell quoting: what is printed can be pasted into a terminal *)
let quote s =
  let safe = function
    | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' -> true
    | '-' | '_' | '.' | '/' | ':' | ',' | '+' | '=' | '@' | '%' -> true
    | _ -> false
  in
  if s <> "" && String.for_all safe s then s
  else "'" ^ String.concat "'\\''" (String.split_on_char '\'' s) ^ "'"

module Command : sig
  type t

  val make : output:string -> path:string -> args:string list -> t
  val path : t -> string
  val with_output : string -> t -> t
  val pp : Format.formatter -> t -> unit

  val run : ?on_start:(int -> unit) -> append:bool -> t -> Unix.process_status
  (** [append:false] truncates the output file first; [on_start] receives the
      pid of the process *)

  val is_failure : Unix.process_status -> bool
end = struct
  type t = { path : string; args : string list; output : string }

  let close_noerr fd = try Unix.close fd with Unix.Unix_error _ -> ()

  let is_failure status =
    match status with
    | Unix.WEXITED 0 -> false
    | Unix.WEXITED _ | Unix.WSIGNALED _ | Unix.WSTOPPED _ -> true

  let run ?(on_start = ignore) ~append { path; args; output } =
    let mode = if append then Unix.O_APPEND else Unix.O_TRUNC in
    let fd = Unix.openfile output [ O_WRONLY; O_CREAT; mode ] 0o644 in
    Fun.protect ~finally:(fun () -> close_noerr fd) @@ fun () ->
    let argv = Array.of_list (path :: args) in
    let pid = Unix.create_process path argv Unix.stdin fd fd in
    on_start pid;
    let (_ : int), status = Unix.waitpid [] pid in
    status

  let pp ppf { path; args; output } =
    let pp_sep ppf () = Format.fprintf ppf " " in
    Format.fprintf ppf "%s %a >%s 2>&1" (quote path)
      (Format.pp_print_list ~pp_sep (fun ppf s ->
           Format.pp_print_string ppf (quote s)))
      args (quote output)

  let path t = t.path
  let with_output output t = { t with output }
  let[@inline] make ~output ~path ~args = { path; args; output }
end

type step =
  | Run of { cmd : Command.t; ok : int list }
      (** exit codes accepted as a success, usually [[0]] *)
  | Mkdir of string  (** create the directory if absent *)
  | Rename of string * string
  | Remove_tree of string  (** absent: nothing to do *)
  | Remove_file of string  (** absent: nothing to do *)

type plan = step list

let run cmd = Run { cmd; ok = [ 0 ] }

let pp_step ppf = function
  | Run { cmd; _ } -> Command.pp ppf cmd
  | Mkdir d -> Format.fprintf ppf "mkdir -p %s" (quote d)
  | Rename (a, b) -> Format.fprintf ppf "mv %s %s" (quote a) (quote b)
  | Remove_tree d -> Format.fprintf ppf "rm -rf %s" (quote d)
  | Remove_file f -> Format.fprintf ppf "rm -f %s" (quote f)

let string_of_step = Format.asprintf "%a" pp_step

let rec mkdir_p d =
  if not (Sys.file_exists d) then (
    mkdir_p (Filename.dirname d);
    try Unix.mkdir d 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ())

(* [check] lets the caller correct the status of a tool (gwsetup infers it
   on Windows); [append] tells whether a previous tool of the plan already
   wrote the output file *)
let run_step ?on_start ~check ~append step =
  Format.eprintf "$ %a@." pp_step step;
  let fail msg =
    Format.eprintf "gwsetup: %s@." msg;
    Unix.WEXITED 2
  in
  match step with
  | Run { cmd; ok } -> (
      match check (Command.run ?on_start ~append cmd) with
      | Unix.WEXITED rc when List.mem rc ok -> Unix.WEXITED 0
      | st -> st
      | exception Unix.Unix_error (e, _, _) ->
          fail (Command.path cmd ^ ": " ^ Unix.error_message e))
  | Mkdir d -> (
      try
        mkdir_p d;
        Unix.WEXITED 0
      with Unix.Unix_error (e, _, _) -> fail (d ^ ": " ^ Unix.error_message e))
  | Rename (a, b) -> (
      try
        Sys.rename a b;
        Unix.WEXITED 0
      with Sys_error msg -> fail msg)
  | Remove_tree d -> (
      try
        if Sys.file_exists d then Mutil.rm_rf d;
        Unix.WEXITED 0
      with Sys_error msg | Failure msg -> fail msg)
  | Remove_file f -> (
      try
        if Sys.file_exists f then Sys.remove f;
        Unix.WEXITED 0
      with Sys_error msg -> fail msg)

(* run the steps in order and stop at the first failure; returns the status
   and the steps not run *)
let execute ?(check = Fun.id) ?(append = false) ?(on_step = fun _ _ -> ()) plan
    =
  let rec loop i append = function
    | [] -> (Unix.WEXITED 0, [])
    | step :: rest ->
        on_step i None;
        let on_start pid = on_step i (Some pid) in
        let st = run_step ~on_start ~check ~append step in
        let append = append || match step with Run _ -> true | _ -> false in
        if Command.is_failure st then (st, rest) else loop (i + 1) append rest
  in
  loop 0 append plan

(* The fields of a form: the values of its name="..." attributes, those of
   the forms it includes with %f<file>; included. They are the only fields
   gwsetup turns into options of the tool: a request can then pass only the
   options its form offers. *)
let form_fields ~read form =
  let re = Str.regexp_case_fold "name=\"?\\([A-Za-z_][A-Za-z0-9_-]*\\)" in
  let inc = Str.regexp "%f\\([^;]+\\);" in
  let rec fields seen acc form =
    if List.mem form seen then (seen, acc)
    else
      match read form with
      | None -> (form :: seen, acc)
      | Some s ->
          let rec names acc i =
            match Str.search_forward re s i with
            | exception Not_found -> acc
            | _ -> names (Str.matched_group 1 s :: acc) (Str.match_end ())
          in
          let acc = names acc 0 in
          let rec incs (seen, acc) i =
            match Str.search_forward inc s i with
            | exception Not_found -> (seen, acc)
            | _ ->
                let f = Str.matched_group 1 s and next = Str.match_end () in
                incs (fields seen acc f) next
          in
          incs (form :: seen, acc) 0
  in
  List.sort_uniq compare (snd (fields [] [] form))

(* Jobs: a plan run in the background by a process of its own (gwsetup
   -job <dir>), so that a long operation (gwc on a large base) neither
   times the browser out nor blocks gwsetup. Everything about a job is in
   its directory, since on Windows each request is served by a new
   process:
   - job: the description below (Marshal);
   - log: what the steps and their tools print;
   - pid: the pid of the runner;
   - step: "<index> <start time> <pid of the current tool or 0>";
   - done: "<exit code> <index of the failed step or -1> <duration>". *)
module Job = struct
  type t = {
    comm : string;  (** the gwsetup operation *)
    env : (string * string) list;  (** its request, for the result page *)
    kind : string;  (** the kind of its result page *)
    bases : string list;  (** the bases it reads or writes *)
    plan : plan;
    rescue : (int option * plan) list;
        (** run when a step fails: [Some i] when step i fails, [None] when any
            step fails, in this order *)
    win_out : string option;
        (** on Windows the exit code of the tools is not reliable: the last tool
            succeeded when this path exists *)
  }

  type state =
    | Running of { step : int; started : float; tool : int }
    | Done of { code : int; failed : int option; secs : float }

  let file dir name = Filename.concat dir name
  let log dir = file dir "log"

  let write_file path s =
    let tmp = path ^ ".tmp" in
    Out_channel.with_open_bin tmp (fun oc -> output_string oc s);
    Sys.rename tmp path

  let read_file path =
    try Some (In_channel.with_open_bin path In_channel.input_all)
    with Sys_error _ -> None

  let header () =
    let exe = Sys.executable_name in
    let st = try Some (Unix.stat exe) with Unix.Unix_error _ -> None in
    Printf.sprintf "gwsetup-job 1 %s %.0f %d\n"
      (Digest.to_hex (Digest.string exe))
      (match st with Some st -> st.Unix.st_mtime | None -> 0.)
      (match st with Some st -> st.Unix.st_size | None -> 0)

  let valid_id id =
    id <> ""
    && String.for_all
         (function
           | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_' -> true
           | _ -> false)
         id

  let create ~root job =
    mkdir_p root;
    let tm = Unix.localtime (Unix.time ()) in
    let stamp =
      Printf.sprintf "%04d%02d%02d-%02d%02d%02d" (tm.tm_year + 1900)
        (tm.tm_mon + 1) tm.tm_mday tm.tm_hour tm.tm_min tm.tm_sec
    in
    let rec make n =
      let id = Printf.sprintf "%s-%s-%d" stamp job.comm n in
      let dir = file root id in
      match Unix.mkdir dir 0o755 with
      | () -> (id, dir)
      | exception Unix.Unix_error (Unix.EEXIST, _, _) -> make (n + 1)
    in
    let id, dir = make 1 in
    let log = log dir in
    let to_log =
      List.map (function
        | Run r -> Run { r with cmd = Command.with_output log r.cmd }
        | step -> step)
    in
    let job =
      {
        job with
        plan = to_log job.plan;
        rescue = List.map (fun (on, p) -> (on, to_log p)) job.rescue;
      }
    in
    Out_channel.with_open_bin (file dir "job") (fun oc ->
        output_string oc (header ());
        Marshal.to_channel oc (job : t) []);
    write_file log "";
    (id, dir)

  (* a job is read only by the gwsetup that wrote it: Marshal does not check
     types, and a job of another build could crash gwsetup *)
  let load dir : t option =
    try
      In_channel.with_open_bin (file dir "job") (fun ic ->
          let h = header () in
          if really_input_string ic (String.length h) = h then
            Some (Marshal.from_channel ic)
          else None)
    with Sys_error _ | End_of_file | Failure _ -> None

  let alive pid =
    (* without a signal 0 on Windows, a runner is taken as alive *)
    (not Sys.unix)
    ||
      try
        Unix.kill pid 0;
        true
      with Unix.Unix_error _ -> false

  let state dir =
    let ints s =
      List.filter_map float_of_string_opt (String.split_on_char ' ' s)
    in
    match read_file (file dir "done") with
    | Some s -> (
        match ints (String.trim s) with
        | [ code; failed; secs ] ->
            let failed =
              if failed < 0. then None else Some (int_of_float failed)
            in
            Done { code = int_of_float code; failed; secs }
        | _ -> Done { code = 2; failed = None; secs = 0. })
    | None -> (
        let started =
          try (Unix.stat (file dir "job")).Unix.st_mtime
          with Unix.Unix_error _ -> 0.
        in
        let step, started, tool =
          let step = read_file (file dir "step") in
          match Option.map (fun s -> ints (String.trim s)) step with
          | Some [ i; t; p ] -> (int_of_float i, t, int_of_float p)
          | _ -> (0, started, 0)
        in
        let pid =
          Option.bind
            (read_file (file dir "pid"))
            (fun s -> int_of_string_opt (String.trim s))
        in
        match pid with
        | Some pid when not (alive pid) ->
            (* the runner died without writing done *)
            Done
              {
                code = 2;
                failed = Some step;
                secs = Unix.gettimeofday () -. started;
              }
        | _ -> Running { step; started; tool })

  (* the rescue plans of [job] for a failure at step [i] *)
  let rescue job i =
    List.iter
      (fun (on, plan) ->
        if on = None || on = Some i then ignore (execute ~append:true plan))
      job.rescue

  (* the progress of the current tool: its step, done, total *)
  let progress dir =
    match read_file (file dir "progress") with
    | None -> None
    | Some s -> (
        match String.split_on_char '\t' (String.trim s) with
        | [ label; d; t ] -> (
            match (int_of_string_opt d, int_of_string_opt t) with
            | Some d, Some t -> Some (label, d, t)
            | _ -> None)
        | _ -> None)

  let finish dir ~code ~failed ~secs =
    write_file (file dir "done")
      (Printf.sprintf "%d %d %.1f\n" code
         (Option.value ~default:(-1) failed)
         secs)

  (* stop the runner and its current tool; the job then ends with the exit
     code of SIGTERM *)
  let stop dir =
    match state dir with
    | Done _ -> ()
    | Running { step; started; tool } ->
        let kill pid =
          (* a negative pid is a process group *)
          if pid <> 0 then
            try Unix.kill pid Sys.sigterm with Unix.Unix_error _ -> ()
        in
        let runner =
          Option.bind
            (read_file (file dir "pid"))
            (fun s -> int_of_string_opt (String.trim s))
        in
        (match runner with
        | Some pid when Sys.unix ->
            (* the runner leads its own process group (see [detach]): stop
               it with all the processes it started *)
            kill (-pid)
        | Some pid -> kill pid
        | None -> ());
        kill tool;
        (* what the runner would have done after a failure of this step:
           give the processes a moment to end first *)
        Unix.sleepf 0.5;
        Option.iter (fun job -> rescue job step) (load dir);
        finish dir ~code:143 ~failed:(Some step)
          ~secs:(Unix.gettimeofday () -. started)

  let code_of_status = function
    | Unix.WEXITED c -> c
    | Unix.WSIGNALED s | Unix.WSTOPPED s -> 128 + abs s

  (* the runner: gwsetup -job <dir> *)
  let run dir =
    match load dir with
    | None -> exit 2
    | Some job ->
        write_file (file dir "pid") (string_of_int (Unix.getpid ()));
        let t0 = Unix.gettimeofday () in
        let last_run =
          List.fold_left
            (fun (i, last) step ->
              (i + 1, match step with Run _ -> i | _ -> last))
            (0, -1) job.plan
          |> snd
        in
        (* the tools write their progress there, see ProgrBar.report *)
        Unix.putenv "GW_PROGRESS" (file dir "progress");
        let current = ref 0 in
        let on_step i pid =
          (if pid = None then
             try Sys.remove (file dir "progress") with Sys_error _ -> ());
          current := i;
          write_file (file dir "step")
            (Printf.sprintf "%d %.3f %d\n" i t0 (Option.value ~default:0 pid))
        in
        let check st =
          match job.win_out with
          | Some out when (not Sys.unix) && !current = last_run ->
              Unix.WEXITED (if Sys.file_exists out then 0 else 2)
          | _ -> st
        in
        let st, rest = execute ~check ~append:true ~on_step job.plan in
        let failed =
          if Command.is_failure st then
            Some (List.length job.plan - List.length rest - 1)
          else None
        in
        Option.iter (rescue job) failed;
        finish dir ~code:(code_of_status st) ~failed
          ~secs:(Unix.gettimeofday () -. t0)

  (* launch the runner [exe] on [dir], detached from gwsetup *)
  let launch ~exe dir =
    let fd =
      Unix.openfile (log dir)
        [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_APPEND ]
        0o644
    in
    let close fd () = try Unix.close fd with Unix.Unix_error _ -> () in
    Fun.protect ~finally:(close fd) @@ fun () ->
    let null = Unix.openfile Filename.null [ Unix.O_RDONLY ] 0 in
    Fun.protect ~finally:(close null) @@ fun () ->
    let pid = Unix.create_process exe [| exe; "-job"; dir |] null fd fd in
    (* on Unix the runner forks and its first process exits at once (see
       [detach]): wait for it so that no zombie is left *)
    if Sys.unix then ignore (Unix.waitpid [] pid)

  (* in the runner, on Unix: continue in a child of a new session, out of
     the reach of gwsetup's process group *)
  let detach () =
    if Sys.unix then
      match Unix.fork () with 0 -> ignore (Unix.setsid ()) | _ -> exit 0

  (* the jobs of [root], newest first *)
  let list root =
    match Sys.readdir root with
    | exception Sys_error _ -> []
    | ids ->
        Array.to_list ids
        |> List.filter (fun id ->
            valid_id id && Sys.is_directory (Filename.concat root id))
        |> List.sort (fun a b -> compare b a)
        |> List.filter_map (fun id ->
            let dir = Filename.concat root id in
            Option.map (fun job -> (id, job, state dir)) (load dir))

  (* keep the last [keep] jobs that ended *)
  let prune ?(keep = 50) root =
    list root
    |> List.filter (fun (_, _, st) ->
        match st with Done _ -> true | _ -> false)
    |> List.iteri (fun i (id, _, _) ->
        if i >= keep then
          try Mutil.rm_rf (Filename.concat root id) with Sys_error _ -> ())
end
