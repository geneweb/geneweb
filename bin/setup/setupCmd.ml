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
  val pp : Format.formatter -> t -> unit

  val run : append:bool -> t -> Unix.process_status
  (** [append:false] truncates the output file first *)

  val is_failure : Unix.process_status -> bool
end = struct
  type t = { path : string; args : string list; output : string }

  let close_noerr fd = try Unix.close fd with Unix.Unix_error _ -> ()

  let is_failure status =
    match status with
    | Unix.WEXITED 0 -> false
    | Unix.WEXITED _ | Unix.WSIGNALED _ | Unix.WSTOPPED _ -> true

  let run ~append { path; args; output } =
    let mode = if append then Unix.O_APPEND else Unix.O_TRUNC in
    let fd = Unix.openfile output [ O_WRONLY; O_CREAT; mode ] 0o644 in
    Fun.protect ~finally:(fun () -> close_noerr fd) @@ fun () ->
    let argv = Array.of_list (path :: args) in
    let pid = Unix.create_process path argv Unix.stdin fd fd in
    let (_ : int), status = Unix.waitpid [] pid in
    status

  let pp ppf { path; args; output } =
    let pp_sep ppf () = Format.fprintf ppf " " in
    Format.fprintf ppf "%s %a >%s 2>&1" (quote path)
      (Format.pp_print_list ~pp_sep (fun ppf s ->
           Format.pp_print_string ppf (quote s)))
      args (quote output)

  let path t = t.path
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
let run_step ~check ~append step =
  Format.eprintf "$ %a@." pp_step step;
  let fail msg =
    Format.eprintf "gwsetup: %s@." msg;
    Unix.WEXITED 2
  in
  match step with
  | Run { cmd; ok } -> (
      match check (Command.run ~append cmd) with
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
let execute ?(check = Fun.id) ?(append = false) plan =
  let rec loop append = function
    | [] -> (Unix.WEXITED 0, [])
    | step :: rest ->
        let st = run_step ~check ~append step in
        let append = append || match step with Run _ -> true | _ -> false in
        if Command.is_failure st then (st, rest) else loop append rest
  in
  loop append plan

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
