module Loc = Geneweb_templ.Loc

type t = {
  file : string;
  line : int;
  message : string;
  detail : string;
  count : int;
}

type occurrences = {
  at : Loc.t;
  first_detail : string;
  set_var : string option;
  mutable number : int;
}

(* The lines are looked for in the templates by [all] only: an error met in a
   loop costs no more than its count. *)
let table : (Loc.t * string, occurrences) Hashtbl.t = Hashtbl.create 17
let order = ref []

let reset () =
  Hashtbl.reset table;
  order := []

let record ?(loc = Loc.dummy) ?(detail = "") ?set_var message =
  let key = (loc, message) in
  match Hashtbl.find_opt table key with
  | Some o -> o.number <- o.number + 1
  | None ->
      let o = { at = loc; first_detail = detail; set_var; number = 1 } in
      Hashtbl.add table key o;
      order := (message, o) :: !order

let add ?loc ?detail message = record ?loc ?detail message

let add_unbound ?(argument = false) loc sl =
  let name = String.concat "." sl in
  let set_var = if argument then Some ("%" ^ name ^ "?") else None in
  record ~loc ?set_var ("unbound variable: " ^ name)

let all () =
  List.rev !order
  |> List.filter (fun (_, o) ->
      match o.set_var with
      | Some name -> not (List.mem name !GWPARAM.set_vars)
      | None -> true)
  |> List.map (fun (message, o) ->
      let file, line = Option.value ~default:("", 0) (Loc.file_line o.at) in
      { file; line; message; detail = o.first_detail; count = o.number })
