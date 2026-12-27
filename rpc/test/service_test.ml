(* The requests that a client may send by mistake, or to harm the server, get an
   error or an empty answer: an exception would leave the client waiting. *)

module Service = Geneweb_rpc.Service
module Index = Geneweb_search.Index.Default

let srv =
  [
    ("jean", "Jean");
    ("jean", "Jean Paul");
    ("paul", "Jean Paul");
    ("jeanne", "Jeanne");
  ]
  |> List.to_seq |> Index.of_seq
  |> fun index -> Service.Search.make ~fuel:50 [ ("fnames", index) ]

let call meth params =
  match Service.find meth srv with
  | None -> None
  | Some (Service.Binding (desc, f)) -> (
      match Lwt.state (Service.Desc.eval desc f params) with
      | Lwt.Return answer -> Result.to_option answer
      | Lwt.Fail exn -> raise exn
      | Lwt.Sleep -> assert false)

let lookup index s size = call "lookup" [ index; s; size ]
let fnames = `String "fnames"
let jean = `String "jean"

let () =
  assert (
    lookup fnames jean (`Int 10)
    = Some (`List [ `String "Jean"; `String "Jean Paul"; `String "Jeanne" ]));
  assert (lookup (`String "unknown") jean (`Int 10) = Some (`List []));
  assert (lookup fnames jean (`Int (-1)) = Some (`List []));
  assert (lookup fnames jean (`String "10") = None);
  assert (lookup fnames (`List []) (`Int 10) = None);
  assert (call "lookup" [ fnames; jean ] = None);
  assert (call "info" [ `Null ] = None)
