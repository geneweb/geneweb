open Geneweb
open Config
module Driver = Geneweb_db.Driver
module Iper = Driver.Iper
module Ifam = Driver.Ifam
module Gutil = Geneweb_db.Gutil
module Registration = Geneweb_register.Registration
module Code = Geneweb_http.Code
module Server = Geneweb_http.Server
module Connection = Geneweb_http.Connection

let w_lock =
  Gwd_lib.Request.w_lock ~onerror:(fun _conn conf _ -> Update.error_locked conf)

let w_base =
  Gwd_lib.Request.w_base ~none:(fun conf ->
      Hutil.incorrect_request conf;
      true)

let getenv var env = List.assoc var env |> Mutil.decode
let getenv_opt var env = List.assoc_opt var env |> Option.map Mutil.decode

let export conn conf base =
  assert conf.wizard;
  match
    match getenv_opt "output" conf.env with
    | Some "GED" -> Some `ged
    | Some "GW" -> Some `gw
    | _ -> None
  with
  | None -> false
  | Some output ->
      Mutil.verbose := false;
      let find_iper i =
        getenv ("i" ^ string_of_int i) conf.env |> Driver.Iper.of_string
      in
      let find_npoc i =
        let n = getenv ("n" ^ string_of_int i) conf.env in
        let p = getenv ("p" ^ string_of_int i) conf.env in
        let oc =
          match getenv_opt ("oc" ^ string_of_int i) conf.env with
          | None -> 0
          | Some i -> int_of_string i
        in
        match Geneweb_db.Driver.person_of_key base p n oc with
        | None -> raise Not_found
        | Some i -> i
      in
      let find_p i = try find_iper i with Not_found -> find_npoc i in
      let rec loop acc cnt =
        try loop (Iper.Set.add (find_p cnt) acc) (cnt + 1)
        with Not_found -> acc
      in
      let ini = loop Iper.Set.empty 1 in
      let fname =
        Driver.bname base ^ match output with `ged -> ".ged" | `gw -> ".gw"
      in
      let ipers =
        if getenv_opt "spouses" conf.env = Some "on" then
          Iper.Set.fold
            (fun iper acc ->
              Array.fold_left
                (fun acc ifam ->
                  Iper.Set.add (Gutil.spouse iper @@ Driver.foi base ifam) acc)
                acc
                (Driver.get_family (Driver.poi base iper)))
            ini ini
        else ini
      in
      let ipers =
        if getenv_opt "parents" conf.env = Some "on" then
          Iper.Set.fold
            (fun iper acc ->
              match Driver.get_parents (Driver.poi base iper) with
              | None -> acc
              | Some ifam ->
                  let fam = Driver.foi base ifam in
                  Iper.Set.add (Driver.get_father fam)
                    (Iper.Set.add (Driver.get_mother fam) acc))
            ini ipers
        else ipers
      in
      let ipers =
        if getenv_opt "children" conf.env = Some "on" then
          Iper.Set.fold
            (fun iper acc ->
              Array.fold_left
                (fun acc ifam ->
                  Array.fold_left
                    (fun acc iper -> Iper.Set.add iper acc)
                    acc
                    (Driver.get_children @@ Driver.foi base ifam))
                acc
                (Driver.get_family (Driver.poi base iper)))
            ini ipers
        else ipers
      in
      let ifams =
        Iper.Set.fold
          (fun iper acc ->
            Array.fold_left
              (fun acc ifam ->
                if
                  Ifam.Set.mem ifam acc
                  || not
                       (Iper.Set.mem
                          (Gutil.spouse iper @@ Driver.foi base ifam)
                          ipers)
                then acc
                else Ifam.Set.add ifam acc)
              acc
              (Driver.get_family (Driver.poi base iper)))
          ipers Ifam.Set.empty
      in
      let no_notes =
        match getenv_opt "notes" conf.env with
        | None -> `none
        | Some "nn" -> `nn
        | Some "nnn" -> `nnn
        | Some _ -> `none
      in
      let source = getenv_opt "source" conf.env in
      let isolated = getenv_opt "isolated" conf.env <> Some "off" in
      let close_connection () = Connection.close conn in
      let opts =
        {
          Gwexport.default_opts with
          oc = (fname, Output.print_sstring conf, close_connection);
          no_notes;
          no_picture = getenv_opt "pictures" conf.env = Some "off";
          source;
        }
      in
      let select =
        ((fun i -> Iper.Set.mem i ipers), fun i -> Ifam.Set.mem i ifams)
      in
      Connection.http conn Code.OK;
      Connection.header conn "Content-type: text/plain";
      Connection.header conn
        (Printf.sprintf "Content-disposition: attachment; filename=\"%s\"" fname);
      (match output with
      | `ged -> Gwb2gedLib.gwb2ged base false opts select
      | `gw ->
          GwuLib.prepare_free_occ ~select:(fst select) base;
          Output.print_sstring conf "encoding: utf-8\n";
          Output.print_sstring conf (GwuLib.gwplus_header false);
          GwuLib.gwu opts isolated base "" "" (Hashtbl.create 0) select);
      Connection.wflush conn;
      true

let () =
  Registration.register ~name:"export" []
    [ ("EXPORT", w_lock @@ w_base @@ export) ]
