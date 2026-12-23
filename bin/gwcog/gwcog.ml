module C = Cmdliner

let write fname s =
  if fname = "-" then (
    set_binary_mode_out stdout true;
    print_string s)
  else
    Out_channel.with_open_bin fname (fun oc -> Out_channel.output_string oc s)

let run dir output =
  match Cog.read dir with
  | cog ->
      write output (Cog.to_string cog);
      Printf.eprintf "COG %s: %d names of communes, %d in force\n" cog.Cog.year
        (List.length cog.Cog.communes)
        (List.length (List.filter (fun c -> c.Cog.until = "") cog.Cog.communes));
      0
  | exception (Failure msg | Sys_error msg) ->
      Printf.eprintf "gwcog: %s\n" msg;
      1

let () =
  let dir =
    let doc =
      "The directory of the CSV files of INSEE, extracted from \
       cog_ensemble_<year>_csv.zip, and of the postcodes of La Poste, \
       019HexaSmal.csv."
    in
    C.Arg.(required & pos 0 (some dir) None & info [] ~docv:"DIR" ~doc)
  in
  let output =
    let doc = "Write the table to $(docv), $(b,-) for the standard output." in
    C.Arg.(value & opt string "-" & info [ "o" ] ~docv:"FILE" ~doc)
  in
  let doc =
    "Write the reference table of the communes of France from the Code \
     officiel géographique."
  in
  C.Cmd.make (C.Cmd.info "gwcog" ~doc) C.Term.(const run $ dir $ output)
  |> C.Cmd.eval' |> exit
