open Geneweb
module Database = Geneweb_db.Database
module Driver = Geneweb_db.Driver

(* A fake base directory with only the files NotesCorpus looks at: "base_id"
   (fingerprint, or "base" without it) and "synchro_patches". *)
let with_fake_base f =
  (* Filename.temp_dir needs OCaml 5.1 *)
  let dir = Filename.temp_file "notes_corpus_test" "" in
  Sys.remove dir;
  Sys.mkdir dir 0o755;
  let old = Secure.bases_dir () in
  Secure.set_bases_dir dir;
  let gwb = Filename.concat dir "fake.gwb" in
  Sys.mkdir gwb 0o755;
  Fun.protect
    ~finally:(fun () -> Secure.set_bases_dir old)
    (fun () -> f (Filename.concat gwb))

let write_file path s =
  Out_channel.with_open_bin path (fun oc -> output_string oc s)

let write_synchro path l =
  Out_channel.with_open_bin path (fun oc ->
      output_value oc { Database.synch_list = l })

let entry kind id text = NotesCorpus.{ kind; id; evt = -1; text }

let status_name s =
  match s with
  | NotesCorpus.Missing -> "missing"
  | NotesCorpus.Outdated -> "outdated"
  | NotesCorpus.Available _ -> "available"

let available bname =
  match NotesCorpus.read bname with
  | NotesCorpus.Available h -> h
  | NotesCorpus.Missing | NotesCorpus.Outdated -> Alcotest.fail "not available"

let test_round_trip () =
  with_fake_base @@ fun file ->
  write_file (file "base") "v1";
  Alcotest.(check string)
    "no file" "missing"
    (status_name (NotesCorpus.read "fake"));
  let entries =
    [
      entry NotesCorpus.Person "3" "Le Moulin de l’Église";
      entry NotesCorpus.Family "0" "x";
    ]
  in
  NotesCorpus.write "fake" entries;
  ignore (available "fake");
  let read =
    NotesCorpus.fold_entries "fake"
      (fun kind id text acc ->
        (NotesCorpus.(
           match kind with
           | Person -> "p"
           | Family -> "f"
           | Person_event -> "pe"
           | Family_event -> "fe")
        ^ id ^ ":" ^ text)
        :: acc)
      []
    |> List.rev
  in
  Alcotest.(check (list string))
    "entries, folded"
    [ "p3:le moulin de l'eglise"; "f0:x" ]
    read;
  (* a rewrite that keeps the numbers of the persons (consang) keeps it *)
  write_file (file "base") "version 2";
  Alcotest.(check string)
    "base rewritten" "available"
    (status_name (NotesCorpus.read "fake"));
  (* a base numbered anew (gwc, gwgc) has a new identity: outdated *)
  ignore (Geneweb_db.BaseId.renew (file "") : string);
  Alcotest.(check string)
    "base renumbered" "outdated"
    (status_name (NotesCorpus.read "fake"));
  (* a file of the previous (Marshal) format is outdated, not misread *)
  write_file (file "base") "v1";
  Out_channel.with_open_bin (NotesCorpus.file "fake") (fun oc ->
      Marshal.to_channel oc (1, "old", [||]) []);
  Alcotest.(check string)
    "old format" "outdated"
    (status_name (NotesCorpus.read "fake"))

let test_changes () =
  with_fake_base @@ fun file ->
  write_file (file "base") "v1";
  write_synchro (file "synchro_patches") [ ("100", [ 1 ], [ 0 ]) ];
  NotesCorpus.write "fake" [];
  let corpus = available "fake" in
  let names (ps, fs) =
    ( List.map Driver.Iper.to_string (Driver.Iper.Set.elements ps),
      List.map Driver.Ifam.to_string (Driver.Ifam.Set.elements fs) )
  in
  Alcotest.(check (pair (list string) (list string)))
    "nothing since the build" ([], [])
    (names (NotesCorpus.changes "fake" corpus));
  (* two commits after the build, newest first as gwd writes them *)
  write_synchro (file "synchro_patches")
    [ ("300", [ 7 ], [ 2 ]); ("200", [ 5; 7 ], []); ("100", [ 1 ], [ 0 ]) ];
  Alcotest.(check (pair (list string) (list string)))
    "later commits"
    ([ "5"; "7" ], [ "2" ])
    (names (NotesCorpus.changes "fake" corpus));
  Alcotest.(check string)
    "still available" "available"
    (status_name (NotesCorpus.read "fake"));
  (* fewer commits than at build time: synchro reset, corpus unusable *)
  write_synchro (file "synchro_patches") [];
  Alcotest.(check string)
    "synchro reset" "outdated"
    (status_name (NotesCorpus.read "fake"))

let test_candidate () =
  let cand q = NotesSearch.candidate (NotesSearch.query false q) in
  let f =
    NotesSearch.fold "Jean-Pierre Dupond, baptisé à l’Église de Saint‑Pair"
  in
  Alcotest.(check bool) "folded word" true (cand "eglise" f);
  Alcotest.(check bool) "accented query" true (cand "Église baptisé" f);
  Alcotest.(check bool) "apostrophe" true (cand "l'eglise" f);
  Alcotest.(check bool) "joker pieces" true (cand "jean?pierre dupon?" f);
  Alcotest.(check bool) "stars dropped" true (cand "*pierre*" f);
  Alcotest.(check bool) "missing word" false (cand "moulin" f);
  Alcotest.(check bool)
    "exclusions left to the exact match" true (cand "dupond -eglise" f);
  (* never rejects what matches accepts, whatever the mode *)
  let texts =
    [ "Église Saint-Pierre"; "l’aube"; "Jean Pierre"; "HENRIETTE"; "Dupont" ]
  in
  let queries =
    [ "eglise"; "l'a"; "jean?pierre"; "henri*"; "*ette"; "dupon?" ]
  in
  List.iter
    (fun cs ->
      List.iter
        (fun fw ->
          List.iter
            (fun q ->
              let terms = NotesSearch.query cs q in
              List.iter
                (fun t ->
                  if NotesSearch.matches ~full_word:fw cs terms t then
                    Alcotest.(check bool)
                      (Printf.sprintf "superset %S %S cs=%b fw=%b" q t cs fw)
                      true
                      (NotesSearch.candidate terms (NotesSearch.fold t)))
                texts)
            queries)
        [ false; true ])
    [ false; true ]

let test_matches () =
  let q = NotesSearch.query false "moulin -dupont" in
  Alcotest.(check bool)
    "required" true
    (NotesSearch.matches false q "le moulin");
  Alcotest.(check bool)
    "excluded" false
    (NotesSearch.matches false q "le moulin de Dupont");
  Alcotest.(check bool) "missing" false (NotesSearch.matches false q "rien")

let test_near () =
  let text = "Jean Dupont meunier au moulin de Saint-Pair, puis à Granville" in
  let within n q =
    NotesSearch.within false (NotesSearch.terms false q) n text
  in
  Alcotest.(check bool) "adjacent words" true (within 1 "jean dupont");
  Alcotest.(check bool) "any order" true (within 1 "dupont jean");
  (* Jean 0, Dupont 1, meunier 2, au 3, moulin 4, de 5, Saint 6, Pair 7,
     puis 8, à 9, Granville 10 *)
  Alcotest.(check bool) "3 words apart, n=3" true (within 3 "dupont moulin");
  Alcotest.(check bool) "3 words apart, n=2" false (within 2 "dupont moulin");
  (* window: every pair within n, not a chain of successive pairs *)
  Alcotest.(check bool)
    "window too wide" false
    (within 4 "jean moulin granville");
  Alcotest.(check bool)
    "window wide enough" true
    (within 10 "jean moulin granville");
  Alcotest.(check bool) "one word" true (within 0 "moulin");
  (* the phrase "de saint" starts at word 5, next to moulin *)
  Alcotest.(check bool)
    "phrase counts at its start" true
    (within 1 {|"de saint" moulin|});
  Alcotest.(check bool) "phrase too far" false (within 0 {|"de saint" moulin|});
  Alcotest.(check bool) "word missing" false (within 50 "jean paris");
  Alcotest.(check bool)
    "matches with near" false
    (NotesSearch.matches ~near:2 false
       (NotesSearch.query false "jean granville")
       text);
  Alcotest.(check bool)
    "matches without near" true
    (NotesSearch.matches false (NotesSearch.query false "jean granville") text)

let test_short_words () =
  Alcotest.(check (list string))
    "short words outside phrases" [ "le"; "de" ]
    (NotesSearch.short_words
       (NotesSearch.terms false {|le moulin de "de la Roche" Église|}));
  Alcotest.(check (list string))
    "jokers and stars not counted" [ "d?" ]
    (NotesSearch.short_words (NotesSearch.terms false "d? dupon? *ette"))

let v =
  [
    ( "notes-corpus",
      [
        Alcotest.test_case "round trip and fingerprint" `Quick test_round_trip;
        Alcotest.test_case "synchro changes" `Quick test_changes;
        Alcotest.test_case "matches" `Quick test_matches;
        Alcotest.test_case "folded candidates" `Quick test_candidate;
        Alcotest.test_case "near" `Quick test_near;
        Alcotest.test_case "short words" `Quick test_short_words;
      ] );
  ]
