open Geneweb.NotesLinks

let f s =
  let len = String.length s in
  let rec loop acc i =
    if i = len then List.rev acc
    else
      match misc_notes_link s i with
      | ( WLpage (j, _, _, _, _)
        | WLperson (j, _, _, _, _)
        | WLwizard (j, _, _)
        | WLimage (j, _, _, _) ) as x ->
          loop (x :: acc) j
      | WLnone (j, _text) as wn -> loop (wn :: acc) j
  in
  loop [] 0

let expect_failure name speed f =
  Alcotest.test_case name speed (fun () ->
      try
        f ();
        Alcotest.fail "Expected failure"
      with _ -> ())

let l =
  [
    ([ WLpage (13, ([], "aaa"), "aaa", "", "bbb") ], "[[[aaa/bbb]]]");
    ([ WLpage (17, ([], "aaa"), "aaa", "b_2", "ccc") ], "[[[aaa#b_2/ccc]]]");
    ( [
        WLpage (31, ([ "Sources" ], "Index"), "Sources:Index", "a_2", "sources");
      ],
      "[[[Sources:Index#a_2/sources]]]" );
    ( [ WLperson (11, ("ccc", "ddd", 0), Short ("ccc", "ddd"), None, None) ],
      "[[ccc/ddd]]" );
    ( [ WLperson (13, ("ccc", "ddd", 1), Short ("ccc", "ddd"), None, None) ],
      "[[ccc/ddd/1]]" );
    ( [ WLperson (17, ("ccc", "ddd", 0), Explicit "Texte", None, None) ],
      "[[ccc/ddd/Texte]]" );
    ( [ WLperson (21, ("ccc", "ddd", 1), Explicit "Ccc Ddd", None, None) ],
      "[[ccc/ddd/1/Ccc Ddd]]" );
    ( [ WLperson (18, ("ccc", "ddd", 0), Explicit "1856", None, None) ],
      "[[ccc/ddd/0/1856]]" );
    ( [
        WLperson (25, ("ccc", "ddd", 0), Explicit "Texte", Some "Texte 2", None);
      ],
      "[[ccc/ddd/Texte;Texte 2]]" );
    ( [ WLperson (13, ("ccc", "ddd", 0), Short ("ccc", "ddd"), None, Some 1) ],
      "[[ccc/ddd]]#1" );
    ( [ WLperson (14, ("ccc", "ddd", 0), Short ("ccc", "ddd"), None, Some 42) ],
      "[[ccc/ddd]]#42" );
    ( [
        WLperson
          (17, ("ccc", "ddd", 0), Short ("ccc", "ddd"), Some "txt", Some 5);
      ],
      "[[ccc/ddd;txt]]#5" );
    ([ WLnone (6, "[[[]]]") ], "[[[]]]");
    ([ WLnone (4, "[[]]") ], "[[]]");
    ([ WLnone (12, "[[s:21/abc]]") ], "[[s:21/abc]]");
    ( [
        WLperson
          (20, ("jan", "novak", 0), Short ("Jan:g:Jana", "Novak"), None, None);
      ],
      "[[Jan:g:Jana/Novak]]" );
    ([ WLnone (3, "[[w") ], "[[w");
    ( [ WLpage (34, ([], "d_azincourt"), "d_azincourt", "", "d&#039;Azincourt") ],
      "[[[d_azincourt/d&#039;Azincourt]]]" );
    ( [
        WLnone (1, "[");
        WLperson (12, ("aaa", "bbb", 0), Short ("aaa", "bbb"), None, None);
        WLnone (14, ", ");
        WLperson (33, ("ccc", "ddd", 0), Explicit "Ccc Ddd", None, None);
        WLnone (58, ", http://site.com/eee#fff");
      ],
      "[[[aaa/bbb]], [[ccc/ddd/Ccc Ddd]], http://site.com/eee#fff" );
    ( [
        WLnone (1, "[");
        WLperson (12, ("aaa", "bbb", 0), Short ("aaa", "bbb"), None, None);
        WLnone (17, "?] x ");
        WLperson (28, ("ccc", "ddd", 0), Short ("ccc", "ddd"), None, None);
        WLnone (29, "]");
      ],
      "[[[aaa/bbb]]?] x [[ccc/ddd]]]" );
    ([ WLnone (1, "["); WLnone (7, "[[aaa/") ], "[[[aaa/");
    ([ WLnone (1, "["); WLnone (4, "[[w") ], "[[[w");
    ([ WLwizard (8, "hg", "") ], "[[w:hg]]");
    ([ WLwizard (14, "hg", "henri") ], "[[w:hg/henri]]");
    ( [ WLnone (1, "["); WLnone (2, "["); WLwizard (16, "hg", "henri") ],
      "[[[[w:hg/henri]]" );
    ([ WLimage (19, ([], "photo.jpg"), "", None) ], "[[image:photo.jpg]]");
    ( [ WLimage (24, ([ "albums" ], "pic.jpg"), "", None) ],
      "[[image:albums:pic.jpg]]" );
    ( [ WLimage (28, ([], "photo.jpg"), "my photo", None) ],
      "[[image:photo.jpg/my photo]]" );
    ( [ WLimage (34, ([], "photo.jpg"), "my photo", Some "200px") ],
      "[[image:photo.jpg/my photo/200px]]" );
    ( [ WLimage (29, ([], "photo.jpg"), "my photo", None) ],
      "[[image:photo.jpg/my photo/]]" );
    ([ WLnone (22, "[[image:bad path.jpg]]") ], "[[image:bad path.jpg]]");
    ( [ WLimage (21, ([ "a"; "b" ], "c.jpg"), "t", None) ],
      "[[image:a:b:c.jpg/t]]" );
  ]

let pp_token ppf tk =
  match tk with
  | WLpage (pos, (p, fname), full, anchor, text) ->
      Fmt.pf ppf "WLpage (%d, ([%s], %s), %s, %s, %s)" pos
        (String.concat "; " p) fname full anchor text
  | WLperson (pos, (fn, sn, oc), name, text, fam_marker) ->
      Fmt.pf ppf "WLperson (%d, (%s, %s, %d), %s, %a, %a)" pos fn sn oc
        (match name with
        | Short (f, s) -> Printf.sprintf "Short (%s, %s)" f s
        | Explicit t -> "Explicit " ^ t)
        Fmt.(option ~none:(any "None") string)
        text
        Fmt.(option ~none:(any "None") int)
        fam_marker
  | WLwizard (pos, wiz, name) -> Fmt.pf ppf "WLwizard (%d, %s, %s)" pos wiz name
  | WLimage (pos, (p, fname), alt, width) ->
      Fmt.pf ppf "WLimage (%d, ([%s], %s), %s, %a)" pos (String.concat "; " p)
        fname alt
        Fmt.(option ~none:(any "None") string)
        width
  | WLnone (pos, s) -> Fmt.pf ppf "WLnone (%d, %s)" pos s

let eq_token = ( = )
let token_t = Alcotest.testable pp_token eq_token

let tests s (expected, input) () =
  Alcotest.(check (list token_t)) s expected (f input)

let test_cases =
  List.mapi
    (fun i (exp, inp) ->
      Alcotest.test_case
        (Printf.sprintf "case %d: %s" i inp)
        `Quick
        (tests inp (exp, inp)))
    l

let restricted =
  [
    ("no block", (true, true), "a\nb", "a\nb");
    ("wizard kept", (true, false), "a\n<wizard>\nb\n</wizard>\nc", "a\nb\nc");
    ("wizard hidden", (false, true), "a\n<wizard>\nb\n</wizard>\nc", "a\nc");
    ("friend kept", (false, true), "a\n <Friend> \nb\n</friend>\nc", "a\nb\nc");
    ("friend hidden", (false, false), "a\n<friend>\nb\n</friend>\nc", "a\nc");
    ( "nested",
      (false, true),
      "<friend>\na\n<wizard>\nb\n</wizard>\nc\n</friend>",
      "a\nc" );
    ("unclosed", (false, false), "a\n<wizard>\nb\nc", "a");
    ( "inline tag left",
      (false, false),
      "a <wizard>b</wizard>",
      "a <wizard>b</wizard>" );
  ]

let restricted_cases =
  List.map
    (fun (name, (wizard, friend), input, expected) ->
      Alcotest.test_case name `Quick (fun () ->
          let got = Geneweb.Wiki.strip_restricted ~wizard ~friend input in
          Alcotest.(check string) name expected got))
    restricted

let v = [ ("wiki", test_cases); ("wiki-restricted", restricted_cases) ]
