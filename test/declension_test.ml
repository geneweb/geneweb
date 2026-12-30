open Alcotest
open Geneweb

let conf lang entries =
  Config.{ empty with lang; lexicon = Hashtbl.of_seq (List.to_seq entries) }

let czech =
  conf "cs"
    [
      ("add", "přidat :a:");
      ("with", "s :i:");
      ("family/families", "rodina:a:-u/rodiny");
      ("on %s's side", "ze strany :g:%s");
      ("%1 of %2", "%1 :g:%2");
      ("%1 and %2", ":i:%1 a :g:%2");
      ("marriage between %s and %s", "manželství mezi :a:%s a :g:%s");
      ("%d rows of %s", "%d :g:%s");
    ]

let english =
  conf "en"
    [
      ("add", "add");
      ("family/families", "family/families");
      ("on %s's side", "on %s's side");
      ("married%t to", "married%t to");
    ]

let german =
  conf "de"
    [
      ("cousin", "ein:d:+em %sCousin/eine:d:+r Cousine");
      ("delete", "löschen +before");
      ("image/images", "Bild/Bilder");
    ]

let french = conf "fr" [ (":", " :") ]
let vladana = "Vladana:a:-u:g:-y:d:-ě:i:-ou:l:+ě"

let test_decline () =
  List.iter
    (fun (case, name, expected) ->
      (check string)
        (Printf.sprintf "%c, %s" case name)
        expected
        (Translate.eval (Mutil.decline case name)))
    [
      ('a', vladana, "Vladanu");
      ('g', vladana, "Vladany");
      ('d', vladana, "Vladaně");
      ('i', vladana, "Vladanou");
      ('l', vladana, "Vladanaě");
      ('n', vladana, "Vladana");
      ('x', vladana, "Vladana");
      ('i', "Jan:i:+em:g:+a", "Janem");
      ('g', "Novák:g:-ka", "Nováka");
      ('g', "Lukáš:g:--še", "Lukáše");
      ('g', "Jan:g:Jana Novák:g:Nováka", "Jana Nováka");
      ('g', "Marie", "Marie");
      ('g', "", "");
      (* forms given in full, by a suffix and by a removal in the same name *)
      ('a', "Henri:a:Aaaa:i:+em:g:-a", "Aaaa");
      ('i', "Henri:a:Aaaa:i:+em:g:-a", "Henriem");
      ('g', "Henri:a:Aaaa:i:+em:g:-a", "Henra");
    ]

let test_transl_decline () =
  List.iter
    (fun (conf, key, s, expected) ->
      (check string) (key ^ ", " ^ s) expected (Util.transl_decline conf key s))
    [
      (czech, "add", vladana, "přidat Vladanu");
      (czech, "add", "Marie", "přidat Marie");
      (czech, "add", "", "přidat");
      (czech, "with", "Marie:i:-í", "s Marií");
      (english, "add", vladana, "add Vladana");
      (german, "delete", "Bild", "Bild löschen");
      (german, "delete", "", "löschen");
    ];
  (* without an object, the entry has no mark *)
  (check string) "German" "löschen" (Util.transl german "delete");
  (check string) "Czech" "přidat" (Util.transl czech "add");
  (check string) "a colon alone" " :" (Util.transl french ":");
  (check string) "a of b" "syn Vladany"
    (Translate.eval (Util.transl_a_of_b czech "syn" vladana "Vladana"));
  (check string) "two cases" "Janem a Petra"
    (Translate.eval
       (Util.transl_args czech "%1 and %2"
          [ ("Jan:i:+em:g:+a", "Jan"); ("Petr:i:+em:g:+a", "Petr") ]))

(* the [...] of the templates *)
let test_lexicon () =
  List.iter
    (fun (conf, s, n, expected) ->
      (check string) s expected (Templ.eval_transl conf true s n))
    [
      (czech, "family/families", "0", "Rodina");
      (czech, "family/families", "1", "Rodiny");
      (czech, "add::family/families", "0", "Přidat rodinu");
      (czech, "add::family/families", "1", "Přidat rodiny");
      (czech, "on %s's side:::Jan:g:+a:i:+em", "", "Ze strany Jana");
      (czech, "on %s's side:::Jan", "", "Ze strany Jan");
      ( czech,
        "marriage between %s and %s:::Vladana:a:-u:g:-y:Lukáš:g:--še",
        "",
        "Manželství mezi Vladanu a Lukáše" );
      (czech, "%d rows of %s:::12:Jan:g:Jana", "", "12 Jana");
      (english, "add::family/families", "0", "Add family");
      (english, "on %s's side:::Jan:g:+a", "", "On Jan's side");
      (english, "on %s's side:::Foo: bar", "", "On Foo: bar's side");
      (english, "married%t to:::", "", "Married to");
      (english, "married%t to::: in 1900", "", "Married in 1900 to");
      (german, "cousin:::Groß", "0", "Ein GroßCousin");
      (german, "cousin", "1", "Eine Cousine");
      (german, "delete", "", "Löschen");
      (german, "delete", "0", "Löschen");
      (german, "delete::", "", "Löschen");
      (german, "delete::image/images", "1", "Bilder löschen");
      (czech, "add", "", "Přidat");
    ]

let test_strip () =
  List.iter
    (fun (s, expected) -> (check string) s expected (Name.strip_declension s))
    [
      ("Jan", "Jan");
      ("Jan:g:Jana", "Jan");
      (vladana, "Vladana");
      ("Jan:g:Jana Karel:g:Karla", "Jan Karel");
      ("Jan:g:Jana Novák", "Jan Novák");
      ("<b>Jan:g:Jana</b>", "<b>Jan</b>");
      (* other cases than those of the Slavic languages *)
      ("sunnuntai:e:+na", "sunnuntai");
      ("Foo: bar", "Foo: bar");
      ("Foo:Bar", "Foo:Bar");
      ("s:21", "s:21");
      (":", ":");
      ("Jan:g:", "Jan:g:");
      ("", "");
    ];
  (check string) "key" "jan karel" (Name.lower "Jan:g:Jana Karel:g:Karla");
  (check string) "key, other colon" "foo bar" (Name.lower "Foo:Bar")

let test_forbidden_char () =
  List.iter
    (fun (s, expected) ->
      (check string) s expected (Name.purge s);
      (check bool) s (s <> expected) (Name.contains_forbidden_char s))
    [
      ("Jan Novák", "Jan Novák");
      ("Jan:g:Jana", "Jan:g:Jana");
      (vladana, vladana);
      ("Jan:g:Jana@", "Jan:g:Jana");
      ("Foo:Bar", "FooBar");
      ("Jan:g", "Jang");
      ("Jan:g: Jana", "Jang Jana");
    ]

let v =
  [
    ( "declension",
      [
        test_case "decline" `Quick test_decline;
        test_case "transl_decline" `Quick test_transl_decline;
        test_case "lexicon of the templates" `Quick test_lexicon;
        test_case "names without declensions" `Quick test_strip;
        test_case "colons allowed in a name" `Quick test_forbidden_char;
      ] );
  ]
