open Geneweb
open Alcotest

let normalize () =
  (check string) "" "foo-bar, boobar (baz)"
    (Place.normalize "[foo-bar] - boobar (baz)");
  (check string) "" "[foo-bar - boobar (baz)"
    (Place.normalize "[foo-bar - boobar (baz)");
  (check string) "" "[foo-bar] boobar (baz)"
    (Place.normalize "[foo-bar] boobar (baz)");
  ()

let split_suburb () =
  (check (pair string string))
    ""
    ("foo-bar", "boobar (baz)")
    (Place.split_suburb "[foo-bar] - boobar (baz)");
  (check (pair string string))
    "test split suburb emdash - 93"
    ("foo-bar", "boobar (baz)")
    (Place.split_suburb "[foo-bar] – boobar (baz)");
  (check (pair string string))
    "test split suburb endash - 94"
    ("foo-bar", "boobar (baz)")
    (Place.split_suburb "[foo-bar] — boobar (baz)");
  (check (pair string string))
    "" ("", "boobar (baz)")
    (Place.split_suburb "boobar (baz)");
  ()

let only_suburb () =
  (check string) "" "foo-bar" (Place.only_suburb "[foo-bar] - boobar (baz)");
  (check string) "" "" (Place.only_suburb "boobar (baz)");
  ()

let without_suburb () =
  (check string) "" "boobar (baz)"
    (Place.without_suburb "[foo-bar] - boobar (baz)");
  (check string) "" "boobar (baz)" (Place.without_suburb "boobar (baz)");
  ()

let of_input () =
  let t msg expected suburb place =
    (check string) msg expected (Place.of_input ~suburb place)
  in
  t "place alone" "Metz" "" " Metz ";
  t "subplace field" "[paroisse Saint-Eucaire] - Metz"
    " paroisse Saint-Eucaire " "Metz";
  t "pipe" "[paroisse Saint-Eucaire] - Metz" "" "paroisse Saint-Eucaire | Metz";
  t "typed syntax kept" "[paroisse Saint-Eucaire] – Metz" ""
    "[paroisse Saint-Eucaire] – Metz";
  t "subplace field replaces" "[rue du Pont] - Metz" "rue du Pont"
    "[paroisse Saint-Eucaire] – Metz";
  t "subplace field over pipe" "[rue du Pont] - Metz" "rue du Pont"
    "paroisse Saint-Eucaire|Metz";
  t "brackets dropped" "[rue du Pont] - Metz" "[rue du Pont]" "Metz";
  t "subplace alone" "rue du Pont" "rue du Pont" "";
  t "pipe without place" "rue du Pont" "" "rue du Pont|";
  t "pipe without subplace" "Metz" "" "|Metz";
  t "empty" "" "" "";
  ()

let compare_places () =
  (check int) "" 0 (Place.compare_places "boobar (baz)" "boobar (baz)");
  (check int) "" (-1) (Place.compare_places "baz (boobar)" "boobar (baz)");
  (check int) "" (-1)
    (Place.compare_places "baz (boobar)" "[foo-bar] - baz (boobar)");
  (check int) "" (-1)
    (Place.compare_places "[bar-foo] - baz (boobar)" "[foo-bar] - baz (boobar)");
  (check int) "" (-1)
    (Place.compare_places "[foo-bar] - baz (boobar)" "[bar-foo] - boobar (baz)");
  (check int) "" (-1)
    (Place.compare_places "[foo-bar] - ebaz (boobar)"
       "[bar-foo] - éboobar (baz)");
  (check int) "" (-1)
    (Place.compare_places "[foo-bar] - baz, boobar, barboo"
       "[foo-bar] - baz, boobar, barboo, bam");
  ()

let normalize_place () =
  (* last term first, as m=PLACES labels a place: the m=L markers compare them *)
  (check string) "berlin false" "Berlin, Allemagne"
    (Place.normalize_place false "Berlin, Allemagne");
  (check string) "berlin true" "Allemagne, Berlin"
    (Place.normalize_place true "Berlin, Allemagne");
  (check string) "paren false" "Paris, 75"
    (Place.normalize_place false "Paris (75)");
  (check string) "paren true" "Paris (75)"
    (Place.normalize_place true "Paris (75)");
  (check string) "inner paren false" "Granville, Manche, France"
    (Place.normalize_place false "Granville (Manche), France");
  (check string) "suburb false" "Paris 16e"
    (Place.normalize_place false "[Hameau Boileau] - Paris 16e");
  (check string) "suburb true" "Paris 16e"
    (Place.normalize_place true "[Hameau Boileau] - Paris 16e");
  (check string) "three false" "Paris, \195\142le-de-France, France"
    (Place.normalize_place false "Paris, \195\142le-de-France, France");
  (check string) "three true" "France, \195\142le-de-France, Paris"
    (Place.normalize_place true "Paris, \195\142le-de-France, France");
  ()

let fold_place_long () =
  (check (pair (list string) string))
    "fold non-inverted"
    ([ "France"; "Paris" ], "")
    (Place.fold_place_long false "Paris, France");
  (check (pair (list string) string))
    "fold inverted"
    ([ "Paris"; "France" ], "")
    (Place.fold_place_long true "Paris, France");
  (check (pair (list string) string))
    "fold paren"
    ([ "75"; "Paris" ], "")
    (Place.fold_place_long false "Paris (75)");
  (check (pair (list string) string))
    "fold suburb"
    ([ "Paris 16e" ], "Hameau Boileau")
    (Place.fold_place_long false "[Hameau Boileau] - Paris 16e");
  ()

let components () =
  let texts inv s =
    List.map
      (fun (c : Place.component) ->
        (* the span must point at the text in the raw string *)
        assert (String.sub s c.pos c.len = c.text);
        if c.suburb then "[" ^ c.text ^ "]" else c.text)
      (Place.components inv s)
  in
  let same_as_fold inv s =
    let pl, sub = Place.fold_place_long inv s in
    (check (list string))
      ("components = fold_place_long: " ^ s)
      (pl @ if sub = "" then [] else [ "[" ^ sub ^ "]" ])
      (texts inv s)
  in
  (check (list string))
    "suburb last, root first"
    [ "75"; "Paris"; "[Boileau]" ]
    (texts false "[Boileau] - Paris (75)");
  (check (list string))
    "inverted" [ "Paris"; "France" ]
    (texts true "Paris, France");
  List.iter
    (fun s ->
      same_as_fold false s;
      same_as_fold true s)
    [
      "Paris, France";
      "Paris (75)";
      "[Hameau Boileau] - Paris 16e";
      "[Boileau] \226\128\147 Saint-Martin, Manche, France";
      "a (b) , c (d)";
      "Paris , 75 ,France";
      " Paris";
      "x ()";
      "[a(b)] - c";
      "[a] - c, d (e f)";
      "a,,b";
    ];
  ()

let of_places () =
  let istr = Geneweb_db.Driver.Istr.of_string in
  let entries =
    PlaceTerms.of_places false
      [
        (istr "1", "Saint-Martin, Manche, France", 3);
        (istr "2", "[Le Bourg] - Saint-Martin, Manche, France", 2);
        (istr "3", "Saint-Martin, Calvados, France", 1);
      ]
  in
  let find t = List.find (fun (e : PlaceTerms.entry) -> e.term = t) entries in
  let sm = find "Saint-Martin" in
  (check int) "Saint-Martin contexts" 2 (List.length sm.contexts);
  (check int) "Saint-Martin places" 3 sm.nb_places;
  (check int) "Saint-Martin uses" 6 sm.uses;
  (check (list (list string)))
    "Saint-Martin parents, root first"
    [ [ "France"; "Calvados" ]; [ "France"; "Manche" ] ]
    (List.map (fun (c : PlaceTerms.context) -> c.parents) sm.contexts);
  let fr = find "France" in
  (check int) "France one top-level context" 1 (List.length fr.contexts);
  (check int) "France uses" 6 fr.uses;
  let bourg = find "Le Bourg" in
  (check bool) "suburb flagged" true (List.hd bourg.contexts).suburb;
  (check (list string))
    "suburb parents = full chain"
    [ "France"; "Manche"; "Saint-Martin" ]
    (List.hd bourg.contexts).parents;
  ()

let rename_rewrite () =
  let rw inv t nt raw ds =
    PlaceRename.rewrite inv ~terms:[ t ] ~new_term:nt raw ds
  in
  (check (option string))
    "leaf" (Some "Saint-L\195\180, Manche, France")
    (rw false "St-L\195\180" "Saint-L\195\180" "St-L\195\180, Manche, France"
       [ Some 2 ]);
  (check (option string))
    "trailing parenthesis kept" (Some "St-L\195\180 (Manche)")
    (rw false "50" "Manche" "St-L\195\180 (50)" [ Some 0 ]);
  (check (option string))
    "only the chosen depth" (Some "Paris, Lut\195\168ce, France")
    (rw false "Paris" "Lut\195\168ce" "Paris, Paris, France" [ Some 1 ]);
  (check (option string))
    "two depths" (Some "Lut\195\168ce, Lut\195\168ce, France")
    (rw false "Paris" "Lut\195\168ce" "Paris, Paris, France" [ Some 1; Some 2 ]);
  (check (option string))
    "suburb, separator kept" (Some "[Bourg] \226\128\147 Saint-Martin")
    (rw false "Le Bourg" "Bourg" "[Le Bourg] \226\128\147 Saint-Martin" [ None ]);
  (check (option string))
    "inverted" (Some "FR, Manche, Saint-L\195\180")
    (rw true "France" "FR" "France, Manche, Saint-L\195\180" [ Some 0 ]);
  (check (option string))
    "term no longer there" None
    (rw false "Manche" "Calvados" "Saint-Lo, Orne, France" [ Some 1 ]);
  (check bool) "new term ok" true (PlaceRename.valid_new_term "Saint-L\195\180");
  (check bool) "comma allowed" true (PlaceRename.valid_new_term "a, b");
  (check bool) "empty refused" false (PlaceRename.valid_new_term "  ");
  (check bool) "trailing parenthesis allowed" true
    (PlaceRename.valid_new_term "a (b)");
  (check bool) "inner parenthesis refused" false
    (PlaceRename.valid_new_term "a (b) c");
  (check bool) "empty parentheses refused" false
    (PlaceRename.valid_new_term "()");
  (check bool) "nested parentheses refused" false
    (PlaceRename.valid_new_term "(b (c))");
  (check bool) "bracket refused" false (PlaceRename.valid_new_term "a [b]");
  (check bool) "two parentheses refused" false
    (PlaceRename.valid_new_term "a (b) (c)");
  (check (option (pair string string)))
    "paren_form reads the last parenthesis"
    (Some ("a (b)", "c"))
    (Geneweb_db.Dict.paren_form "a (b) (c)");
  List.iter
    (fun (s, ok) ->
      (check bool) ("valid_place " ^ s) ok (PlaceRename.valid_place s))
    [
      ("Toulouse (Haute-Garonne)", true);
      ("[Saint-Simplice] - Metz, Moselle", true);
      ("Paris (75), France", true);
      ("", false);
      ("Metz [Saint-Simplice", false);
      ("[] - Metz", false);
      ("Metz, [Saint-Simplice] - Moselle", false);
      ("Toulouse (Haute-Garonne", false);
      ("Toulouse ((31))", false);
      ("Toulouse ()", false);
    ];
  (check bool) "suburb allowed" true
    (PlaceRename.valid_new_term "[Saint-Simplice] \xE2\x80\x93 Metz");
  (check bool) "lone parenthesis term allowed" true
    (PlaceRename.valid_new_term "(Haute-Garonne)");
  (check (option string))
    "last term into parentheses" (Some "Toulouse (Haute-Garonne)")
    (PlaceRename.rewrite false ~terms:[ "Haute-Garonne" ]
       ~new_term:"(Haute-Garonne)" "Toulouse, Haute-Garonne" [ Some 0 ]);
  (check (option string))
    "first term not into parentheses" (Some "Haute-Garonne, France")
    (PlaceRename.rewrite false ~terms:[ "Haute-Garonne" ]
       ~new_term:"(Haute-Garonne)" "Haute-Garonne, France" [ Some 1 ]);
  (check bool) "empty suburb refused" false
    (PlaceRename.valid_new_term "[] - Metz");
  (check (option string))
    "suburb at the start" (Some "[Saint-Simplice] - Metz, Moselle")
    (PlaceRename.rewrite false ~terms:[ "Saint-Simplice" ]
       ~new_term:"[Saint-Simplice] - Metz" "Saint-Simplice, Moselle" [ Some 1 ]);
  (check (option string))
    "suburb not as a parent" (Some "Metz, Saint-Simplice")
    (PlaceRename.rewrite false ~terms:[ "Saint-Simplice" ]
       ~new_term:"[Saint-Simplice] - Metz" "Metz, Saint-Simplice" [ Some 0 ]);
  ()

let rename_occurrence_key () =
  let i = Geneweb_db.Driver.Istr.of_string "123" in
  List.iter
    (fun o ->
      (check bool) "round trip" true
        (PlaceRename.occurrence_of_key (PlaceRename.occurrence_key o) = Some o))
    [ (i, Some 0); (i, Some 4); (i, None) ];
  (check bool) "other key" true (PlaceRename.occurrence_of_key "oc" = None);
  (check bool) "bad depth" true (PlaceRename.occurrence_of_key "o12.x" = None);
  ()

let clusters () =
  let k = PlaceTerms.cluster_key in
  List.iter
    (fun (a, b) -> (check string) (a ^ " ~ " ^ b) (k a) (k b))
    [
      ("Saint-Malo", "St Malo");
      ("Saint-Malo", "Saint Malo");
      ("Saint-Malo", "saint-malo");
      ("Saint-L\195\180", "St-L\195\180");
      ("Saint-L\195\180", "Saint Lo");
      ("Sainte-M\195\168re-\195\137glise", "Ste M\195\168re Eglise");
      ("Granville", "Granville ");
      ("Granville", "\u{200B}Granville\u{00A0}");
    ];
  (check bool) "Saint-Martin / Saint-Malo" false
    (k "Saint-Martin" = k "Saint-Malo");
  let istr = Geneweb_db.Driver.Istr.of_string in
  let entries =
    PlaceTerms.of_places false
      [
        (istr "1", "Saint-Malo, Ille-et-Vilaine, France", 3);
        (istr "2", "St Malo, Ille-et-Vilaine, France", 1);
        (istr "3", "saint-malo, Ille-et-Vilaine, France", 1);
        (istr "4", "Granville, Manche, France", 1);
      ]
  in
  (check (list (pair string (list string))))
    "clusters, most used first"
    [ ("st malo", [ "Saint-Malo"; "St Malo"; "saint-malo" ]) ]
    (List.map
       (fun (key, l) ->
         (key, List.map (fun (e : PlaceTerms.entry) -> e.term) l))
       (PlaceTerms.clusters entries));
  (* a single spelling is a cluster only when it must be cleaned *)
  (check (list string))
    "single unclean spelling" [ "Granville\u{00A0}" ]
    (List.concat_map
       (fun (_, l) -> List.map (fun (e : PlaceTerms.entry) -> e.term) l)
       (PlaceTerms.clusters
          (PlaceTerms.of_places false
             [
               (istr "5", "Granville\u{00A0}, Manche, France", 1);
               (istr "6", "Avranches, Manche, France", 1);
             ])));
  (check (option string))
    "rewrite several spellings" (Some "Saint-Malo, Saint-Malo, France")
    (PlaceRename.rewrite false
       ~terms:[ "St Malo"; "saint-malo" ]
       ~new_term:"Saint-Malo" "saint-malo, St Malo, France" [ Some 1; Some 2 ]);
  ()

let groups () =
  let istr i = Geneweb_db.Driver.Istr.of_string (string_of_int i) in
  let groups =
    PlaceGroups.of_places false
      (List.mapi
         (fun i raw -> (istr (i + 1), raw, 1))
         [
           "Avranches";
           "Avranches (Manche)";
           "Avranches, Manche";
           "Avranches, Manche, France";
           "Saint-Martin";
           "Saint-Martin, Manche, France";
           "Saint-Martin, Calvados, France";
           "[Le Bourg] - Saint-Martin, Manche, France";
           "Manche, France";
         ])
  in
  let raws l = List.map (fun (p : PlaceTerms.place) -> p.raw) l in
  (check (list (pair (list string) (list string))))
    "groups"
    [
      ( [ "Avranches, Manche, France" ],
        [ "Avranches"; "Avranches, Manche"; "Avranches (Manche)" ] );
      ([ "Saint-Martin, Calvados, France" ], [ "Saint-Martin" ]);
      ([ "Saint-Martin, Manche, France" ], [ "Saint-Martin" ]);
    ]
    (List.map
       (fun (g : PlaceGroups.group) -> (raws g.targets, raws g.members))
       groups);
  (check int) "Saint-Martin is ambiguous" 2
    (PlaceGroups.count_groups groups (istr 5));
  (check int) "Avranches is not" 1 (PlaceGroups.count_groups groups (istr 1));
  (* same terms: "aaaa (bbbb)" and "aaaa, bbbb" are variants of each other *)
  (check (list (pair (list string) (list string))))
    "variants"
    [ ([ "Avranches (Manche)"; "Avranches, Manche" ], []) ]
    (List.map
       (fun (g : PlaceGroups.group) -> (raws g.targets, raws g.members))
       (PlaceGroups.of_places false
          [
            (istr 1, "Avranches, Manche", 1); (istr 2, "Avranches (Manche)", 2);
          ]));
  ()

let summary () =
  let istr i = Geneweb_db.Driver.Istr.of_string (string_of_int i) in
  let places =
    List.mapi
      (fun i (raw, uses) -> (istr (i + 1), raw, uses))
      [
        ("Saint-Martin, Manche, France", 3);
        ("[Le Bourg] - Saint-Martin, Manche, France", 2);
        ("Saint-Martin, Calvados, France", 1);
        ("Paris, Paris, France", 4);
        ("Paris (75)", 1);
        ("Saint Martin, Manche", 5);
      ]
  in
  let counts l =
    List.map
      (fun (e : PlaceTerms.entry) -> (e.term, e.nb_places, e.uses, e.cluster))
      l
    |> List.sort compare
  in
  (check (list (pair (pair string int) (pair int string))))
    "same numbers"
    (List.map
       (fun (t, n, u, c) -> ((t, n), (u, c)))
       (counts (PlaceTerms.of_places false places)))
    (List.map
       (fun (t, n, u, c) -> ((t, n), (u, c)))
       (counts (PlaceTerms.summary false places)));
  (check (list (pair string (list string))))
    "same clusters"
    (List.map
       (fun (k, l) -> (k, List.map (fun (e : PlaceTerms.entry) -> e.term) l))
       (PlaceTerms.clusters (PlaceTerms.of_places false places)))
    (List.map
       (fun (k, l) -> (k, List.map (fun (e : PlaceTerms.entry) -> e.term) l))
       (PlaceTerms.clusters (PlaceTerms.summary false places)));
  (* only the terms of a cluster *)
  (check (list string))
    "only"
    [ "Saint Martin"; "Saint-Martin" ]
    (List.map
       (fun (e : PlaceTerms.entry) -> e.term)
       (PlaceTerms.of_places
          ~only:(PlaceTerms.in_cluster (PlaceTerms.cluster_key "St Martin"))
          false places));
  ()

let fix_dept () =
  let ok s expected =
    (check (option string)) s (Some expected) (PlaceFix.dept_suffix s)
  and no s = (check (option string)) s None (PlaceFix.dept_suffix s) in
  (* the three separators *)
  ok "(Le Bourg) Saint-Pair, Manche" "[Le Bourg] - Saint-Pair (Manche)";
  ok "(Le Bourg)   Saint-Pair, Manche" "[Le Bourg] - Saint-Pair (Manche)";
  ok "(Le Bourg), Saint-Pair, Manche" "[Le Bourg] - Saint-Pair (Manche)";
  ok "(Le Bourg) - Saint-Pair, Manche" "[Le Bourg] - Saint-Pair (Manche)";
  ok "(Le Bourg)-Saint-Pair, Manche" "[Le Bourg] - Saint-Pair (Manche)";
  ok "(Le Bourg) \xE2\x80\x93 Saint-Pair, Manche"
    "[Le Bourg] - Saint-Pair (Manche)";
  (* several terms, the department already in parentheses *)
  ok "(La Lande) Saint-Pair, Granville, Manche"
    "[La Lande] - Saint-Pair, Granville (Manche)";
  ok "(La Lande) Saint-Pair (Manche)" "[La Lande] - Saint-Pair (Manche)";
  (* the department in its official spelling, former departments *)
  ok "(Kerlouan) Brest, finistere" "[Kerlouan] - Brest (Finist\xC3\xA8re)";
  ok "(Le Moulin) Plouha, Cotes du Nord"
    "[Le Moulin] - Plouha (C\xC3\xB4tes-du-Nord)";
  ok "(x) Saint-Denis, Seine St Denis" "[x] - Saint-Denis (Seine-Saint-Denis)";
  (* not this form *)
  no "Saint-Pair, Manche";
  no "(Le Bourg) Manche";
  no "(Le Bourg) Saint-Pair, Normandie";
  no "() Saint-Pair, Manche";
  no "(Le (Haut) Bourg) Saint-Pair, Manche";
  no "(Le Bourg)Saint-Pair, Manche";
  no "(Le Bourg) Saint-Pair, , Manche";
  no "(Le Bourg) Saint-Pair (Haut), Manche";
  no "(rue X) 16e, Paris";
  no "[Le Bourg] - Saint-Pair (Manche)";
  (* info is a commune of France: a term of the place *)
  let r =
    Geneweb.FrCommunes.of_lines
      [
        "D\t50\tManche";
        "50532\tSaint-Pair-sur-Mer";
        "50218\tGranville";
        "D\t46\tLot";
        "46034\tLe Bourg";
      ]
  in
  let okc s expected =
    (check (option string))
      s (Some expected)
      (PlaceFix.dept_suffix ~communes:r s)
  in
  okc "(Saint-Pair-sur-Mer) Granville, Manche"
    "Saint-Pair-sur-Mer, Granville (Manche)";
  okc "(saint pair sur mer) - Granville (Manche)"
    "saint pair sur mer, Granville (Manche)";
  (* a commune of another department stays a suburb *)
  okc "(Le Bourg) Saint-Pair, Manche" "[Le Bourg] - Saint-Pair (Manche)";
  okc "(Le Bourg) Figeac, Lot" "Le Bourg, Figeac (Lot)";
  (* the words of the suburb written as by rule 6, but for the names of
     communes of France *)
  okc "(Eglise Saint-Pierre) Granville, Manche"
    "[\xC3\xA9glise Saint-Pierre] - Granville (Manche)";
  okc "(Le Bourg) Saint-Pair, Manche" "[Le Bourg] - Saint-Pair (Manche)";
  okc "(Chateau du Bois, Le Bourg) Saint-Pair, Manche"
    "[ch\xC3\xA2teau du Bois, Le Bourg] - Saint-Pair (Manche)";
  ()

let fix_dept_info () =
  let ok s expected =
    (check (option string)) s (Some expected) (PlaceFix.dept_info_last s)
  and no s = (check (option string)) s None (PlaceFix.dept_info_last s) in
  ok "Saint-Pair, Manche, Le Bourg" "[Le Bourg] - Saint-Pair (Manche)";
  ok "Saint-Pair (Manche), Le Bourg" "[Le Bourg] - Saint-Pair (Manche)";
  ok "Saint-Pair (Manche) , Le Bourg" "[Le Bourg] - Saint-Pair (Manche)";
  ok "Saint-Pair, Granville, Manche, La Lande"
    "[La Lande] - Saint-Pair, Granville (Manche)";
  ok "Plouha, Cotes du Nord, Le Moulin"
    "[Le Moulin] - Plouha (C\xC3\xB4tes-du-Nord)";
  ok "Saint-Pair, Manche (Le Bourg)" "[Le Bourg] - Saint-Pair (Manche)";
  ok "Saint-Pair, Granville, Manche (La Lande)"
    "[La Lande] - Saint-Pair, Granville (Manche)";
  ok "Saint-Pair, Manche ( Le Bourg )" "[Le Bourg] - Saint-Pair (Manche)";
  ok "Granville, Manche, Chapelle Saint-Michel"
    "[chapelle Saint-Michel] - Granville (Manche)";
  (check (option string))
    "a commune kept" (Some "[Le Bourg] - Saint-Pair (Manche)")
    (PlaceFix.dept_info_last
       ~communes:
         (Geneweb.FrCommunes.of_lines [ "D\t46\tLot"; "46034\tLe Bourg" ])
       "Saint-Pair, Manche, Le Bourg");
  (* the last term is no information on the place *)
  no "Saint-Pair, Manche, France";
  no "Saint-Pair, Manche (France)";
  no "Le Lamentin, Martinique, Antilles";
  no "Le Lamentin, Martinique, antilles";
  no "Le Lamentin (Martinique), Antilles fran\xC3\xA7aises";
  no "Le Lamentin, Martinique (DOM)";
  no "Le Lamentin, Martinique, D\xC3\xA9partements d'outre-mer";
  no "Le Lamentin, Martinique, departements d outre mer";
  no "Saint-Paul, R\xC3\xA9union, Ile Bourbon";
  no "Basse-Terre, Guadeloupe, Martinique";
  ok "Le Lamentin, Martinique, Morne Pitault"
    "[Morne Pitault] - Le Lamentin (Martinique)";
  no "Saint-Pair, Manche (Normandie)";
  no "Granville, Saint-Pair (Manche)";
  no "Saint-Pair (Manche)";
  no "Saint-Pair, Manche ()";
  no "Saint-Pair (Manche), Normandie";
  no "Saint-Pair, Manche, Basse-Normandie";
  no "Saint-Pair, Manche, Calvados";
  (* not this form *)
  no "Saint-Pair, Manche";
  no "Manche, Le Bourg";
  no "Saint-Pair, Normandie, Le Bourg";
  no "[Le Bourg] - Saint-Pair (Manche)";
  no "(Le Bourg) Saint-Pair, Manche";
  no "Saint-Pair, Manche, (Le Bourg)";
  ()

let fix_dept_number () =
  let places =
    [ "Saint-Pair (Manche)"; "Granville, Manche"; "Versailles (Seine-et-Oise)" ]
  in
  let exists s = List.mem s places in
  let ok s expected =
    (check (option string)) s (Some expected) (PlaceFix.dept_number ~exists s)
  and no s = (check (option string)) s None (PlaceFix.dept_number ~exists s) in
  (* both forms in the place *)
  ok "Saint-Pair, 50, Manche" "Saint-Pair (Manche)";
  ok "Saint-Pair, Manche, 50" "Saint-Pair (Manche)";
  ok "Saint-Pair, Manche (50)" "Saint-Pair (Manche)";
  ok "Saint-Pair (50), Manche" "Saint-Pair (Manche)";
  ok "Saint-Pair, Manche 50" "Saint-Pair (Manche)";
  ok "Saint-Pair (Manche - 50)" "Saint-Pair (Manche)";
  ok "Saint-Pair, 50-Manche" "Saint-Pair (Manche)";
  ok "Chaumont, 52-Haute-Marne" "Chaumont (Haute-Marne)";
  ok "Lolif, Avranches, 050, manche" "Lolif, Avranches (Manche)";
  ok "[Le Bourg] - Saint-Pair, 50, Manche" "[Le Bourg] - Saint-Pair (Manche)";
  ok "Ajaccio, Corse-du-Sud (2A)" "Ajaccio (Corse-du-Sud)";
  ok "Ajaccio, 20, Corse-du-Sud" "Ajaccio (Corse-du-Sud)";
  no "Ajaccio, Haute-Corse (2A)";
  ok "Versailles, 78, Seine-et-Oise" "Versailles (Seine-et-Oise)";
  no "Saint-Pair, 14, Manche";
  no "Saint-Pair (Manche)";
  no "50, Manche";
  (* the number alone, the city with its department in the dictionary *)
  ok "Saint-Pair (50)" "Saint-Pair (Manche)";
  ok "Saint-Pair, 50" "Saint-Pair (Manche)";
  ok "Granville (50)" "Granville, Manche";
  ok "Versailles (78)" "Versailles (Seine-et-Oise)";
  ok "[Le Bourg] - Saint-Pair (50)" "[Le Bourg] - Saint-Pair (Manche)";
  no "Coutances (50)";
  no "Saint-Pair (14)";
  no "Saint-Pair (96)";
  (* a number inside a term may be a district *)
  no "Paris 16";
  no "Marseille 13, Bouches-du-Rh\xC3\xB4ne";
  ()

let fix_address () =
  let ok s expected =
    (check (option string)) s (Some expected) (PlaceFix.address s)
  and no s = (check (option string)) s None (PlaceFix.address s) in
  ok "12, rue Lecampion, Granville (Manche)"
    "[12, rue Lecampion] - Granville (Manche)";
  ok "12 rue Lecampion, Granville (Manche)"
    "[12, rue Lecampion] - Granville (Manche)";
  ok "12 rue Lecampion, Granville, Manche"
    "[12, rue Lecampion] - Granville (Manche)";
  ok "12 bis, Avenue de la Gare, Saint-Pair, Granville, (Manche)"
    "[12 bis, Avenue de la Gare] - Saint-Pair, Granville (Manche)";
  ok "3-5 boulevard des Amiraux, Granville, manche"
    "[3-5, boulevard des Amiraux] - Granville (Manche)";
  ok "7b all\xC3\xA9e des Pins, Granville (Manche)"
    "[7b, all\xC3\xA9e des Pins] - Granville (Manche)";
  ok "paroisse Saint-Paterne, Granville (Manche)"
    "[paroisse Saint-Paterne] - Granville (Manche)";
  ok "Eglise Notre-Dame, Granville, (Manche)"
    "[Eglise Notre-Dame] - Granville (Manche)";
  ok "chapelle de Lihou, Saint-Pair, Granville, Manche"
    "[chapelle de Lihou] - Saint-Pair, Granville (Manche)";
  (* the address last *)
  ok "Granville (Manche), 12 rue Lecampion"
    "[12, rue Lecampion] - Granville (Manche)";
  ok "Granville, Manche, 12, rue Lecampion"
    "[12, rue Lecampion] - Granville (Manche)";
  ok "Granville, Manche (12 rue Lecampion)"
    "[12, rue Lecampion] - Granville (Manche)";
  ok "Granville (Manche) (12 bis, rue Lecampion)"
    "[12 bis, rue Lecampion] - Granville (Manche)";
  ok "Saint-Pair, Granville, Manche, paroisse Saint-Pair"
    "[paroisse Saint-Pair] - Saint-Pair, Granville (Manche)";
  ok "Granville, Manche (chapelle Notre-Dame du Cap Lihou)"
    "[chapelle Notre-Dame du Cap Lihou] - Granville (Manche)";
  (* no number, or the number after the street *)
  ok "rue Lecampion, Granville (Manche)" "[rue Lecampion] - Granville (Manche)";
  ok "Granville, Manche, rue Lecampion" "[rue Lecampion] - Granville (Manche)";
  ok "Place du March\xC3\xA9, Granville, Manche"
    "[Place du March\xC3\xA9] - Granville (Manche)";
  ok "rue Lecampion 12, Granville (Manche)"
    "[12, rue Lecampion] - Granville (Manche)";
  ok "rue Lecampion, 12, Granville (Manche)"
    "[12, rue Lecampion] - Granville (Manche)";
  ok "rue Lecampion 12 bis, Granville (Manche)"
    "[12 bis, rue Lecampion] - Granville (Manche)";
  ok "rue Lecampion n\xC2\xB0 12, Granville (Manche)"
    "[12, rue Lecampion] - Granville (Manche)";
  ok "Granville (Manche), rue Lecampion, 12"
    "[12, rue Lecampion] - Granville (Manche)";
  ok "Granville, Manche (rue Lecampion 12)"
    "[12, rue Lecampion] - Granville (Manche)";
  ok "Granville, Manche (rue Lecampion)" "[rue Lecampion] - Granville (Manche)";
  no "rue Lecampion, Manche";
  no "rue, Granville, Manche";
  no "12 rue, Granville, Manche";
  no "Granville, 12 rue Lecampion";
  no "Manche, 12 rue Lecampion";
  no "Granville, Manche, 12 Lecampion";
  no "12 rue Lecampion, Granville";
  no "12 rue Lecampion, Manche";
  no "12 Lecampion, Granville (Manche)";
  no "12rue Lecampion, Granville (Manche)";
  no "paroissien, Granville (Manche)";
  no "Granville (Manche)";
  no "[12, rue Lecampion] - Granville (Manche)";
  no "12 rue (haute), Granville (Manche)";
  (* the terms before the first commune of the department, with the address *)
  let r =
    Geneweb.FrCommunes.of_lines
      [
        "D\t50\tManche";
        "R\t50\tNormandie\t2016";
        "50218\tGranville";
        "50532\tSaint-Pair-sur-Mer";
        "D\t46\tLot";
        "46034\tLe Bourg";
      ]
  in
  let okc s expected =
    (check (option string)) s (Some expected) (PlaceFix.address ~communes:r s)
  in
  okc "12 rue Lecampion, Quartier du Port, Granville, Manche"
    "[12, rue Lecampion, Quartier du Port] - Granville (Manche)";
  okc "paroisse Saint-Paterne, Le Bourg, La Haye, Granville (Manche)"
    "[paroisse Saint-Paterne, Le Bourg, La Haye] - Granville (Manche)";
  okc "12 rue Lecampion, Granville, Manche"
    "[12, rue Lecampion] - Granville (Manche)";
  okc "La Haye, Granville (Manche), 12 rue Lecampion"
    "[12, rue Lecampion, La Haye] - Granville (Manche)";
  (* no commune of the department in the terms: as before *)
  okc "12 rue Lecampion, Quartier du Port, Manche"
    "[12, rue Lecampion] - Quartier du Port (Manche)";
  (* whatever precedes the first commune of France *)
  let r2 =
    Geneweb.FrCommunes.of_lines
      [
        "D\t50\tManche";
        "50218\tGranville";
        "50532\tSaint-Pair-sur-Mer";
        "D\t46\tLot";
        "46034\tLe Bourg";
        "D\t11\tAude";
        "11254\tMontr\xC3\xA9al";
        "D\t32\tGers";
        "32290\tMontr\xC3\xA9al";
      ]
  in
  let okb s expected =
    (check (option string)) s (Some expected) (PlaceFix.address ~communes:r2 s)
  and nob s =
    (check (option string)) s None (PlaceFix.address ~communes:r2 s)
  in
  okb "Le Moulin, Hameau du Bois, Granville, Manche"
    "[Le Moulin, Hameau du Bois] - Granville (Manche)";
  okb "Le Moulin, Granville (Manche)" "[Le Moulin] - Granville (Manche)";
  okb "Le Moulin, Granville, Saint-Pair-sur-Mer, Manche"
    "[Le Moulin] - Granville, Saint-Pair-sur-Mer (Manche)";
  okb "Le Bourg, Granville, Manche" "[Le Bourg] - Granville (Manche)";
  okb "Le Moulin, Hameau, Granville" "[Le Moulin, Hameau] - Granville (Manche)";
  okb "Le Moulin (Granville)" "[Le Moulin] - Granville (Manche)";
  (* the commune written as in the reference *)
  okb "Le Moulin, St Pair sur Mer, Manche"
    "[Le Moulin] - Saint-Pair-sur-Mer (Manche)";
  okb "Le Moulin, granville" "[Le Moulin] - Granville (Manche)";
  (* the first term is the commune: nothing to put in the suburb *)
  nob "Granville, Manche";
  nob "Saint-Pair-sur-Mer, Granville, Manche";
  (* no commune of the department, an ambiguous commune, a commune before *)
  nob "Le Moulin, Hameau, Manche";
  nob "Le Moulin, Montr\xC3\xA9al";
  okb "Le Bourg, Granville" "[Le Bourg] - Granville (Manche)";
  nob "Saint-Pair-sur-Mer, Granville";
  (* a department, a region or a country before the commune *)
  nob "Le Moulin, Normandie, Granville, Manche";
  nob "Le Moulin, 50, Granville";
  nob "Le Moulin, France, Granville";
  (* already a suburb *)
  nob "[Le Moulin] - Granville (Manche)";
  ()

let fix_saint () =
  let ok s expected =
    (check (option string)) s (Some expected) (PlaceFix.saint s)
  and no s = (check (option string)) s None (PlaceFix.saint s) in
  ok "St Malo (Ille-et-Vilaine)" "Saint-Malo (Ille-et-Vilaine)";
  ok "St-Malo, Ille-et-Vilaine" "Saint-Malo, Ille-et-Vilaine";
  ok "Ste-Marie-du-Mont (Manche)" "Sainte-Marie-du-Mont (Manche)";
  ok "Fontaine-St-Martin, Sarthe" "Fontaine-Saint-Martin, Sarthe";
  ok "Pont St Pierre (Eure)" "Pont Saint-Pierre (Eure)";
  ok "[rue St Jacques] - Paris (Seine)" "[rue Saint-Jacques] - Paris (Seine)";
  ok "ST-LO, MANCHE" "SAINT-LO, MANCHE";
  ok "eglise st pierre, Caen" "eglise saint-pierre, Caen";
  ok "St Jean, Ste Anne (Qu\xC3\xA9bec), Canada"
    "Saint-Jean, Sainte-Anne (Qu\xC3\xA9bec), Canada";
  (* English-speaking countries: St followed by a space is kept *)
  no "High St, London, England";
  no "St Helier, Jersey";
  no "Main St, Boston, Massachusetts, USA";
  ok "St-Albans, Vermont" "Saint-Albans, Vermont";
  (* not the word St *)
  no "Est, Paris";
  no "Stenay, Meuse";
  no "Steenvoorde (Nord)";
  no "Saint-Malo";
  no "St";
  no "Paris St";
  no "St., Paris";
  ()

let fix_words () =
  let ok s expected =
    (check (option string)) s (Some expected) (PlaceFix.words s)
  and no s = (check (option string)) s None (PlaceFix.words s) in
  ok "[Eglise Saint-Pierre] - Caen (Calvados)"
    "[\xC3\xA9glise Saint-Pierre] - Caen (Calvados)";
  ok "[MOULIN de la Roche] - Granville (Manche)"
    "[moulin de la Roche] - Granville (Manche)";
  ok "[12, Rue Lecampion] - Granville (Manche)"
    "[12, rue Lecampion] - Granville (Manche)";
  ok "[Chateau de Chantore] - Bacilly" "[ch\xC3\xA2teau de Chantore] - Bacilly";
  ok "[Choeur de l'Eglise] - Caen" "[ch\xC5\x93ur de l'\xC3\x89glise] - Caen";
  ok "[CHOEUR de l'eglise] - Caen" "[ch\xC5\x93ur de l'\xC3\xA9glise] - Caen";
  (* after an article, the case of the original is kept (a name, probably),
     the accents are fixed *)
  no "[Le Moulin] - Plouha";
  no "[Le moulin] - Plouha";
  no "[rue du Moulin] - Granville";
  ok "[Le Chateau] - Bacilly" "[Le Ch\xC3\xA2teau] - Bacilly";
  ok "[Rue du Chateau] - Bacilly" "[rue du Ch\xC3\xA2teau] - Bacilly";
  ok "[la Chapelle, Eglise] - Caen" "[la Chapelle, \xC3\xA9glise] - Caen";
  ok "[Hopital Saint-Louis] \xE2\x80\x93 Paris (Seine)"
    "[h\xC3\xB4pital Saint-Louis] \xE2\x80\x93 Paris (Seine)";
  ok "[Ecole, Prieure] - Chateau-Gontier (Mayenne)"
    "[\xC3\xA9cole, prieur\xC3\xA9] - Chateau-Gontier (Mayenne)";
  (* a word joined by a dash is part of a name *)
  no "[Pont-H\xC3\xA9bert] - Saint-L\xC3\xB4 (Manche)";
  no "[Maison-Neuve] - Granville";
  (* not a word of the list, nor a whole word *)
  no "[Moulins] - Granville";
  no "[Portbail] - Manche";
  (* the suburb only *)
  no "Chateau-Gontier (Mayenne)";
  no "Eglise Saint-Pierre, Caen";
  no "[\xC3\xA9glise Saint-Pierre] - Caen";
  ()

let fix_spacing () =
  let ok s expected = (check string) s expected (PlaceFixText.spacing s) in
  ok "[ Le Bourg ]  -  Granville ,Manche(50 )"
    "[Le Bourg] - Granville, Manche (50)";
  ok "  Granville,Manche  " "Granville, Manche";
  ok "Granville ( Manche )" "Granville (Manche)";
  ok "[x] - Granville (Manche)" "[x] - Granville (Manche)";
  ok "(Le Bourg) Saint-Pair" "(Le Bourg) Saint-Pair";
  ok "Granville , , Manche" "Granville,, Manche";
  (* every rule *)
  (check (option string))
    "rewrite" (Some "[Le Bourg] - Saint-Pair (Manche)")
    (PlaceFix.rewrite PlaceFix.Dept_suffix "( Le Bourg ) Saint-Pair ,Manche");
  ()

let fix_commune () =
  let r =
    Geneweb.FrCommunes.of_lines
      [
        "D\t50\tManche";
        "50218\tGranville";
        "50532\tSaint-Pair-sur-Mer";
        "50076\tBr\xC3\xA9hal";
        "D\t35\tIlle-et-Vilaine";
        "35288\tSaint-Malo";
        "35213\tParam\xC3\xA9\t35400\t\t1967-10-30\t35288";
        "D\t69\tRh\xC3\xB4ne";
        "69383\tLyon 3e\t69003\t\t\t\tM";
        "D\t75\tParis";
        "75056\tParis";
        "75116\tParis 16e\t75016;75116\t\t\t\tM";
        "D\t56\tMorbihan";
        "56014\tBern\xC3\xA9";
        "D\t11\tAude";
        "11254\tMontr\xC3\xA9al";
        "D\t32\tGers";
        "32290\tMontr\xC3\xA9al";
      ]
  in
  let ok s expected =
    (check (option string)) s (Some expected) (PlaceFix.commune_dept r s)
  and no s = (check (option string)) s None (PlaceFix.commune_dept r s) in
  ok "Granville" "Granville (Manche)";
  ok "La Haye, Granville" "La Haye, Granville (Manche)";
  ok "La Haye (Granville)" "La Haye, Granville (Manche)";
  ok "[Le Bourg] - Granville" "[Le Bourg] - Granville (Manche)";
  ok "[Le Bourg] - La Haye (Granville)"
    "[Le Bourg] - La Haye, Granville (Manche)";
  (* the town written as in the reference *)
  ok "St Malo" "Saint-Malo (Ille-et-Vilaine)";
  ok "br\xC3\xA9hal" "Br\xC3\xA9hal (Manche)";
  ok "BR\xC3\x89HAL" "Br\xC3\xA9hal (Manche)";
  (* the accents count: "Berne" is no slip of "Berné" *)
  no "Berne";
  no "brehal";
  ok "Bern\xC3\xA9" "Bern\xC3\xA9 (Morbihan)";
  ok "La Haye, saint pair sur mer" "La Haye, Saint-Pair-sur-Mer (Manche)";
  ok "La Haye (St Pair sur Mer)" "La Haye, Saint-Pair-sur-Mer (Manche)";
  ok "[Le Bourg] - granville" "[Le Bourg] - Granville (Manche)";
  (* the department, a region or the country is already there *)
  no "Granville (Manche)";
  no "Granville, Manche";
  no "Granville (50)";
  no "Granville, Normandie";
  no "Granville, France";
  no "Granville, Manche, Saint-Pair-sur-Mer";
  (* a former commune is a town, but the suburb of the one holding it *)
  ok "Param\xC3\xA9" "Param\xC3\xA9 (Ille-et-Vilaine)";
  (check (option string))
    "former commune, commune"
    (Some "[Param\xC3\xA9] - Saint-Malo (Ille-et-Vilaine)")
    (PlaceFix.address ~communes:r "Param\xC3\xA9, Saint-Malo");
  (* the municipal districts *)
  ok "lyon 3E" "Lyon 3e (Rh\xC3\xB4ne)";
  no "Paris 16e";
  ok "Paris 16\xC3\xA8me" "Paris 16e";
  ok "Paris XVI" "Paris 16e";
  ok "Paris (16e)" "Paris 16e";
  ok "16e arr. de Paris" "Paris 16e";
  ok "Paris, 16e arrondissement, France" "Paris 16e, France";
  ok "Paris 75016" "Paris 16e";
  ok "[Auteuil] - paris 16 (Paris)" "[Auteuil] - Paris 16e";
  ok "rue de Passy, Paris 16" "rue de Passy, Paris 16e";
  ok "Lyon III" "Lyon 3e (Rh\xC3\xB4ne)";
  ok "Lyon 3\xC3\xA8me, Rh\xC3\xB4ne" "Lyon 3e, Rh\xC3\xB4ne";
  no "16, Paris";
  no "Paris (16)";
  no "Paris, 75016";
  no "Paris 21e";
  (* a department, ambiguous or unknown *)
  no "Paris";
  no "Montr\xC3\xA9al";
  no "Londres";
  no "(Granville)";
  ()

(* the lines of etc/data/communes-fr.tsv *)
let fr_communes () =
  let r =
    Geneweb.FrCommunes.of_lines
      [
        "# a comment";
        "D\t25\tDoubs";
        "D\t39\tJura";
        "D\t74\tHaute-Savoie";
        "D\t75\tParis\t1968";
        "D\t75\tSeine\t1795\t1967";
        "D\t84\tVaucluse\t1793";
        "D\t35\tIlle-et-Vilaine";
        "D\t92\tHauts-de-Seine\t1968";
        "35213\tParam\xC3\xA9\t35400\t\t1967-10-30\t35288";
        "39012\tAntorpe\t25410\t\t1974-06-01\t25527\tA";
        "39032\tAvignon\t39200\t\t1972-06-02";
        "39032\tAvignon-l\xC3\xA8s-Saint-Claude\t39200\t1972-06-02";
        "74011\tAnnecy-le-Vieux\t74940\t\t2017-01-01\t74010\tD";
        "75056\tParis";
        "75101\tParis 1er\t75001\t\t\t\tM";
        "75050\tNanterre\t92000\t\t1968-01-01\t92050";
        "84007\tAvignon\t84000;84140";
        "92050\tNanterre\t92000\t1968-01-01";
        "99138\tMonaco\t98000";
      ]
  in
  let find ?former name expected =
    (check (list (pair string string)))
      name expected
      (List.map
         (fun (c : Geneweb.FrCommunes.commune) -> (c.dept_code, c.dept))
         (Geneweb.FrCommunes.find_communes ?former r name))
  in
  find "Avignon" [ ("84", "Vaucluse") ];
  find ~former:true "Avignon" [ ("84", "Vaucluse") ];
  find "avignon les saint claude" [ ("39", "Jura") ];
  find "Annecy-le-Vieux" [ ("74", "Haute-Savoie") ];
  (* in the department of the commune holding it *)
  find "Antorpe" [ ("25", "Doubs") ];
  find "Paris" [ ("75", "Paris") ];
  find "Paris 1er" [ ("75", "Paris") ];
  find "Monaco" [];
  (* only a former commune, in the department of the one holding it *)
  find "Nanterre" [ ("92", "Hauts-de-Seine") ];
  find "Param\xC3\xA9" [];
  find ~former:true "Param\xC3\xA9" [ ("35", "Ille-et-Vilaine") ];
  ()

let search_key () =
  let k = Place.search_key in
  (check string) "’" (k "Val-d'Oise") (k "Val-d’Oise");
  (check string) "space" (k "Val-d'Oise") (k "Val d’Oise");
  (check string) "ʼ" (k "L'Isle") (k "Lʼisle");
  ()

let fix_filters () =
  let b = check bool in
  b "Allemagne" true (PlaceFix.ends_abroad "Mainz, Allemagne");
  b "Belgique" true (PlaceFix.ends_abroad "Gand (Belgique)");
  b "USA" true (PlaceFix.ends_abroad "Boston, Massachusetts, USA");
  b "Prusse" true (PlaceFix.ends_abroad "K\xC3\xB6nigsberg, Prusse");
  b "suisse" true (PlaceFix.ends_abroad "(Le Bourg) Gen\xC3\xA8ve, suisse");
  b "Manche" false (PlaceFix.ends_abroad "Granville, Manche");
  b "France" false (PlaceFix.ends_abroad "Granville (Manche), France");
  b "Martinique" false (PlaceFix.ends_abroad "Le Lamentin, Martinique");
  b "word" true (PlaceFix.has_word "pair" "Saint-Pair (Manche)");
  b "accents" true (PlaceFix.has_word "eglise" "[\xC3\x89glise] - Caen");
  (* exact: the accents count, not the case *)
  let exact = true in
  b "exact accents" false
    (PlaceFix.has_word ~exact "eglise" "[\xC3\x89glise] - Caen");
  b "exact case" true
    (PlaceFix.has_word ~exact "\xC3\xA9glise" "[\xC3\x89glise] - Caen");
  b "Berne" false (PlaceFix.has_word ~exact "Berne" "Bern\xC3\xA9 (Morbihan)");
  b "Berne 2" true (PlaceFix.has_word ~exact "Berne" "berne (Suisse)");
  b "Berne no accents" true
    (PlaceFix.has_word "Berne" "Bern\xC3\xA9 (Morbihan)");
  b "exact dist ignored" false
    (PlaceFix.has_word ~exact ~dist:2 "Granvile" "Granville, Manche");
  b "same town exact" false (PlaceFix.same_name ~exact "Berne" "Bern\xC3\xA9");
  b "same town" true (PlaceFix.same_name "Berne" "Bern\xC3\xA9");
  b "words" true (PlaceFix.has_word "rue x" "12, Rue X, Granville");
  b "part" false (PlaceFix.has_word "pair" "Saint-Paire (Manche)");
  b "empty" false (PlaceFix.has_word " " "Granville");
  (check string) "town" "Granville"
    (PlaceFix.town_of "La Haye, Granville (Manche)");
  (check string) "town suburb" "Granville"
    (PlaceFix.town_of "[Le Bourg] - Granville (Manche)");
  (check string) "town alone" "Granville"
    (PlaceFix.town_of "Granville (Manche)");
  b "apostrophe" true
    (PlaceFix.has_word "l'eglise" "[l\xE2\x80\x99\xC3\x89glise] - Caen");
  b "apostrophe 2" true
    (PlaceFix.has_word "l\xE2\x80\x99\xC3\xA9glise" "[L'Eglise] - Caen");
  b "modifier letter" true
    (PlaceFix.has_word "eglise" "[l\xCA\xBCEglise] - Caen");
  b "em dash" true (PlaceFix.has_word "pair" "Saint\xE2\x80\x94Pair");
  b "en dash" true (PlaceFix.has_word "saint-pair" "Saint\xE2\x80\x93Pair");
  b "same town" true (PlaceFix.same_name "Saint\xE2\x80\x93Pair" "saint pair");
  (* Levenshtein distance *)
  b "within 0" true (PlaceFix.within 0 "abc" "abc");
  b "within 1" true (PlaceFix.within 1 "granvile" "granville");
  b "within 1 no" false (PlaceFix.within 1 "granvil" "granville");
  b "within 2" true (PlaceFix.within 2 "granvil" "granville");
  b "dist 0" false (PlaceFix.has_word "granvile" "Granville, Manche");
  b "dist 1" true (PlaceFix.has_word ~dist:1 "granvile" "Granville, Manche");
  b "dist 1 accents" true
    (PlaceFix.has_word ~dist:1 "Coutance" "Coutances (Manche)");
  b "dist 2" true
    (PlaceFix.has_word ~dist:2 "cote d armour" "Plouha, C\xC3\xB4tes-d'Armor");
  b "space lost" true (PlaceFix.has_word ~dist:1 "saintpair" "Saint-Pair");
  b "short word exact" false (PlaceFix.has_word ~dist:2 "Lot" "Lit, Manche");
  b "below 8: 1 only" false
    (PlaceFix.has_word ~dist:2 "granvi" "Granville, Manche");
  b "town dist" true (PlaceFix.same_name ~dist:1 "Granville" "granvile");
  ()

let fix_term () =
  let edit t by s =
    match PlaceFix.term_edit t ~by with
    | Some e -> PlaceFix.edit_term e s
    | None -> None
  in
  let ok t by s expected =
    (check (option string)) s (Some expected) (edit t by s)
  and no t by s = (check (option string)) s None (edit t by s) in
  ok "St-Pair" "Saint-Pair-sur-Mer" "[Le Bourg] - St-Pair (Manche)"
    "[Le Bourg] - Saint-Pair-sur-Mer (Manche)";
  ok "50" "Manche" "Granville (50)" "Granville (Manche)";
  (* every occurrence *)
  ok "x" "y" "x, a x, x" "y, a y, y";
  (* commas, parentheses and spaces included *)
  ok ", C\xC3\xB4tes-d'Armor" " (C\xC3\xB4tes-du-Nord)"
    "Plouha, C\xC3\xB4tes-d'Armor" "Plouha (C\xC3\xB4tes-du-Nord)";
  ok "(Manche)" "(Calvados)" "Vire (Manche)" "Vire (Calvados)";
  no "(Manche)" "(Calvados)" "Vire, Manche";
  ok " (Le Bourg)" ", Le Bourg" "Saint-Pair (Le Bourg), Manche"
    "Saint-Pair, Le Bourg, Manche";
  ok ", France" "" "Granville, Manche, France" "Granville, Manche";
  (* the case ignored, the accents counted *)
  ok "manche" "Manche" "Granville, manche" "Granville, Manche";
  ok "berne" "Berne (Suisse)" "Berne" "Berne (Suisse)";
  no "berne" "Berne (Suisse)" "Bern\xC3\xA9";
  ok "\xC3\xA9glise" "\xC3\xA9glise" "[\xC3\x89glise] - Caen"
    "[\xC3\xA9glise] - Caen";
  no "Eglise" "\xC3\xA9glise" "[\xC3\xA9glise] - Caen";
  (* not inside a word *)
  no "Pair" "Paire" "Saint-Paire (Manche)";
  ok "Pair" "Pair-sur-Mer" "Saint\xE2\x80\x93Pair (Manche)"
    "Saint\xE2\x80\x93Pair-sur-Mer (Manche)";
  ok "Eglise" "\xC3\xA9glise" "[l\xE2\x80\x99Eglise] - Caen"
    "[l\xE2\x80\x99\xC3\xA9glise] - Caen";
  (* the double spaces and the spaces before a comma *)
  ok "Manche" "Manche" "Granville  ,  Manche" "Granville, Manche";
  ok "Le Bourg" "" "Le Bourg , Saint-Pair, Manche" ", Saint-Pair, Manche";
  no "Manche" "Manche" "Granville, Manche";
  no "  " "x" "Granville";
  no "" "x" "Granville";
  ()

let fix_geo () =
  let dep t = PlaceFix.departement t in
  let names n = List.sort compare (PlaceFixData.names_of_number n) in
  (check (option string)) "Manche" (Some "Manche") (dep "manche");
  (* the former departments of Geneweb_geo.FrenchDivisions *)
  (check (option string)) "Golo" (Some "Golo") (dep "Golo");
  (check (option string))
    "Basse-Alsace" (Some "Basse-Alsace") (dep "basse alsace");
  (check (option string)) "Mont-Blanc" (Some "Mont-Blanc") (dep "Mont-Blanc");
  (check (option string))
    "Seine-Inferieure" (Some "Seine-Inf\xC3\xA9rieure") (dep "Seine-Inferieure");
  (* Paris is mostly a town, the departments outside the borders are left out *)
  (check (option string)) "Paris" None (dep "Paris");
  (check (option string)) "Dyle" None (dep "Dyle");
  (* the numbers: the names in force since 1940, the old numbers *)
  (check (list string)) "49" [ "Maine-et-Loire" ] (names 49);
  (check (list string))
    "76"
    [ "Seine-Inf\xC3\xA9rieure"; "Seine-Maritime" ]
    (names 76);
  (check (list string)) "78" [ "Seine-et-Oise"; "Yvelines" ] (names 78);
  (check (list string)) "2A" [ "Corse-du-Sud" ] (names 201);
  (check (list string))
    "20"
    [ "Corse"; "Corse-du-Sud"; "Haute-Corse" ]
    (names 20);
  ()

let v =
  [
    ("place-normalize", [ test_case "Place normalize" `Quick normalize ]);
    ( "place-normalize-place",
      [ test_case "Place normalize_place ordering" `Quick normalize_place ] );
    ( "place-fold-long",
      [ test_case "Place fold_place_long ordering" `Quick fold_place_long ] );
    ( "place-split-suburb",
      [ test_case "Place split suburb" `Quick split_suburb ] );
    ("place-only-suburb", [ test_case "Place only suburb" `Quick only_suburb ]);
    ( "place-without-suburb",
      [ test_case "Place without suburb" `Quick without_suburb ] );
    ("place-of-input", [ test_case "Place of_input" `Quick of_input ]);
    ("place-compare", [ test_case "Place compare" `Quick compare_places ]);
    ( "place-components",
      [ test_case "Place components spans" `Quick components ] );
    ("place-terms", [ test_case "PlaceTerms of_places" `Quick of_places ]);
    ( "place-terms-summary",
      [ test_case "PlaceTerms summary = of_places" `Quick summary ] );
    ("place-groups", [ test_case "PlaceGroups of_places" `Quick groups ]);
    ( "place-clusters",
      [ test_case "PlaceTerms cluster_key and clusters" `Quick clusters ] );
    ( "place-fix",
      [
        test_case "PlaceFix dept_suffix" `Quick fix_dept;
        test_case "PlaceFix dept_info_last" `Quick fix_dept_info;
        test_case "PlaceFix dept_number" `Quick fix_dept_number;
        test_case "PlaceFix address" `Quick fix_address;
        test_case "PlaceFix saint" `Quick fix_saint;
        test_case "PlaceFix words" `Quick fix_words;
        test_case "PlaceFix commune" `Quick fix_commune;
        test_case "FrCommunes of_lines" `Quick fr_communes;
        test_case "PlaceFix filters" `Quick fix_filters;
        test_case "PlaceFix term" `Quick fix_term;
        test_case "PlaceFix spacing" `Quick fix_spacing;
        test_case "PlaceFix departments" `Quick fix_geo;
      ] );
    ( "place-search-key",
      [ test_case "Place search key, apostrophes" `Quick search_key ] );
    ( "place-rename",
      [
        test_case "PlaceRename rewrite" `Quick rename_rewrite;
        test_case "PlaceRename occurrence keys" `Quick rename_occurrence_key;
      ] );
  ]
