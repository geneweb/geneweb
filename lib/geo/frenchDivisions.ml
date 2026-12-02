type period = { since : int option; until : int option }
type name = { name : string; periods : period list }
type kind = Country | Region | Department

type entity = {
  id : string;
  kind : kind;
  names : name list;
  code : string option;
  successors : string list;
  children : entity list;
}

let n ?since ?until name =
  {
    name;
    periods =
      (match (since, until) with None, None -> [] | _ -> [ { since; until } ]);
  }

let ns name l =
  { name; periods = List.map (fun (since, until) -> { since; until }) l }

let named kind prefix ?code ?(successors = []) ?(former = []) ?(children = [])
    current =
  {
    id = (match code with Some c -> c | None -> prefix ^ current.name);
    kind;
    names = current :: former;
    code;
    successors;
    children;
  }

let dep ?since ?former code name =
  named Department "" ~code ?former (n ?since name)

let dep_name ?former code current = named Department "" ~code ?former current

let gone ?successors ?former ~since ~until name =
  named Department "d:" ?successors ?former (n ~since ~until name)

let gone_name ?successors current = named Department "d:" ?successors current
let fd since until l = List.map (fun s -> gone ~since ~until s) l

let region ?former current children =
  named Region "r:" ?former ~children current

let country name children = named Country "c:" ~children (n name)
let annexed = [ (Some 1790, Some 1871); (Some 1919, None) ]

let auvergne_rhone_alpes =
  region
    (n "Auvergne-Rhône-Alpes")
    [
      region (n ~until:2015 "Auvergne")
        [
          dep "03" "Allier";
          dep "15" "Cantal";
          dep "43" "Haute-Loire";
          dep "63" "Puy-de-Dôme";
        ];
      region
        (n ~until:2015 "Rhône-Alpes")
        [
          dep "01" "Ain";
          dep "07" "Ardèche";
          dep "26" "Drôme";
          dep "38" "Isère";
          dep ~since:1793 "42" "Loire";
          dep ~since:1793 "69" "Rhône";
          dep ~since:1860 "73" "Savoie";
          dep ~since:1860 "74" "Haute-Savoie";
          gone ~successors:[ "42"; "69" ] ~since:1790 ~until:1793
            "Rhône-et-Loire";
          gone ~successors:[ "73"; "74" ] ~since:1792 ~until:1815 "Mont-Blanc";
        ];
    ]

let bourgogne_franche_comte =
  region
    (n "Bourgogne-Franche-Comté")
    [
      region
        (n ~until:2015 "Bourgogne")
        [
          dep "21" "Côte-d'Or";
          dep "58" "Nièvre";
          dep "71" "Saône-et-Loire";
          dep "89" "Yonne";
        ];
      region
        (n ~until:2015 "Franche-Comté")
        [
          dep "25" "Doubs";
          dep "39" "Jura";
          dep "70" "Haute-Saône";
          dep ~since:1871 "90" "Territoire de Belfort";
        ];
    ]

let bretagne =
  region (n "Bretagne")
    [
      dep ~since:1990
        ~former:[ n ~since:1790 ~until:1990 "Côtes-du-Nord" ]
        "22" "Côtes-d'Armor";
      dep "29" "Finistère";
      dep "35" "Ille-et-Vilaine";
      dep "56" "Morbihan";
    ]

let centre_val_de_loire =
  region
    ~former:[ n ~until:2015 "Centre" ]
    (n ~since:2015 "Centre-Val de Loire")
    [
      dep "18" "Cher";
      dep "28" "Eure-et-Loir";
      dep "36" "Indre";
      dep "37" "Indre-et-Loire";
      dep "41" "Loir-et-Cher";
      dep "45" "Loiret";
    ]

let corse =
  region (n ~since:1970 "Corse")
    [
      gone_name ~successors:[ "2A"; "2B" ]
        (ns "Corse" [ (Some 1790, Some 1793); (Some 1811, Some 1975) ]);
      gone ~successors:[ "2B" ] ~since:1793 ~until:1811 "Golo";
      gone ~successors:[ "2A" ] ~since:1793 ~until:1811 "Liamone";
      dep ~since:1976 "2A" "Corse-du-Sud";
      dep ~since:1976 "2B" "Haute-Corse";
    ]

let grand_est =
  region (n "Grand Est")
    [
      region (n ~until:2015 "Alsace")
        [
          dep_name "67" (ns "Bas-Rhin" annexed);
          dep_name "68" (ns "Haut-Rhin" annexed);
        ];
      region
        ~former:[ n ~since:1871 ~until:1918 "Elsaß-Lothringen" ]
        (n ~since:1871 ~until:1918 "Alsace-Lorraine")
        [
          gone ~successors:[ "67" ]
            ~former:[ n ~since:1871 ~until:1918 "Basse-Alsace" ]
            ~since:1871 ~until:1918 "Unterelsass";
          gone ~successors:[ "68" ]
            ~former:[ n ~since:1871 ~until:1918 "Haute-Alsace" ]
            ~since:1871 ~until:1918 "Oberelsass";
          gone_name ~successors:[ "57" ]
            (ns "Lothringen" [ (Some 1871, Some 1918); (Some 1940, Some 1944) ]);
          gone ~successors:[ "67"; "68" ] ~since:1940 ~until:1944 "Elsass";
        ];
      region
        (n ~until:2015 "Champagne-Ardenne")
        [
          dep "08" "Ardennes";
          dep "10" "Aube";
          dep "51" "Marne";
          dep "52" "Haute-Marne";
        ];
      region (n ~until:2015 "Lorraine")
        [
          gone ~successors:[ "54"; "57" ] ~since:1790 ~until:1871 "Meurthe";
          dep ~since:1871 "54" "Meurthe-et-Moselle";
          dep "55" "Meuse";
          dep_name "57" (ns "Moselle" annexed);
          dep "88" "Vosges";
        ];
    ]

let hauts_de_france =
  region (n "Hauts-de-France")
    [
      region
        (n ~until:2015 "Nord-Pas-de-Calais")
        [ dep "59" "Nord"; dep "62" "Pas-de-Calais" ];
      region (n ~until:2015 "Picardie")
        [ dep "02" "Aisne"; dep "60" "Oise"; dep "80" "Somme" ];
    ]

let ile_de_france =
  region (n "Île-de-France")
    [
      dep ~since:1968 "75" "Paris";
      dep "77" "Seine-et-Marne";
      dep ~since:1968 "78" "Yvelines";
      dep ~since:1968 "91" "Essonne";
      dep ~since:1968 "92" "Hauts-de-Seine";
      dep ~since:1968 "93" "Seine-Saint-Denis";
      dep ~since:1968 "94" "Val-de-Marne";
      dep ~since:1968 "95" "Val-d'Oise";
      gone ~successors:[ "75"; "92"; "93"; "94" ]
        ~former:[ n ~since:1790 ~until:1795 "Paris" ]
        ~since:1795 ~until:1967 "Seine";
      gone
        ~successors:[ "78"; "91"; "92"; "93"; "94"; "95" ]
        ~since:1790 ~until:1967 "Seine-et-Oise";
    ]

let normandie =
  region (n "Normandie")
    [
      region
        (n ~until:2015 "Basse-Normandie")
        [ dep "14" "Calvados"; dep "50" "Manche"; dep "61" "Orne" ];
      region
        (n ~until:2015 "Haute-Normandie")
        [
          dep "27" "Eure";
          dep ~since:1955
            ~former:[ n ~since:1790 ~until:1955 "Seine-Inférieure" ]
            "76" "Seine-Maritime";
        ];
    ]

let nouvelle_aquitaine =
  region (n "Nouvelle-Aquitaine")
    [
      region
        (n ~until:2015 "Aquitaine")
        [
          dep "24" "Dordogne";
          dep_name "33"
            ~former:[ n ~since:1793 ~until:1795 "Bec-d'Ambès" ]
            (ns "Gironde" [ (Some 1790, Some 1793); (Some 1795, None) ]);
          dep "40" "Landes";
          dep "47" "Lot-et-Garonne";
          dep ~since:1969
            ~former:[ n ~since:1790 ~until:1969 "Basses-Pyrénées" ]
            "64" "Pyrénées-Atlantiques";
        ];
      region (n ~until:2015 "Limousin")
        [ dep "19" "Corrèze"; dep "23" "Creuse"; dep "87" "Haute-Vienne" ];
      region
        (n ~until:2015 "Poitou-Charentes")
        [
          dep "16" "Charente";
          dep ~since:1941
            ~former:[ n ~since:1790 ~until:1941 "Charente-Inférieure" ]
            "17" "Charente-Maritime";
          dep "79" "Deux-Sèvres";
          dep "86" "Vienne";
        ];
    ]

let occitanie =
  region (n "Occitanie")
    [
      region
        (n ~until:2015 "Languedoc-Roussillon")
        [
          dep "11" "Aude";
          dep "30" "Gard";
          dep "34" "Hérault";
          dep "48" "Lozère";
          dep "66" "Pyrénées-Orientales";
        ];
      region
        (n ~until:2015 "Midi-Pyrénées")
        [
          dep "09" "Ariège";
          dep "12" "Aveyron";
          dep "31" "Haute-Garonne";
          dep "32" "Gers";
          dep "46" "Lot";
          dep "65" "Hautes-Pyrénées";
          dep "81" "Tarn";
          dep ~since:1808 "82" "Tarn-et-Garonne";
        ];
    ]

let pays_de_la_loire =
  region (n "Pays de la Loire")
    [
      dep ~since:1957
        ~former:[ n ~since:1790 ~until:1957 "Loire-Inférieure" ]
        "44" "Loire-Atlantique";
      dep ~since:1791
        ~former:[ n ~since:1790 ~until:1791 "Mayenne-et-Loire" ]
        "49" "Maine-et-Loire";
      dep "53" "Mayenne";
      dep "72" "Sarthe";
      dep "85" "Vendée";
    ]

let provence_alpes_cote_d_azur =
  region
    ~former:
      [
        n ~since:1970 ~until:1976 "Provence-Côte d'Azur";
        n ~until:1970 "Provence-Côte d'Azur-Corse";
      ]
    (n ~since:1976 "Provence-Alpes-Côte d'Azur")
    [
      dep ~since:1970
        ~former:[ n ~since:1790 ~until:1970 "Basses-Alpes" ]
        "04" "Alpes-de-Haute-Provence";
      dep "05" "Hautes-Alpes";
      dep_name "06"
        (ns "Alpes-Maritimes" [ (Some 1793, Some 1814); (Some 1860, None) ]);
      dep "13" "Bouches-du-Rhône";
      dep "83" "Var";
      dep ~since:1793 "84" "Vaucluse";
    ]

let france =
  country "France"
    [
      auvergne_rhone_alpes;
      bourgogne_franche_comte;
      bretagne;
      centre_val_de_loire;
      corse;
      grand_est;
      hauts_de_france;
      ile_de_france;
      normandie;
      nouvelle_aquitaine;
      occitanie;
      pays_de_la_loire;
      provence_alpes_cote_d_azur;
    ]

let overseas =
  [
    dep ~since:1946 "971" "Guadeloupe";
    dep ~since:1946 "972" "Martinique";
    dep ~since:1946 "973" "Guyane";
    dep ~since:1946 "974" "La Réunion";
    dep ~since:2011 "976" "Mayotte";
    gone ~since:1976 ~until:1985 "Saint-Pierre-et-Miquelon";
  ]

let abroad =
  [
    country "Algérie"
      (List.concat
         [
           fd 1848 1962 [ "Alger"; "Constantine"; "Oran" ];
           fd 1955 1962 [ "Bône" ];
           fd 1957 1962
             [
               "Batna";
               "Médéa";
               "Mostaganem";
               "Oasis";
               "Orléansville";
               "Saoura";
               "Sétif";
               "Tiaret";
               "Tizi-Ouzou";
               "Tlemcen";
             ];
           fd 1958 1959 [ "Aumale"; "Bougie" ];
           fd 1958 1962 [ "Saïda" ];
         ]);
    country "Allemagne"
      (List.concat
         [
           fd 1797 1814 [ "Mont-Tonnerre"; "Rhin-et-Moselle"; "Roer"; "Sarre" ];
           fd 1811 1814
             [
               "Bouches-de-l'Elbe";
               "Bouches-du-Weser";
               "Ems-Oriental";
               "Ems-Supérieur";
               "Lippe";
             ];
         ]);
    country "Belgique"
      (fd 1795 1814
         [
           "Deux-Nèthes";
           "Dyle";
           "Escaut";
           "Jemmapes";
           "Lys";
           "Ourthe";
           "Sambre-et-Meuse";
         ]);
    country "Espagne"
      (fd 1812 1814 [ "Bouches-de-l'Èbre"; "Montserrat"; "Sègre"; "Ter" ]);
    country "Grèce" (fd 1797 1799 [ "Corcyre"; "Ithaque"; "Mer-Égée" ]);
    country "Italie"
      (List.concat
         [
           fd 1802 1814 [ "Doire"; "Marengo" ];
           [
             gone
               ~former:[ n ~since:1802 ~until:1802 "Éridan" ]
               ~since:1802 ~until:1814 "Pô";
           ];
           fd 1802 1814 [ "Sésia"; "Stura" ];
           fd 1802 1805 [ "Tanaro" ];
           fd 1805 1814 [ "Apennins"; "Gênes"; "Montenotte" ];
           fd 1808 1814 [ "Arno"; "Méditerranée"; "Ombrone"; "Taro" ];
           [
             gone
               ~former:[ n ~since:1809 ~until:1810 "Tibre" ]
               ~since:1810 ~until:1814 "Rome";
           ];
           fd 1809 1814 [ "Trasimène" ];
         ]);
    country "Luxembourg" (fd 1795 1814 [ "Forêts" ]);
    country "Pays-Bas"
      (List.concat
         [
           fd 1795 1814 [ "Meuse-Inférieure" ];
           fd 1810 1814 [ "Bouches-de-l'Escaut"; "Bouches-du-Rhin" ];
           fd 1811 1814
             [
               "Bouches-de-la-Meuse";
               "Bouches-de-l'Yssel";
               "Ems-Occidental";
               "Frise";
               "Yssel-Supérieur";
               "Zuyderzée";
             ];
         ]);
    country "Suisse"
      (List.concat
         [
           fd 1793 1800 [ "Mont-Terrible" ];
           fd 1798 1814 [ "Léman" ];
           fd 1810 1814 [ "Simplon" ];
         ]);
  ]
