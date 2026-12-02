(* The word lists of the bulk corrections of places ({!PlaceFix}). *)

(* other spellings whose key differs from the official one *)
let aliases = [ ("Réunion", "La Réunion") ]

(* terms above a department: a last term after the department that is one
   of them is no information on the place, as in "Saint-Pair, Manche,
   France" *)
let other_levels =
  [
    "France";
    "Europe";
    "Royaume de France";
    (* overseas: the overseas departments themselves are departments *)
    "Départements d'outre-mer";
    "Département d'outre-mer";
    "Territoires d'outre-mer";
    "Collectivités d'outre-mer";
    "Outre-mer";
    "France d'outre-mer";
    "DOM";
    "TOM";
    "DOM-TOM";
    "DROM";
    "COM";
    "Antilles";
    "Antilles françaises";
    "Petites Antilles";
    "Caraïbes";
    "Indes occidentales";
    "Océan Indien";
    "Mascareignes";
    "Île Bourbon";
    "Île de la Réunion";
    "Réunion";
    "Saint-Pierre-et-Miquelon";
    "Saint-Barthélemy";
    "Wallis-et-Futuna";
    "Polynésie française";
    "Nouvelle-Calédonie";
    "Terres australes et antarctiques françaises";
    (* abbreviations of regions *)
    "PACA";
    (* provinces *)
    "Angoumois";
    "Anjou";
    "Artois";
    "Aunis";
    "Béarn";
    "Berry";
    "Bourbonnais";
    "Champagne";
    "Dauphiné";
    "Flandre";
    "Foix";
    "Gascogne";
    "Guyenne";
    "Languedoc";
    "Lyonnais";
    "Maine";
    "Marche";
    "Nivernais";
    "Orléanais";
    "Poitou";
    "Provence";
    "Roussillon";
    "Saintonge";
    "Touraine";
  ]

(* the first words of a street, after its number *)
let road_words =
  [
    "rue";
    "avenue";
    "av.";
    "boulevard";
    "bd";
    "place";
    "impasse";
    "allée";
    "chemin";
    "quai";
    "route";
    "cours";
    "passage";
    "square";
    "ruelle";
    "sentier";
    "cité";
    "villa";
    "faubourg";
    "rond-point";
    "chaussée";
    "promenade";
    "esplanade";
    "carrefour";
  ]

(* the first words of a parish or a church *)
let church_words = [ "paroisse"; "église"; "chapelle" ]

(* English-speaking countries and their parts: "St" followed by a space is
   there "Street" (or an official "St Helier"), not to be expanded *)
let english =
  [
    "England";
    "Angleterre";
    "Scotland";
    "Écosse";
    "Wales";
    "Pays de Galles";
    "Northern Ireland";
    "Irlande du Nord";
    "Ireland";
    "Irlande";
    "Eire";
    "United Kingdom";
    "Royaume-Uni";
    "UK";
    "Great Britain";
    "Grande-Bretagne";
    "Jersey";
    "Guernsey";
    "Guernesey";
    "Isle of Man";
    "Île de Man";
    "United States";
    "United States of America";
    "États-Unis";
    "États-Unis d'Amérique";
    "USA";
    "US";
    "Canada";
    "Australia";
    "Australie";
    "New Zealand";
    "Nouvelle-Zélande";
    "South Africa";
    "Afrique du Sud";
    "Ontario";
    "British Columbia";
    "Colombie-Britannique";
    "Alberta";
    "Manitoba";
    "Saskatchewan";
    "Nova Scotia";
    "Nouvelle-Écosse";
    "Newfoundland";
    "Terre-Neuve";
    (* United States *)
    "Alabama";
    "Alaska";
    "Arizona";
    "Arkansas";
    "California";
    "Californie";
    "Colorado";
    "Connecticut";
    "Delaware";
    "Florida";
    "Floride";
    "Georgia";
    "Hawaii";
    "Idaho";
    "Illinois";
    "Indiana";
    "Iowa";
    "Kansas";
    "Kentucky";
    "Louisiana";
    "Maine";
    "Maryland";
    "Massachusetts";
    "Michigan";
    "Minnesota";
    "Mississippi";
    "Missouri";
    "Montana";
    "Nebraska";
    "Nevada";
    "New Hampshire";
    "New Jersey";
    "New Mexico";
    "New York";
    "North Carolina";
    "Caroline du Nord";
    "North Dakota";
    "Ohio";
    "Oklahoma";
    "Oregon";
    "Pennsylvania";
    "Pennsylvanie";
    "Rhode Island";
    "South Carolina";
    "Caroline du Sud";
    "South Dakota";
    "Tennessee";
    "Texas";
    "Utah";
    "Vermont";
    "Virginia";
    "Virginie";
    "Washington";
    "West Virginia";
    "Wisconsin";
    "Wyoming";
  ]

(* French-speaking parts of English-speaking countries *)
let french_parts = [ "Québec"; "Nouveau-Brunswick"; "New Brunswick" ]

(* common words of a suburb, in their right spelling *)
let suburb_words =
  [
    "allée";
    "ambulance";
    "abbaye";
    "abbatiale";
    "arrondissement";
    "asile";
    "avenue";
    "basilique";
    "boulevard";
    "bourg";
    "canton";
    "caveau";
    "cense";
    "caserne";
    "cathédrale";
    "centre";
    "chapelle";
    "château";
    "chœur";
    "cimetière";
    "clinique";
    "collège";
    "collégiale";
    "couvent";
    "crématorium";
    "diocèse";
    "domaine";
    "école";
    "église";
    "évêché";
    "ferme";
    "fort";
    "gare";
    "hameau";
    "habitation";
    "hôpital";
    "hospice";
    "hôtel";
    "logis";
    "maison";
    "manoir";
    "manufacture";
    "monastère";
    "métairie";
    "moulin";
    "nécropole";
    "oratoire";
    "orphelinat";
    "palais";
    "paroisse";
    "parc";
    "pavillon";
    "pensionnat";
    "pont";
    "port";
    "place";
    "presbytère";
    "prieuré";
    "quai";
    "quartier";
    "résidence";
    "rue";
    "sanatorium";
    "section";
    "séminaire";
    "sépulture";
    "synagogue";
    "temple";
    "tombe";
    "université";
    "usine";
    "villa";
    "village";
  ]

(* foreign countries, current and former, in French and English: a place
   ending with one of them is not corrected *)
let foreign_countries =
  [
    "Afghanistan";
    "Afrique du Sud";
    "South Africa";
    "Albanie";
    "Albania";
    "Algérie";
    "Algeria";
    "Allemagne";
    "Germany";
    "Andorre";
    "Andorra";
    "Angola";
    "Arabie saoudite";
    "Saudi Arabia";
    "Argentine";
    "Argentina";
    "Arménie";
    "Armenia";
    "Australie";
    "Australia";
    "Autriche";
    "Austria";
    "Azerbaïdjan";
    "Azerbaijan";
    "Bahamas";
    "Belgique";
    "Belgium";
    "Bénin";
    "Benin";
    "Biélorussie";
    "Belarus";
    "Bolivie";
    "Bolivia";
    "Bosnie-Herzégovine";
    "Bosnia and Herzegovina";
    "Brésil";
    "Brazil";
    "Bulgarie";
    "Bulgaria";
    "Burkina Faso";
    "Cambodge";
    "Cambodia";
    "Cameroun";
    "Cameroon";
    "Canada";
    "Chili";
    "Chile";
    "Chine";
    "China";
    "Chypre";
    "Cyprus";
    "Colombie";
    "Colombia";
    "Comores";
    "Comoros";
    "Congo";
    "Corée";
    "Korea";
    "Côte d'Ivoire";
    "Ivory Coast";
    "Croatie";
    "Croatia";
    "Cuba";
    "Danemark";
    "Denmark";
    "Djibouti";
    "Égypte";
    "Egypt";
    "Équateur";
    "Ecuador";
    "Espagne";
    "Spain";
    "Estonie";
    "Estonia";
    "États-Unis";
    "États-Unis d'Amérique";
    "United States";
    "United States of America";
    "USA";
    "Éthiopie";
    "Ethiopia";
    "Finlande";
    "Finland";
    "Gabon";
    "Géorgie";
    "Grèce";
    "Greece";
    "Guatemala";
    "Guinée";
    "Guinea";
    "Haïti";
    "Haiti";
    "Honduras";
    "Hongrie";
    "Hungary";
    "Inde";
    "India";
    "Indochine";
    "Indonésie";
    "Indonesia";
    "Irak";
    "Iraq";
    "Iran";
    "Irlande";
    "Ireland";
    "Islande";
    "Iceland";
    "Israël";
    "Israel";
    "Italie";
    "Italy";
    "Japon";
    "Japan";
    "Jordanie";
    "Jordan";
    "Kazakhstan";
    "Kenya";
    "Laos";
    "Lettonie";
    "Latvia";
    "Liban";
    "Lebanon";
    "Liberia";
    "Libye";
    "Libya";
    "Liechtenstein";
    "Lituanie";
    "Lithuania";
    "Luxembourg";
    "Madagascar";
    "Malaisie";
    "Malaysia";
    "Mali";
    "Malte";
    "Malta";
    "Maroc";
    "Morocco";
    "Maurice";
    "Mauritius";
    "Mauritanie";
    "Mauritania";
    "Mexique";
    "Mexico";
    "Moldavie";
    "Moldova";
    "Monaco";
    "Mongolie";
    "Mongolia";
    "Monténégro";
    "Montenegro";
    "Mozambique";
    "Népal";
    "Nepal";
    "Nicaragua";
    "Niger";
    "Nigeria";
    "Norvège";
    "Norway";
    "Nouvelle-Zélande";
    "New Zealand";
    "Pakistan";
    "Panama";
    "Paraguay";
    "Pays-Bas";
    "Netherlands";
    "Hollande";
    "Holland";
    "Pérou";
    "Peru";
    "Philippines";
    "Pologne";
    "Poland";
    "Portugal";
    "Québec";
    "Quebec";
    "République dominicaine";
    "Dominican Republic";
    "République tchèque";
    "Czech Republic";
    "Tchéquie";
    "Czechia";
    "Roumanie";
    "Romania";
    "Royaume-Uni";
    "United Kingdom";
    "UK";
    "Grande-Bretagne";
    "Great Britain";
    "Angleterre";
    "England";
    "Écosse";
    "Scotland";
    "Pays de Galles";
    "Wales";
    "Irlande du Nord";
    "Northern Ireland";
    "Jersey";
    "Guernesey";
    "Guernsey";
    "Russie";
    "Russia";
    "Rwanda";
    "Saint-Marin";
    "San Marino";
    "Sénégal";
    "Senegal";
    "Serbie";
    "Serbia";
    "Singapour";
    "Singapore";
    "Slovaquie";
    "Slovakia";
    "Slovénie";
    "Slovenia";
    "Somalie";
    "Somalia";
    "Soudan";
    "Sudan";
    "Suède";
    "Sweden";
    "Suisse";
    "Switzerland";
    "Syrie";
    "Syria";
    "Tanzanie";
    "Tanzania";
    "Tchad";
    "Chad";
    "Thaïlande";
    "Thailand";
    "Togo";
    "Tunisie";
    "Tunisia";
    "Turquie";
    "Turkey";
    "Ukraine";
    "Uruguay";
    "Vatican";
    "Venezuela";
    "Viêt Nam";
    "Vietnam";
    "Yémen";
    "Yemen";
    "Zambie";
    "Zambia";
    "Zimbabwe";
    (* former *)
    "Autriche-Hongrie";
    "Austria-Hungary";
    "Bohême";
    "Bohemia";
    "Prusse";
    "Prussia";
    "Bavière";
    "Bavaria";
    "Saxe";
    "Saxony";
    "Empire ottoman";
    "Ottoman Empire";
    "URSS";
    "USSR";
    "Union soviétique";
    "Soviet Union";
    "Yougoslavie";
    "Yugoslavia";
    "Tchécoslovaquie";
    "Czechoslovakia";
    "Royaume de Sardaigne";
    "Piémont";
    "Piedmont";
    "Royaume de Naples";
    "États pontificaux";
    "Pays-Bas autrichiens";
    "Saint-Empire";
    "Saint-Domingue";
    "Nouvelle-France";
    "Louisiane";
  ]

(* ---- departments and regions, from Geneweb_geo.FrenchDivisions ---- *)

module Divisions = Geneweb_geo.FrenchDivisions

(* every division of metropolitan France and overseas, the divisions
   outside today's borders left out *)
let divisions =
  lazy
    (let rec walk acc (e : Divisions.entity) =
       List.fold_left walk (e :: acc) e.children
     in
     List.rev (List.fold_left walk [] (Divisions.france :: Divisions.overseas)))

let names_of (e : Divisions.entity) =
  List.map (fun (n : Divisions.name) -> n.name) e.names

(* Paris is mostly a town in the places *)
let not_departments = [ "Paris" ]

let departments =
  lazy
    (Lazy.force divisions
    |> List.concat_map (fun (e : Divisions.entity) ->
        match e.kind with Department -> names_of e | Region | Country -> [])
    |> List.filter (fun n -> not (List.mem n not_departments))
    |> List.sort_uniq compare)

let regions =
  lazy
    (Lazy.force divisions
    |> List.concat_map (fun (e : Divisions.entity) ->
        match e.kind with Region -> names_of e | Department | Country -> [])
    |> List.sort_uniq compare)

(* the numbers departments had before the current codes *)
let old_numbers =
  [
    (20, [ "Corse"; "Corse-du-Sud"; "Haute-Corse" ]);
    (75, [ "Seine" ]);
    (78, [ "Seine-et-Oise" ]);
  ]

let names_of_number n =
  let code =
    match n with 201 -> "2A" | 202 -> "2B" | n -> Printf.sprintf "%02d" n
  in
  (* the names still in force when the departments got numbers: none before
     1940 *)
  let numbered_era (n : Divisions.name) =
    n.periods = []
    || List.exists
         (fun (p : Divisions.period) ->
           match p.until with None -> true | Some y -> y >= 1940)
         n.periods
  in
  let current =
    Lazy.force divisions
    |> List.concat_map (fun (e : Divisions.entity) ->
        match (e.kind, e.code) with
        | Department, Some c when c = code ->
            List.filter_map
              (fun (n : Divisions.name) ->
                if numbered_era n then Some n.name else None)
              e.names
        | (Department | Region | Country), _ -> [])
  in
  let old = Option.value ~default:[] (List.assoc_opt n old_numbers) in
  List.filter
    (fun d -> not (List.mem d not_departments))
    (current @ List.filter (fun d -> not (List.mem d current)) old)
