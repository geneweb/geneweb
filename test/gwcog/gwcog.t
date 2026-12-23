gwcog writes the table of the communes from the CSV files of INSEE and of La
Poste: an extract of those of 2026, with the columns read.

  $ mkdir cog
  $ cat > cog/v_commune_depuis_1943.csv <<'EOF'
  > "COM","LIBELLE","DATE_DEBUT","DATE_FIN"
  > "02166","Chartèves","1943-01-01","1974-10-01"
  > "02166","Chartèves","1978-01-01",""
  > "35213","Paramé","1943-01-01","1967-10-30"
  > "35288","Saint-Malo","1943-01-01",""
  > "45093","Chevilly","1943-01-01",""
  > "45117","Creusy","1943-01-01","1965-01-01"
  > "45313","Sougy","1943-01-01",""
  > "50129","Cherbourg","1943-01-01","2000-02-28"
  > "50129","Cherbourg-Octeville","2000-02-28","2016-01-01"
  > "50129","Cherbourg-en-Cotentin","2016-01-01",""
  > "75050","Nanterre","1943-01-01","1968-01-01"
  > "75101","Paris 1er Arrondissement","1943-01-01",""
  > "92050","Nanterre","1968-01-01",""
  > "97123","Saint-Barthélemy","1946-03-21","2007-02-23"
  > "97601","Acoua","2011-03-31",""
  > "74010","Annecy","1943-01-01",""
  > "74011","Annecy-le-Vieux","1943-01-01","2017-01-01"
  > EOF
  $ cat > cog/v_commune_2026.csv <<'EOF'
  > "TYPECOM","COM","LIBELLE"
  > "COM","02166","Chartèves"
  > "COMD","50129","Cherbourg-Octeville"
  > "COM","74010","Annecy"
  > "COMD","74010","Annecy"
  > "COMD","74011","Annecy-le-Vieux"
  > "ARM","75101","Paris 1er Arrondissement"
  > EOF
  $ cat > cog/v_mvt_commune_2026.csv <<'EOF'
  > "DATE_EFF","TYPECOM_AV","COM_AV","LIBELLE_AV","TYPECOM_AP","COM_AP","LIBELLE_AP"
  > "2017-01-01","COM","74011","Annecy-le-Vieux","COM","74010","Annecy"
  > "2016-01-01","COM","50129","Cherbourg-Octeville","COM","50129","Cherbourg-en-Cotentin"
  > "2000-02-28","COM","50129","Cherbourg","COM","50129","Cherbourg-Octeville"
  > "1974-10-01","COM","02166","Chartèves","COM","02524","Charmont-sur-Marne"
  > "1968-01-01","COM","75050","Nanterre","COM","92050","Nanterre"
  > "1967-10-30","COM","35213","Paramé","COM","35288","Saint-Malo"
  > "1965-01-01","COM","45117","Creusy","COM","45093","Chevilly"
  > "1965-01-01","COM","45117","Creusy","COM","45313","Sougy"
  > "1978-01-01","COM","02524","Charmont-sur-Marne","COM","02166","Chartèves"
  > "2016-01-01","COM","50129","Cherbourg-Octeville","COMD","50129","Cherbourg-Octeville"
  > EOF
  $ cat > cog/v_commune_outremer_depuis_1943.csv <<'EOF'
  > "COM_COMER","LIBELLE","DATE_DEBUT","DATE_FIN"
  > "91103","Bou-Saada (commune mixte)","1943-01-01","1962-07-05"
  > "97601","Acoua","2007-02-23","2011-03-31"
  > "97701","Saint-Barthélemy","2007-02-23",""
  > "98501","Acoua","1977-05-20","2007-02-23"
  > EOF
  $ cat > cog/v_tom_depuis_1943.csv <<'EOF'
  > "COMER","LIBELLE","DATE_DEBUT","DATE_FIN"
  > "95","Maroc","1943-01-01","1956-03-02"
  > "976","Mayotte","2007-02-23","2011-03-31"
  > "977","Saint-Barthélemy","2007-02-23",""
  > "98402","Comores","1943-01-01","1975-07-06"
  > "98402","Mayotte","1975-07-06","1977-05-20"
  > EOF
  $ cat > cog/019HexaSmal.csv <<'EOF'
  > #Code_commune_INSEE;Nom_de_la_commune;Code_postal;Ligne_5
  > 02166;CHARTEVES;02400;
  > 35288;ST MALO;35400;
  > 35288;ST MALO;35400;PARAME
  > 45093;CHEVILLY;45520;
  > 45313;SOUGY;45410;
  > 50129;CHERBOURG EN COTENTIN;50100;CHERBOURG
  > 50129;CHERBOURG EN COTENTIN;50110;TOURLAVILLE
  > 50129;CHERBOURG EN COTENTIN;50130;CHERBOURG
  > 50129;CHERBOURG EN COTENTIN;50130;OCTEVILLE
  > 74010;ANNECY;74000;
  > 74010;ANNECY;74600;SEYNOD
  > 74010;ANNECY;74940;ANNECY LE VIEUX
  > 75101;PARIS 01;75001;
  > 92050;NANTERRE;92000;
  > 97601;ACOUA;97630;
  > 97701;ST BARTHELEMY;97133;
  > EOF

Each name of a commune has its code, its postcodes, its dates and, when its
code is no longer used, the codes holding it today: Paramé is in Saint-Malo,
Creusy was shared, Nanterre changed codes with its department. A former commune
has the postcodes of the locality of its name (Annecy-le-Vieux, Cherbourg),
otherwise those of the commune holding it. Chartèves, re-established, has the
code of the commune which held it meanwhile. The date a name appeared is only
given by a movement. The names overseas are linked by their dates, those of
Mayotte merged across two files, and Algeria is left out.

  $ gwcog cog -o communes.tsv
  COG 2026: 19 names of communes, 10 in force
  $ grep '^[0-9]' communes.tsv | tr '\t' '|'
  02166|Chartèves|02400||1974-10-01|02524|I
  02166|Chartèves|02400|1978-01-01
  35213|Paramé|35400||1967-10-30|35288
  35288|Saint-Malo|35400
  45093|Chevilly|45520
  45117|Creusy|45410;45520||1965-01-01|45093;45313
  45313|Sougy|45410
  50129|Cherbourg|50100;50130||2000-02-28
  50129|Cherbourg-Octeville|50100;50110;50130|2000-02-28|2016-01-01||D
  50129|Cherbourg-en-Cotentin|50100;50110;50130|2016-01-01
  74010|Annecy|74000;74600;74940
  74011|Annecy-le-Vieux|74940||2017-01-01|74010|D
  75050|Nanterre|92000||1968-01-01|92050
  75101|Paris 1er|75001||||M
  92050|Nanterre|92000|1968-01-01
  97123|Saint-Barthélemy|97133||2007-02-23|97701
  97601|Acoua|97630
  97701|Saint-Barthélemy|97133
  98501|Acoua|97630||2007-02-23|97601

The departments come from FrenchDivisions, the overseas collectivities from
INSEE.

  $ grep -E '^D.(17|20|75|78|976|977).' communes.tsv | tr '\t' '|'
  D|17|Charente-Maritime|1941
  D|17|Charente-Inférieure|1790|1941
  D|20|Corse|1790|1793
  D|20|Corse|1811|1975
  D|75|Paris|1968
  D|75|Seine|1795|1967
  D|75|Paris|1790|1795
  D|78|Yvelines|1968
  D|78|Seine-et-Oise|1790|1967
  D|976|Mayotte|2011
  D|976|Mayotte|2007|2011
  D|977|Saint-Barthélemy|2007

The regions too, a region of 2016 starting after those merged into it.

  $ grep -E '^R.(17|20|57|75).' communes.tsv | tr '\t' '|'
  R|17|Nouvelle-Aquitaine|2016
  R|17|Poitou-Charentes||2015
  R|20|Corse|1970
  R|57|Grand Est|2016
  R|57|Lorraine||2015
  R|57|Alsace-Lorraine|1871|1918
  R|57|Elsaß-Lothringen|1871|1918
  R|75|Île-de-France

Without -o, the table goes to the standard output.

  $ gwcog cog 2> /dev/null | cmp - communes.tsv

A missing file or column is reported, and nothing is written.

  $ sed 's/"LIBELLE"/"NAME"/' cog/v_commune_depuis_1943.csv > names.csv
  $ mv names.csv cog/v_commune_depuis_1943.csv
  $ gwcog cog -o other.tsv
  gwcog: v_commune_depuis_1943.csv: no column LIBELLE
  [1]
  $ rm cog/v_mvt_commune_2026.csv
  $ gwcog cog -o other.tsv
  gwcog: cog: no file v_mvt_commune_<year>.csv
  [1]
  $ test -e other.tsv
  [1]
