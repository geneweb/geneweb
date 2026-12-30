The names of the base may carry their declensions ("Jan:g:Jana"): the pages
show them without, and the forms keep them.

  $ gwc -bd . ./declension.gw > /dev/null 2>&1
  $ page () { ./gwd-cgi.sh "b=declension&$1"; }

The persons of a surname, with or without declensions.

  $ page "m=N&t=A&v=Novák" | grep -oE '[?&]p=[a-z]+&n=novak(&oc=[0-9])?' | sed 's/^.//' | LC_ALL=C sort -u
  p=eva&n=novak
  p=jan&n=novak
  p=karel&n=novak
  p=petr&n=novak
  p=petr&n=novak&oc=1

The surnames of the places: only one Novák.

  $ page "m=PLACES&json=sn&g=$(seq 1 60 | tr '\n' ',')" | grep -oE '\["[^"]+"' | LC_ALL=C sort
  ["Dvořáková"
  ["Novák"
  ["Svobodová"

The form of the names of the children has the declensions; changing a number
keeps them.

  $ page "m=CHG_CHN&p=jan&n=novak" > children.html
  $ grep -oE 'name="c[0-9]+_(first_name|surname)"[^>]*value="[^"]*"' children.html | sed 's/name="\([^"]*\)".*value="\([^"]*\)"/\1=\2/' > fields
  $ sed 's/.*=//' fields
  Petr:g:Petra
  Novák:g:Nováka
  Eva:g:Evy
  Novák:g:Nováka
  $ hidden () { sed -n "s/.*name=\"$1\" value=\"\([^\"]*\)\".*/\1/p" "$2"; }
  $ child=$(sed -n 's/_first_name=Petr.*//p' fields)
  $ page "m=CHG_CHN_OK&ip=$(hidden ip children.html)&digest=$(hidden digest children.html)&$(tr '\n' '&' < fields)${child}_occ=3" > /dev/null
  $ gwu -bd . declension -o out.gw > /dev/null 2>&1
  $ grep -E '^- . (Petr|Eva)' out.gw
  - m Petr:g:Petra.3 1926 1990
  - f Eva:g:Evy 1928 1995
  - m Petr.1 #bp Brno

The search of possible duplicates shows the names without them.

  $ page "m=MRG_DUP&ip=$(hidden ip children.html)" | sed -n '/m=MRG_DUP&/d; s/.*<li><a href="[^"]*">\([^<]*\)<.*/\1/p'
  Jan.0 Novák

The merge of two persons proposes the names with their declensions.

  $ id () { page "m=CHG_CHN&$1" > id.html; hidden ip id.html; }
  $ jan=$(id "p=jan&n=novak")
  $ karel=$(id "p=karel&n=novak")
  $ page "m=MRG_IND&i=$jan&select=$karel" | grep -oE 'for="(first_name|surname)[12]">[^<]*'
  for="first_name1">Jan:g:Jana
  for="first_name2">Karel
  for="surname1">Novák:g:Nováka
  for="surname2">Novák
  $ page "m=MRG_IND_OK&i1=$jan&i2=$karel" > merge.html
  $ grep -oE 'name="(first_name|surname)"[^>]*value="[^"]*"' merge.html | sed 's/ .*value=/ /'
  name="first_name" "Jan:g:Jana"
  name="surname" "Novák:g:Nováka"

The merged person keeps them, and the links of the notes have none.

  $ page "m=MRG_MOD_IND_OK&i=$jan&i2=$karel&digest=$(hidden digest merge.html)&first_name=Jan:g:Jana&surname=Novák:g:Nováka&occ=0&image=&public_name=&occu=&notes=&src=&death=DontKnowIfDead&burial=UnknownBurial" > /dev/null
  $ gwu -bd . declension -o out.gw > /dev/null 2>&1
  $ grep -oE '^fam [^ ]+ [^ ]+|\[\[.*\]\]' out.gw
  fam Novák:g:Nováka Jan:g:Jana
  fam Novák:g:Nováka Jan:g:Jana
  [[Jan/Novák/0/x]]

The book of the surnames gives a declension to all the persons of a surname,
whose keys stay the same.

  $ entry=$(page "m=MOD_DATA&data=sn&s=Dv" | grep -o 'id="k[0-9]*"' | tr -dc '0-9')
  $ page "m=MOD_DATA_OK&ajax=1&data=sn&key=$entry&s=Dv&nx_input=Dvořáková:g:Dvořákové" | grep -o '"success":[a-z]*'
  "success":true
  $ page "p=anna&n=dvorakova" | grep -o '<title>[^<]*'
  <title>Anna Dvořáková

The change in place on the page of a person starts from the names with their
declensions.

  $ page "p=jan&n=novak" | grep -o 'data-updraw="[^"]*:g:[^"]*"' | LC_ALL=C sort -u
  data-updraw="Jan:g:Jana"
  data-updraw="Novák:g:Nováka"

The tool that checks the data does not take the declensions for errors.

  $ page "m=CHK_DATA&d_fn=1&d_sn=1&e_bc=1&e_sc=1" | grep -c 'class="err"'
  0
  [1]
