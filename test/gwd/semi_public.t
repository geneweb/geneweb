A base with semi-public friends: Ami, Semi and Jean.1 have a consent file, the
others none. Pere and Pub are public.

  $ year=$(date +%Y)
  $ mkdir rgpd && touch rgpd/ami.0.oui.pdf rgpd/semi.0.zed.pdf rgpd/jean.1.dup.pdf
  $ cat > base.gw <<EOT
  > encoding: utf-8
  > gwplus 2
  > 
  > fam Oui Ami 1980 +2005 Non Autre 1981
  > 
  > fam Zed Pere #apubl 1950 + Truc Mere 1952 #bp Cachan
  > beg
  > - m Semi #src SRCSEMI 1985
  > - m Tiers #src SRCTIERS 1986
  > - m Pub #apubl 1987
  > - m Bebe $year
  > end
  > 
  > fam Zed Pub + Capet Rose
  > 
  > fam Zed Neo +$year Zed Nea
  > 
  > fam Dup Jean + ? ?
  > 
  > fam Dup Jean.1 0 + ? ?
  > 
  > fam Dup Jean.2 #apriv + ? ?
  > 
  > fam Dup Paul + ? ?
  > 
  > fam Dup Paul.1 + ? ?
  > 
  > fam Dup Marc + ? ?
  > 
  > fam Dup Marc.1 #apriv + ? ?
  > 
  > fam Dup Luc #apubl + ? ?
  > 
  > fam Dup Luc.1 #apriv + ? ?
  > EOT
  $ gwc -bd . -rgpd rgpd base.gw > /dev/null 2>&1
  $ echo 'hg:secret' > wizards.auth
  $ cat > friends.auth <<EOT
  > ami:a:Ami|ami.0+oui
  > autre:b:Autre|autre.0+non
  > EOT
  $ cat >> base.gwf <<EOT
  > semi_public=yes
  > access_by_key=yes
  > wizard_passwd_file=wizards.auth
  > friend_passwd_file=friends.auth
  > EOT

  $ page () { ./gwd-cgi.sh "b=base&w=$1&$2" | tail -n +2; }
  $ seen () { page "$1" "p=$2&n=zed" | grep -o "<title>[^<]*\|SRC$3\|$4" | sort -u; }

A friend who has given consent sees all of another one, but only the names and
the sources of the others. Another friend sees only the names.

  $ seen ami:a semi SEMI 1985
  1985
  <title>Semi Zed
  SRCSEMI
  $ seen ami:a tiers TIERS 1986
  <title>Tiers Zed
  SRCTIERS
  $ seen autre:b semi SEMI 1985
  <title>Semi Zed
  $ seen "" semi SEMI 1985
  <title>hidden first name hidden surname

The lists of the latest events also show to all the friends the persons whose
event is of the last twelve months, the other lists do not.

  $ list () { page "$1" "m=$2" | grep -o '>[A-Z][a-z]* \(Zed\|Oui\|Non\)</a>' | sort -u; }
  $ list ami:a LB
  >Ami Oui</a>
  >Bebe Zed</a>
  >Pere Zed</a>
  >Pub Zed</a>
  >Semi Zed</a>
  $ list autre:b LB
  >Autre Non</a>
  >Bebe Zed</a>
  >Pere Zed</a>
  >Pub Zed</a>
  $ list "" LB
  >Pere Zed</a>
  >Pub Zed</a>
  $ list autre:b LM
  >Nea Zed</a>
  >Neo Zed</a>
  $ list "" LM
  $ list autre:b "OA&lim=100"
  >Autre Non</a>
  >Pere Zed</a>
  >Pub Zed</a>

A visitor does not find the names of the living persons in the pages of a public
one of their family, nor in the links and the data of these pages, nor with the
person picker. A friend finds them.

  $ index () { page hg:secret "p=$1&n=$2" | grep -o 'iper: "[0-9]*' | cut -d '"' -f 2; }
  $ pere=$(index pere zed) tiers=$(index tiers zed)
  $ cat > family <<EOT
  > person p=pere&n=zed
  > cousins m=C&p=pere&n=zed
  > matrix m=RM&i1=$pere&i2=$tiers
  > picker m=PNOC_LOOKUP&q=zed/tiers
  > key m=PNOC_LOOKUP&exact=1&fn=tiers&sn=zed&oc=0
  > EOT
  $ names () {
  >   while read -r tool q; do
  >     echo "$tool:" $(page "$1" "$q" < /dev/null | grep -oiwE "$2" | tr 'A-Z' 'a-z' | sort -u)
  >   done
  > }
  $ names "" 'tiers|bebe|mere|truc|cachan' < family
  person:
  cousins:
  matrix:
  picker:
  key:
  $ names autre:b tiers < family
  person: tiers
  cousins: tiers
  matrix: tiers
  picker: tiers
  key: tiers
  $ page "" "m=P&v=tiers" | grep -ow Zed
  [1]

Same thing for the indexes and the trees of the descendants, and for the lists
of the surnames of the ancestors.

  $ cat > lists <<EOT
  > index m=D&t=G&v=3&p=pere&n=zed
  > spouses m=D&t=C&v=3&p=pere&n=zed
  > numbers m=D&t=N&v=3&p=pere&n=zed
  > tree m=D&t=T&v=3&p=pere&n=zed
  > branches m=A&t=F&v=5&p=pub&n=zed
  > places m=A&t=E&v=5&p=pub&n=zed
  > EOT
  $ names "" 'tiers|bebe|mere|truc|cachan|capet' < lists
  index:
  spouses:
  numbers:
  tree:
  branches:
  places:
  $ grep -v '^numbers\|^tree' lists > short; names autre:b 'tiers|capet|truc|cachan' < short
  index: tiers
  spouses: capet
  branches: truc
  places: truc
  $ grep '^places' lists > short; names hg:secret 'truc|cachan' < short
  places: cachan truc

The change of a part of the key of a semi-public person has to be confirmed. The
other fields and persons need no confirmation.

  $ semi=$(index semi zed)
  $ answer () { page hg:secret "m=UPD&$1" | grep -o '"success":[a-z]*\|"confirm":".\{30\}'; }
  $ answer "i=$semi&surname=Zud"
  "success":false
  "confirm":"This person has given consent 
  $ answer "i=$semi&occ=3"
  "success":false
  "confirm":"This person has given consent 
  $ answer "i=$semi&public_name=Sam"
  "success":true
  $ answer "i=$tiers&first_name=Tim"
  "success":true
  $ answer "i=$semi&surname=Zud&confirm=on"
  "success":true

The form of the names of the children and the one of the person warn about it.

  $ page hg:secret "m=CHG_CHN&p=pere&n=zed" | grep -c 'alert alert-warning my-2'
  1
  $ page hg:secret "m=MOD_IND&i=$semi" | grep -o 'role="alert">This person.\{30\}'
  role="alert">This person has given consent (SemiPublic

The books of first names and surnames list the semi-public persons renamed, and
ask to validate again. A change that renames none of them is done at once.

  $ entry () { page hg:secret "m=MOD_DATA&data=$1&s=$2" | grep -o 'id="k[0-9]*"' | tr -dc '0-9'; }
  $ change () { page hg:secret "m=MOD_DATA_OK&ajax=1&data=$1&key=$(entry $1 $2)&s=$2&nx_input=$3$4" | grep -o '"success":[a-z]*\|"name":"[^"]*"'; }
  $ change sn Zud Zod
  "success":false
  "name":"Semi.0 Zud"
  $ change fn Sem Simon
  "success":false
  "name":"Semi.0 Zud"
  $ change sn Zed Zad
  "success":true
  $ page hg:secret "i=$semi" | grep -o '<title>[^<]*'
  <title>Sam Zud
  $ change sn Zud Zod "&confirm=on"
  "success":true
  $ page hg:secret "i=$semi" | grep -o '<title>[^<]*'
  <title>Sam Zod

The tool that checks the data applies its corrections at once: it tells which
persons are concerned.

  $ page hg:secret "m=CHK_DATA_OK&ajax=1&d=sn&k=$(entry sn Zod)&s=Zod&s2=Zyd" | grep -o '"success":[a-z]*\|renamed: [0-9]*\|Semi.0 Zod'
  "success":true
  renamed: 1
  Semi.0 Zod

A change of case or accents keeps the key: nothing to confirm.

  $ answer "i=$semi&surname=ZYD"
  "success":true

Two persons without contradictory data are merged at once, unless a semi-public
access would be lost: the form is shown, with a warning.

  $ at () { page hg:secret "p=$1&n=dup&oc=$2" | grep -o 'iper: "[0-9]*' | cut -d '"' -f 2; }
  $ merge () { page hg:secret "m=MRG_IND&i=$1&i2=$2" | grep -o 'Merge done\|role="alert"><strong>[^<]*\|value="MRG_IND_OK"' | sort -u; }
  $ jean=$(at jean 0) jean1=$(at jean 1) paul=$(at paul 0) paul1=$(at paul 1)
  $ merge $jean $jean1
  role="alert"><strong>Jean.1 Dup
  value="MRG_IND_OK"
  $ merge $jean1 $(at jean 2)
  role="alert"><strong>Jean.1 Dup
  value="MRG_IND_OK"
  $ merge $paul $paul1
  Merge done

A private person stays so when merged, and is not merged with a public one
without the form.

  $ access () { grep -o 'value="[A-Za-z]*" id="[A-Za-z]*" checked' | cut -d '"' -f 2; }
  $ marc=$(at marc 0) luc=$(at luc 0) luc1=$(at luc 1)
  $ merge $marc $(at marc 1)
  Merge done
  $ page hg:secret "m=MOD_IND&i=$marc" | access
  Private
  $ merge $luc $luc1
  value="MRG_IND_OK"
  $ page hg:secret "m=MRG_IND_OK&i1=$luc&i2=$luc1" | access
  Private
