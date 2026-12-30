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
