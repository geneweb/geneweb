The books of names, places, sources… (m=MOD_DATA).

  $ page () { ./gwd-cgi.sh "b=$1&m=$2"; }
  $ key () { page $1 "$2" | grep -o 'id="k[0-9]*"' | tr -dc '0-9'; }

A surname with a particle is in the page of its name without it: the list of its
persons links to this page, and a correction longer than the prefix only by its
particle is done.

  $ cat > foy.gw <<EOT
  > encoding: utf-8
  > 
  > fam de_Foy Jean + Roux Anne
  > beg
  > - h Paul
  > end
  > EOT
  $ gwc -bd . foy.gw > /dev/null 2>&1
  $ page foy "MOD_DATA&data=sn&s=Foy" | grep -o 'data-entry="[^"]*"'
  data-entry="Foy (de)"
  $ foy=$(key foy "MOD_DATA&data=sn&s=Foy")
  $ page foy "L&data=sn&key=$foy" | grep -oE 'MOD_DATA&data=sn&key=[0-9]+&s=[^"]*' | sed 's/key=[0-9]*/key/'
  MOD_DATA&data=sn&key&s=Foy
  $ page foy "MOD_DATA_OK&ajax=1&data=sn&key=$foy&s=Foy&nx_input=de+Ay" | grep -oE '"success":[a-z]*|&s=[^#]*#'
  "success":true
  &s=Ay#

The entries are grouped by the letters of the alphabet of the language, at any
depth: É, é and E are the same letter, Œ is O then E.

  $ base () {
  >   printf 'encoding: utf-8\n\nfam Cavry Jean + Minne Anne\nbeg\n'
  >   n=0
  >   for place in "$@"; do n=$((n + 1)); echo "- h Paul.$n 1830 #bp $place"; done
  >   echo end
  > }
  $ base Béziers Beziers Brest Étampes Etampes Évreux Épinal évron Œting Orléans > places.gw
  $ gwc -bd . places.gw > /dev/null 2>&1
  $ echo "book_max_results=5" >> places.gwf
  $ groups () { page $1 "MOD_DATA&data=place&$2" | grep -oE 'aria-label="[0-9]+ [a-z ]+ “[^”]+”"' | sed 's/[^0-9]*\([0-9]*\).*“\(.*\)”"/\2 \1/'; }
  $ entries () { page $1 "MOD_DATA&data=place&$2" | grep -o 'data-entry="[^"]*"' | cut -d '"' -f 2; }
  $ groups places s=
  B 3
  E 5
  O 2
  $ groups places s=E
  Ep 1
  Et 2
  Ev 2
  $ entries places s=Et
  Etampes
  Étampes
  $ entries places s=B
  Beziers
  Béziers
  Brest
  $ groups places s=O
  Oe 1
  Or 1

The links with an accent open the same pages, those of a range of groups too.

  $ groups places s=É
  Ep 1
  Et 2
  Ev 2
  $ entries places "s=É&from=Ép&to=ét"
  Épinal
  Etampes
  Étampes
  $ page places "MOD_DATA&data=place&s=étam" | grep -oE 'data=place&s=[^"&]*">[^<]*</a>'
  data=place&s=E">E</a>
  data=place&s=Et">Et</a>
  data=place&s=Eta">Eta</a>

An entry corrected takes its place in its group.

  $ evron=$(key places "MOD_DATA&data=place&s=évro")
  $ page places "MOD_DATA_OK&ajax=1&data=place&key=$evron&s=év&nx_input=Évron" | grep -oE '"success":[a-z]*|"ini":"[^"]*"|&s=[^#]*#'
  "success":true
  "ini":"Evr"
  &s=Ev#
  $ entries places s=ev
  Évreux
  Évron

With split=on, the accents and the case are kept apart, as the entries are
written; the links and the corrections stay in this view.

  $ groups places "s=&split=on"
  B 3
  E 1
  É 4
  O 1
  Œ 1
  $ entries places "s=É&split=on"
  Épinal
  Étampes
  Évreux
  Évron
  $ groups places "s=É&split=on"
  Ép 1
  Ét 1
  Év 2
  $ entries places "s=et&split=on"
  $ page places "MOD_DATA&data=place&s=Eta&split=on" | grep -oE 'data=place&s=[^">]*">[^<]*</a>'
  data=place&s=E&split=on">E</a>
  data=place&s=Et&split=on">Et</a>
  $ evron=$(key places "MOD_DATA&data=place&s=Évro&split=on")
  $ page places "MOD_DATA_OK&ajax=1&data=place&key=$evron&s=Év&split=on&nx_input=Evron" | grep -oE '"success":[a-z]*|"place":null|&s=[^#]*#'
  "success":true
  "place":null
  &s=Ev&split=on#

The language decides: in Czech, Č and Ch are letters of their own.

  $ base Cvikov Cheb Chrudim chotěboř Čáslav Caslav Hradec > cesko.gw
  $ gwc -bd . cesko.gw > /dev/null 2>&1
  $ printf 'book_max_results=5\ncollation=cs\n' >> cesko.gwf
  $ groups cesko s=
  C 2
  Č 1
  H 1
  Ch 3
  $ entries cesko s=c
  Caslav
  Cvikov
  $ entries cesko s=CH
  Cheb
  chotěboř
  Chrudim
