The portraits, the images and the texts of a base, at their places in the
classic layout, then in the one of gwc -reorg. A file holds its own name: what
matters is which one is sent.

  $ gwc -bd . ../galichet.gw -o classic > /dev/null 2>&1
  $ gwc -bd . ../galichet.gw -o reorg -reorg > /dev/null 2>&1

  $ fill () {
  >   portraits=$1 src=$2 images=$3/images albums=$3/albums
  >   mkdir -p $portraits/saved $src $images/laurent.0.geruzet/saved $albums/trip
  >   echo "portrait" > $portraits/laurent.0.geruzet.jpg
  >   echo "former portrait" > $portraits/saved/laurent.0.geruzet.jpg
  >   echo "card" > $images/card.png
  >   echo "car" > $images/laurent.0.geruzet/car.png
  >   echo "note of the car" > $images/laurent.0.geruzet/car.txt
  >   echo "former car" > $images/laurent.0.geruzet/saved/old.jpg
  >   echo "sea" > $albums/trip/sea.jpg
  >   echo "source page" > $src/page.txt
  > }
  $ fill images/classic src/classic src/classic
  $ fill reorg.gwb/documents/portraits reorg.gwb/src reorg.gwb/documents

  $ laurent="p=laurent&n=geruzet"
  $ last () { ./gwd-cgi.sh "b=$1&$2" | tail -n 1 | grep ''; }
  $ media () {
  >   last $1 "m=IM&$laurent"
  >   last $1 "m=IM_C&$laurent"
  >   last $1 "m=IM_C_S&$laurent"
  >   last $1 "m=IM&s=card.png"
  >   last $1 "m=DOC&s=card.png"
  >   last $1 "m=IM_C&$laurent&s=car.png"
  >   last $1 "m=IM_C_S&$laurent&s=old.jpg"
  >   last $1 "m=IMA&s=trip/sea.jpg"
  >   last $1 "m=MEDIA_LIST&dest=images"
  >   last $1 "m=MEDIA_LIST&dest=albums"
  >   last $1 "m=MEDIA_LIST&dest=person&$laurent"
  >   ./gwd-cgi.sh "b=$1&m=MEDIA&$laurent" | grep -oE 's=car.png|note of the car' | LC_ALL=C sort -u
  >   ./gwd-cgi.sh "b=$1&m=SRC&v=page" | grep -o 'source page'
  >   ./gwd-cgi.sh "b=$1&m=DOC&s=page.txt" | grep -o 'source page'
  > }
  $ media classic | tee classic.txt
  portrait
  portrait
  former portrait
  card
  card
  car
  former car
  sea
  {"files":[{"name":"card.png","size":5}],"dirs":[]}
  {"files":[],"dirs":[{"name":"trip","empty":false}]}
  {"files":[{"name":"car.png","size":4}],"dirs":[]}
  note of the car
  s=car.png
  source page
  source page
  $ media reorg > reorg.txt
  $ diff classic.txt reorg.txt

IMH and DOCH show an image in a page.

  $ for m in IMH DOCH; do
  >   ./gwd-cgi.sh "b=classic&m=$m&s=card.png" | grep -o '<img src="[^"]*"'
  > done
  <img src="wicked?b=classic&m=IM&s=card.png"
  <img src="wicked?b=classic&m=IM&s=card.png"

A path going out of the images is refused.

  $ ./gwd-cgi.sh "b=classic&m=IM&s=../page.txt" | grep '^Status' | tr -d '\r'
  Status: 400 Bad Request

The export of the base does not depend on its layout.

  $ gwu -bd . classic -o classic.gw
  $ gwu -bd . reorg -o reorg.gw
  $ cmp classic.gw reorg.gw
