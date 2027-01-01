The places of a person with the communes of France, on its page: the place
without its subplace and the years of its date, for the card that a click opens
(datalist_communes_fr, js.txt).

  $ cat > metz.gw <<EOT
  > encoding: utf-8
  > gwplus 2
  > 
  > fam Martin Jean 12/3/1825 #bp Nancy 1900 #dp [Queuleu]_-_Metz +<1850 #mp Rouen Petit Rose 1828
  > beg
  > - h Paul 1851 #bp Metz
  > end
  > EOT
  $ gwc -bd . metz.gw > /dev/null 2>&1
  $ echo "has_events=always" >> metz.gwf
  $ places_of () { ./gwd-cgi.sh "b=metz&n=martin&$1" | grep -oE 'data-place="[^"]*" data-years="[^"]*"'; }
  $ places () { places_of "p=jean&p_mod=$1"; }
  $ places i3u2c1
  [1]
  $ echo "datalist_communes_fr=1" >> metz.gwf
  $ places i3
  data-place="Nancy" data-years="1825"
  data-place="Metz" data-years="1900"
  $ places u2
  data-place="Rouen" data-years="-1850"
  $ places c1
  data-place="Nancy" data-years="1825"
  data-place="Rouen" data-years="-1850"
  data-place="Metz" data-years="1900"

In the tables of the ancestors and of the descendants.

  $ columns="v=1&birth_place=on&marr_place=on&death_place=on"
  $ places_of "m=A&t=Z&p=paul&$columns"
  data-place="Metz" data-years="1851"
  data-place="Nancy" data-years="1825"
  data-place="Rouen" data-years="-1850"
  data-place="Metz" data-years="1900"
  data-place="Rouen" data-years="-1850"
  $ places_of "m=D&t=I&p=jean&$columns"
  data-place="Nancy" data-years="1825"
  data-place="Rouen" data-years="-1850"
  data-place="Metz" data-years="1900"
  data-place="Metz" data-years="1851"
