The places of the page of a person with the communes of France: the place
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
  $ places () { ./gwd-cgi.sh "b=metz&p=jean&n=martin&p_mod=$1" | grep -oE 'data-place="[^"]*" data-years="[^"]*"'; }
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
