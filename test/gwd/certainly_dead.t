"Died" is not written for a person dead for so long that it goes without saying,
when nothing else is known of the death (certainly_dead_age).

  $ cat > old.gw <<EOT
  > encoding: utf-8
  > gwplus 2
  > 
  > fam Martin Jean 1850 0 + Petit Rose 1852 0 #dp Granville
  > beg
  > - m Paul 1880 0
  > - f Lea 1910 0
  > - m Luc 1882 1950
  > end
  > 
  > fam Durand Marc 0 0 + Roux Eve 0 0
  > beg
  > - f Anne 1870 0 #buri
  > end
  > 
  > fam Noel Abel 0 0 + Faure Ines 0 0
  > beg
  > - m Basile 0 0
  > end
  > 
  > fam Noel Basile + Morel Jeanne 0 0
  > beg
  > - m Cyrille 0 0
  > end
  > 
  > fam Noel Cyrille + Gay Louise 0 0
  > beg
  > - f Diane 1870 1900
  > end
  > 
  > fam Leroy Yves 0 0 + Blanc Zoe 0 0
  > beg
  > - m Tom 1960
  > end
  > EOT
  $ gwc -bd . old.gw > /dev/null 2>&1
  $ page () { ./gwd-cgi.sh "b=old&w=w&p=$1&n=$2$3"; }
  $ died () {
  >   for k in jean/martin rose/petit paul/martin lea/martin luc/martin \
  >     marc/durand anne/durand yves/leroy; do
  >     printf '%s: ' $k
  >     page ${k%/*} ${k#*/} > page.html
  >     grep -c '</span>Died' page.html || true
  >   done
  > }

By default, it is always written.

  $ died
  jean/martin: 1
  rose/petit: 1
  paul/martin: 1
  lea/martin: 1
  luc/martin: 1
  marc/durand: 1
  anne/durand: 1
  yves/leroy: 1

"yes" is the age beyond which a person is recorded as dead, 125 years. Jean and
Paul are born long ago, Marc has a child born in 1870. Something is
known of the death of Rose, Luc and Anne; Lea is born in 1910; nothing tells when
Yves lived.

  $ echo "certainly_dead_age=yes" >> old.gwf
  $ died
  jean/martin: 0
  rose/petit: 1
  paul/martin: 0
  lea/martin: 1
  luc/martin: 1
  marc/durand: 0
  anne/durand: 1
  yves/leroy: 1

The short dates follow, those of Marc too: no "†". Yves keeps his.

  $ dates () { grep -oE 'title="Occurence number"[^/]*</bdo>' page.html | grep -oE '[^>]*</bdo>'; }
  $ for k in jean/martin lea/martin marc/durand yves/leroy; do
  >   page ${k%/*} ${k#*/} > page.html
  >   echo "$k: $(dates)"
  > done
  jean/martin: 1850</bdo>
  lea/martin: 1910–</bdo>
  marc/durand: 
  yves/leroy: †</bdo>

So do the branches of a surname.

  $ branches () {
  >   ./gwd-cgi.sh "b=old&w=w&m=N&v=$1" | sed -n '/id="surname_by_branch"/,/^<\/div>/p' |
  >     grep -oE '<bdo dir=ltr>[^<]*</bdo>'
  > }
  $ branches martin
  <bdo dir=ltr>1850</bdo>
  <bdo dir=ltr>1852–</bdo>
  <bdo dir=ltr>1880</bdo>
  <bdo dir=ltr>1910–</bdo>
  <bdo dir=ltr>1882–1950</bdo>
  $ branches durand
  <bdo dir=ltr>1870–</bdo>
  $ branches leroy
  <bdo dir=ltr>†</bdo>
  <bdo dir=ltr>†</bdo>
  <bdo dir=ltr>1960</bdo>

So does the numbered list of the descendants, which only looks two generations
away: Basile has a grandchild born in 1870, for Abel it is a great-grandchild.
The search on his page goes further.

  $ ./gwd-cgi.sh "b=old&w=w&m=D&t=N&v=2&p=marc&n=durand" | grep -c '†'
  0
  [1]
  $ ./gwd-cgi.sh "b=old&w=w&m=D&t=N&v=2&p=yves&n=leroy" | grep -c '†'
  1
  $ numbered () { ./gwd-cgi.sh "b=old&w=w&m=D&t=N&v=1&p=$1&n=noel" | grep -c '†'; }
  $ numbered abel
  1
  $ numbered basile
  0
  [1]
  $ page abel noel > page.html
  $ dates
  [1]

An empty death is not in the timeline either, that of Paul or of his father. The
one of his mother, whose place is known, stays.

  $ echo "has_events=always" >> old.gwf
  $ deaths () { page paul martin "&p_mod=c1" | grep -oE '^ *Death( of the (father|mother))?( |</td>)'; }
  $ deaths
  Death of the mother 
  $ sed -i.bak 's/^certainly_dead_age=.*/certainly_dead_age=0/' old.gwf
  $ deaths
  Death of the father 
  Death of the mother 
  Death</td>

The age is a setting; 0, or anything but a number, is as good as none.

  $ sed -i.bak 's/^certainly_dead_age=.*/certainly_dead_age=100/' old.gwf
  $ died | grep lea
  lea/martin: 0
  $ sed -i.bak 's/^certainly_dead_age=.*/certainly_dead_age=0/' old.gwf
  $ died | grep jean
  jean/martin: 1
  $ sed -i.bak 's/^certainly_dead_age=.*/certainly_dead_age=no/' old.gwf
  $ died | grep jean
  jean/martin: 1
