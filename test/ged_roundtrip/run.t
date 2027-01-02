Events that gwb2ged exports as EVEN with a TYPE are imported back by ged2gwb as
the same events, with or without detail. events.gw holds one personal event of
each such type, some without date nor place, an adult baptism and a probate, and
the census, divorce filing and marriage settlement of a couple; nothing is
printed when they all come back.

  $ gwc -bd . -o a events.gw > /dev/null 2>&1
  $ gwb2ged -bd . a -o a.ged > /dev/null 2>&1
  $ ged2gwb -bd . a.ged -o b > /dev/null 2>&1
  $ gwu -bd . b -o b.gw > /dev/null 2>&1
  $ codes () { sed -n '/^[pf]evt/,/^end [pf]evt/p' "$1" | grep -oE '^#[a-z]+' | sort; }
  $ codes events.gw > in.txt
  $ codes b.gw > out.txt
  $ diff in.txt out.txt

The civil marriage is a marriage for the other programs.

  $ grep -A1 '^1 MARR' a.ged
  1 MARR Y
  2 TYPE Civil

The galichet database, with its notes, sources and places, through ged2gwb:
its GEDCOM export has the same lines, cross-references and header aside.

  $ gwc -bd . ../galichet.gw > /dev/null 2>&1
  $ gwb2ged -bd . galichet -o galichet.ged > /dev/null 2>&1
  $ ged2gwb -bd . galichet.ged -o copy > /dev/null 2>&1
  $ gwb2ged -bd . copy -o copy.ged > /dev/null 2>&1
  $ for b in galichet copy; do
  >   sed -e 's/@[^@]*@/@@/g' -e '/^1 DATE /d' -e '/^2 TIME /d' \
  >     -e '/^1 FILE /d' -e '/^2 DATA /d' $b.ged | LC_ALL=C sort > $b.txt
  > done
  $ diff galichet.txt copy.txt

Dates with two years, written in England while the year began in March, and
calculated dates are read as dates. The other ones stay texts.

  $ ged2gwb -bd . dates.ged -o dates > /dev/null 2>&1
  $ gwb2ged -bd . dates -o dates-copy.ged > /dev/null 2>&1
  $ grep '^2 DATE' dates-copy.ged
  2 DATE 11 FEB 1700
  2 DATE MAR 1649
  2 DATE @#DJULIAN@ 02 JAN 1711
  2 DATE BET 11 FEB 1700 AND 05 MAR 1711
  2 DATE BET 1693 AND 1694
  2 DATE BEF 1694
  2 DATE (11 OCT 1699/00)
  2 DATE (11 FEB 1699/03)
  2 DATE (11 FEB 1859/60)
  2 DATE ABT 1850
  2 DATE ABT 12 MAR 1850
  2 DATE BET 1693 AND 1700
  2 DATE AFT 1693
  2 DATE (15 APR 1699/00)
