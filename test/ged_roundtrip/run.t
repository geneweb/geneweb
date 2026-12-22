Personal events that gwb2ged exports as EVEN with a TYPE are imported back
by ged2gwb as the same events. events.gw holds one event of each such type;
nothing is printed when they all come back.

  $ gwc -bd . -o a events.gw > /dev/null 2>&1
  $ gwb2ged -bd . a -o a.ged > /dev/null 2>&1
  $ ged2gwb -bd . a.ged -o b > /dev/null 2>&1
  $ gwu -bd . b -o b.gw > /dev/null 2>&1
  $ codes () { sed -n '/^pevt/,/^end pevt/p' "$1" | grep -oE '^#[a-z]+' | sort; }
  $ codes events.gw > in.txt
  $ codes b.gw > out.txt
  $ diff in.txt out.txt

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
