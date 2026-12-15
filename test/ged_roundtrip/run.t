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
