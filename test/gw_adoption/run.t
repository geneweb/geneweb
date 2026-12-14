Round trip of the adoption event and of the parent relations through gwb2ged
and ged2gwb. Martin Louis has a recognizing father, a candidate mother, an
adoption event paired with its relation to a couple having a family, and a
foster mother alone; Bernard Jeanne an adoption relation without event, by a
single parent; Leroy Henri an adoption event without relation.

  $ gwc -bd . -o a adoption.gw > /dev/null 2>&1
  $ gwu -bd . a -o a.gw
  $ gwb2ged -bd . a -o a.ged > /dev/null 2>&1

One ADOP per adoption, the event and its FAMC; the relations as FAMC with a
PEDI, a family of their own (_GW_RELATION) for a single parent, and ASSO.

  $ grep '^[0-9] \(ADOP\|PEDI\|RELA\|_GW_RELATION\)' a.ged
  1 ADOP
  3 RELA Witness
  3 ADOP BOTH
  2 PEDI adopted
  2 PEDI foster
  2 RELA Recognizing father
  2 RELA Candidate mother
  1 ADOP
  3 ADOP HUSB
  2 PEDI adopted
  1 ADOP
  1 _GW_RELATION
  1 _GW_RELATION

ged2gwb gives back the same events and relations, in the same order.

  $ ged2gwb -bd . a.ged -o b > /dev/null 2>&1
  $ gwu -bd . b -o b.gw
  $ for f in a b; do
  >   grep '^\(#adop\|wit\|- \(adop\|fost\|reco\|cand\)\)' $f.gw > $f.txt
  > done
  $ LC_ALL=C sort a.txt
  #adop 1/1/1890 #p Caen #s Jugement
  #adop 1895
  - adop fath: Martin Pierre
  - adop: Leroy Marc + Roux Claire
  - cand moth: Petit Rose
  - fost moth: Petit Rose
  - reco fath: Bernard Paul
  wit m: Bernard Paul
  $ diff a.txt b.txt
