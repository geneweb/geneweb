Round trip of gwu and gwc on cases.gw, a .gw file in the former format, where
the summaries written on the person and [fam] lines are repeated in the [pevt]
and [fevt] blocks. One case per person or family: event witnesses and notes,
death reasons, [od] and [mj], burial and cremation, an event after the
cremation, engagement then marriage
without date, divorce without union event, same-sex marriage, PACS with a note,
marriage annulled, two marriages (the main one, first, is kept as a bare tag:
left out, gwc would take the second one for it).

Base 0, from the former format:

  $ gwc -bd . -o b0 cases.gw > /dev/null 2>&1

gwu does not repeat in the [pevt] and [fevt] blocks what the person and [fam]
lines say. The persons without death born more than 125 years ago, alive in
cases.gw, are now dead at an unknown date ([0]); Anne, born after 1878, stays
[od].

  $ gwu -bd . b0 -o a.gw
  $ cat a.gw
  encoding: utf-8
  gwplus 2
  
  fam Lebrun Pierre 1840 #bp Avranches 0 + Leroy Jeanne 1842 #bp Avranches 0
  beg
  - m Paul 1865 #bp Avranches 0
  end
  
  fam Dupont Jean #occu Négociant 1850 #bp Granville #bs AD50 1/1/1920 #dp Granville +12/5/1875 #mp Granville #ms AD50_mariage Martin Marie 1852 #bp Avranches !15/3/1852 #pp Avranches 0
  cbp Granville
  fevt
  #marr
  wit m: Lebrun Pierre
  wit m: #offi Lebrun Paul
  note Mariage célébré à l'église
  end fevt
  beg
  - m Louis 3/2/1876 #bs AD50_1876 k1/1/1950 #dp Paris
  - f Anne >1878 od
  - m Henri 1880 mj
  - f Rose 1882 1960 #dp Caen #buri 1960 #rp Caen
  - m Jules 1884 1970 #crem 1970
  end
  
  pevt Dupont Anne
  #resi 1900 #p Caen
  end pevt
  
  pevt Dupont Jules
  #prop 1971 #p Caen
  end pevt
  
  pevt Martin Marie
  #bapt
  wit m: #godp Lebrun Pierre
  wit f: #godp Leroy Jeanne
  note Baptême à Notre-Dame
  end pevt
  
  pevt Dupont Jean
  #occu #p Granville
  end pevt
  
  fam Dupont Louis + Durand Claire 1880 0
  fevt
  #enga 1899 #p Caen
  #marr
  end fevt
  fam Dupont Louis + #noment mf Petit Alice 1885 0
  fevt
  #div 1920 #p Paris
  end fevt
  
  fam Martin Luc 1960 +2015 #nsckm mm #mp Lyon Bernard Marc 1962
  
  fam Martin Paul 1970 +2005 #pacs mf #mp Lyon Roux Julie 1972
  fevt
  #pacs
  note Contrat chez maître Leblanc
  end fevt
  
  fam Blanc Henri 1860 0 + #noment mf Noir Lucie 1862 0
  fevt
  #marr 1885 #p Rouen
  #anul 1886
  end fevt
  
  fam Roux Jean 1740 0 +1/11/1766 #mp Temple Noir Anne 1745 0
  fevt
  #marr
  #marr 19/5/1788 #p Saint-Sauveur #s AD34
  end fevt

Stability: from the second pass on, gwu then gwc give the same file.

  $ gwc -bd . -o b1 a.gw > /dev/null 2>&1
  $ gwu -bd . b1 -o b.gw
  $ gwc -bd . -o b2 b.gw > /dev/null 2>&1
  $ gwu -bd . b2 -o c.gw
  $ cmp b.gw c.gw

Both forms are equivalent: the former, full export (gwu -old_evt_dup), read by
gwc, gives the same database.

  $ gwu -old_evt_dup -bd . b2 -o full.gw
  $ gwc -bd . -o b3 full.gw > /dev/null 2>&1
  $ gwu -bd . b3 -o d.gw
  $ cmp c.gw d.gw

No data lost between base 0 and base 2: no line of the GEDCOM export of base 0
is missing from the export of base 2 (repeated lines counted, cross-references
and export header aside).

  $ for b in b0 b2; do
  >   gwb2ged -bd . $b -o $b.ged > /dev/null 2>&1
  >   sed -e 's/@[^@]*@/@@/g' -e '/^1 DATE /d' -e '/^2 TIME /d' \
  >     -e '/^1 FILE /d' -e '/^2 DATA /d' $b.ged | LC_ALL=C sort > $b.txt
  > done
  $ LC_ALL=C comm -23 b0.txt b2.txt

No line added: the main events now added to the event lists (death of the
[od] person with another event) are exported by gwb2ged from the summary
fields, as before.

  $ LC_ALL=C comm -13 b0.txt b2.txt

Same events in the same order: the full exports of base 0 and base 2 are
identical (the main events left out of a pevt block are put back at their
place).

  $ gwu -old_evt_dup -bd . b0 -o full0.gw
  $ gwu -old_evt_dup -bd . b2 -o full2.gw
  $ diff full0.gw full2.gw

An event whose kind disagrees with the person line is taken as it is: the
burial event of a person marked cremated is not completed with the date and
place of the cremation.

  $ cat > burial.gw <<EOF
  > gwplus
  > 
  > fam Durand Paul 1900 1970 #crem 1970 #rp Caen + Leroy Marie 1950
  > 
  > pevt Durand Paul
  > #buri
  > end pevt
  > EOF
  $ gwc -bd . -o b4 burial.gw > /dev/null 2>&1
  $ gwu -bd . b4 -o burial2.gw
  $ grep "^fam" burial2.gw
  fam Durand Paul 1900 1970 #buri + Leroy Marie 1950

The new form opens with [gwplus 2], which an older gwc refuses, the former
one with [gwplus].

  $ head -2 a.gw | tail -1
  gwplus 2
  $ head -2 full.gw | tail -1
  gwplus

A person alive without birth date is marked [nd], otherwise gwc would not know
whether it is dead (Jean); the former form has no such mark.

  $ cat > alive.gw <<EOF
  > gwplus 2
  > 
  > fam Durand Paul 0 nd + Leroy Marie 1950
  > wit f: Petit Zoe 0 nd
  > beg
  > - m Luc 0 nd
  > - f Rose !1975 nd
  > - m Jean
  > end
  > EOF
  $ gwc -bd . -o b5 alive.gw > /dev/null 2>&1
  $ gwu -bd . b5 -o alive2.gw
  $ grep -E " nd|Jean" alive2.gw
  fam Durand Paul 0 nd + Leroy Marie 1950
  wit f: Petit Zoe 0 nd
  - m Luc 0 nd
  - f Rose !1975 nd
  - m Jean
  $ gwc -bd . -o b6 alive2.gw > /dev/null 2>&1
  $ gwu -bd . b6 -o alive3.gw
  $ cmp alive2.gw alive3.gw
  $ gwu -old_evt_dup -bd . b5 -o alive4.gw
  $ grep -c " nd" alive4.gw
  0
  [1]

A witness with neither parents nor family keeps its note, its events and its
relations, and so do the persons these bring in (Leon, Marc); a person linked
to nobody keeps its events (Louis).

  $ cat > witness.gw <<EOF
  > gwplus 2
  > 
  > fam Durand Paul 1900 1970 + Leroy Marie 1950
  > 
  > pevt Durand Paul
  > #deat
  > wit m: Petit Leon 1910 1980
  > end pevt
  > 
  > notes Petit Leon
  > beg
  > Died at 12:30
  > end notes
  > 
  > pevt Petit Leon
  > #deat
  > wit m: Blanc Jean 1920 1990
  > end pevt
  > 
  > rel Petit Leon
  > beg
  > - reco fath: Roux Marc 1880 1950
  > end
  > 
  > pevt Roux Marc
  > #deat
  > wit m: Blanc Jean
  > end pevt
  > 
  > fam ? ?.0 + #noment ? ?.0
  > beg
  > - m Louis Noir 1930 1999
  > end
  > 
  > pevt Noir Louis
  > #cens 1946
  > wit m: Blanc Jean
  > end pevt
  > EOF
  $ kept () {
  >   grep -oE '^(notes|pevt|rel|wit m:|- reco fath:) [A-Z][a-z]+ [A-Z][a-z]+|^Died at [0-9:]+' $1 |
  >   LC_ALL=C sort
  > }
  $ gwc -bd . -o b7 witness.gw > /dev/null 2>&1
  $ gwu -bd . b7 -o witness2.gw
  $ kept witness.gw > in.txt
  $ kept witness2.gw | diff in.txt -
  $ gwc -bd . -o b8 witness2.gw > /dev/null 2>&1
  $ gwu -bd . b8 -o witness3.gw
  $ kept witness3.gw | diff in.txt -

A civil marriage alone with a date and a place, which gwu writes on the [fam]
line, keeps its tag: without it, gwc would make a marriage of it.

  $ cat > civil.gw <<EOF
  > encoding: utf-8
  > gwplus 2
  > 
  > fam Doe John +1900 #mp Caen Roe Jane
  > fevt
  > #cmar
  > end fevt
  > EOF
  $ gwc -bd . -o b9 civil.gw > /dev/null 2>&1
  $ gwu -bd . b9 -o civil2.gw
  $ sed -n '/^fevt/,/^end fevt/p' civil2.gw
  fevt
  #cmar
  end fevt
