  $ gwu "foo bar"
  gwu: "foo bar" is not a valid database name.
  Allowed characters: a..z, A..Z, 0..9, -
  [2]

With -odir, the families and the notes are written to the file they come from,
as with -o when there is only one.

  $ gwc -bd . ../galichet.gw > /dev/null 2>&1
  $ gwu -bd . galichet -o all.gw
  $ gwu -bd . galichet -o rest.gw -odir out
  $ ls out
  galichet.gw
  $ cmp all.gw out/galichet.gw

Without -o, the export goes to the standard output, not to a file of the bases
folder.

  $ gwu -bd . galichet > out.gw
  $ cmp all.gw out.gw
  $ ls *.gw
  all.gw
  out.gw
  rest.gw

A base that cannot be opened leaves the former export as it is.

  $ gwu -bd . none -o out.gw > /dev/null 2>&1 || echo refused
  refused
  $ cmp all.gw out.gw

The pages of the notes are always exported: -all_files, of the former versions,
is accepted without effect.

  $ gwu -all_files -bd . galichet | cmp all.gw -

A family of unknown persons is kept as long as something is known: a source, a
date or a job of one of them, a date, a source, a comment or a witness of the
family. The others are left out (the first two). The unknown parents of a
relation are written with it, as they are read: an unknown father, a mother
without first name, an unknown wife.

  $ cat > unknown.gw <<EOF
  > gwplus 2
  > 
  > fam ? ?.0 + #noment ? ?.0
  > beg
  > - m ?
  > end
  > 
  > fam ? ? + ? ?
  > 
  > fam ? ?.0 + #noment ? ?.0
  > beg
  > - f ? #src Card
  > end
  > 
  > fam ? ?.0 + #noment ? ?.0
  > beg
  > - m ? 0 3/3/1900
  > end
  > 
  > fam ? ? + ? ? #occu Baker
  > beg
  > - f ?
  > end
  > 
  > fam ? ? +12/5/1875 #mp Granville #ms Deed ? ?
  > 
  > fam ? ? + ? ?
  > src Census
  > comm Found twice
  > 
  > fam ? ? + ? ?
  > wit m: Petit Leon 1850 1900
  > 
  > fam Durand Paul 1900 1970 + Leroy Marie 1950
  > beg
  > - m Luc 1980
  > end
  > 
  > rel Durand Luc
  > beg
  > - adop fath: ? ?
  > - reco moth: Martin ? 1950
  > - fost: Roux Marc 1880 1950 + ? ? #occu Nurse
  > end
  > EOF
  $ gwc -bd . -o b9 unknown.gw > /dev/null 2>&1
  $ gwu -bd . b9 -o unknown2.gw
  $ tr -d '\r' < unknown2.gw
  encoding: utf-8
  gwplus 2
  
  fam ? ? + #noment mf ? ?
  beg
  - f ? #src Card
  end
  
  fam ? ? + #noment mf ? ?
  beg
  - m ? 0 3/3/1900
  end
  
  fam ? ? + ? ? #occu Baker
  beg
  - f ?
  end
  
  fam ? ? +12/5/1875 #mp Granville #ms Deed ? ?
  
  fam ? ? + ? ?
  src Census
  comm Found twice
  
  fam ? ? + ? ?
  fevt
  #marr
  wit m: Petit Leon 1850 1900
  end fevt
  
  fam Durand Paul 1900 1970 + Leroy Marie 1950
  beg
  - m Luc 1980
  end
  
  rel Durand Luc
  beg
  - adop fath: ? ?
  - reco moth: Martin ? 1950
  - fost: Roux Marc 1880 1950 + ? ? #occu Nurse
  end
  $ gwc -bd . -o b10 unknown2.gw > /dev/null 2>&1
  $ gwu -bd . b10 -o unknown3.gw
  $ diff unknown2.gw unknown3.gw
  $ gwu -bd . b9 -o rest9.gw -odir out9
  $ cat rest9.gw out9/* | grep -c '^fam '
  7
