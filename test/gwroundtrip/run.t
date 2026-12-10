Round trip of the galichet database through gwu and gwc: a second pass gives
the same file, and no line of the GEDCOM export is lost. Quiet: nothing is
printed when the checks pass.

  $ gwc -bd . -o galichet ../galichet.gw > /dev/null 2>&1
  $ gwroundtrip -q -bd . galichet

With the former form as reference, the differences listed in
evt_dup.tolerated aside:

  $ gwroundtrip -q -bd . -ref_gwu -old_evt_dup -x ../gw_roundtrip/evt_dup.tolerated galichet
