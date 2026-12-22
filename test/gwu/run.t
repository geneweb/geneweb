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
