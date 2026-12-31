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
