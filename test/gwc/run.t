The durations and the line ends of Windows are evened out in the outputs.

  $ even () { "$@" > even.out 2>&1; set -- $?; tr -d '\r' < even.out | sed -e 's/ [0-9] s$/<1 s/' -e 's/[0-9][0-9] s$/<1 s/'; return $1; }
  $ gwc () { even command gwc "$@"; }
  $ consang () { even command consang "$@"; }

  $ gwc -bd . foo.gw bar.gw
  Fatal error: exception Stdlib.Arg.Bad("In presence of several input files, we cannot infer the output database name. Please specify it with -o option.")
  [2]

  $ gwc -bd . foo.bar
  gwc: Don’t know what to do with "foo.bar".
  Usage: gwc [options] [files]
  where [files] are a list of files:
    source files end with .gw
    object files end with .gwo
  and [options] are:
    -bd <DIR>           Specify where the 'bases' directory is installed (default: the directory of the first input file if its path is absolute, else "$XDG_DATA_HOME/geneweb/bases")
    -bnotes             [drop|erase|first|merge] Behavior for base notes of the next file. [drop]: dropped. [erase]: erase the current content. [first]: dropped if current content is not empty. [merge]: concatenated to the current content. Default: merge
    -c                  Only compiling
    -cg                 Compute consanguinity
    -ds <str>           Set the source field for persons and families without source data
    -f                  Replace the database if already existing, notes included
    -gwo                Suppress .gwo files after base creation
    -hd <DIR>           Specify where "etc", "images" and "lang" directories are installed.
    -index-budget <KiB> Size of the landmarks of each dictionary of the index (default 1024)
    -mem                Save memory, but slower
    -nc                 No consistency check
    -nofail             No failure in case of error
    -nolock             Do not lock database
    -nopicture          Do not create associative pictures
    -nowarn             Do not show warnings during import
    -o <file>           Output database (default: <input file name>.gwb, a.gwb if not available). Alphanumerics and -
    -particles <file>   Particles file (default = predefined particles)
    -prog               Show progress bars
    -q                  Quiet: only the errors and the warnings
    -reindex <base>     Only rebuild the index of the dictionaries of an existing base
    -reorg              Mode reorg
    -rgpd <dir>         Rgpd directory
    -sep                Separate all persons in next file
    -sh <int>           Shift all persons numbers in next files
    -stats              Print statistics
    -v                  Verbose
    -help               Display this list of options
    --help              Display this list of options
  [2]

  $ gwc -bd .
  Fatal error: exception Stdlib.Arg.Bad("You must specify at least one input file or a base name for a fresh database.")
  [2]

  $ gwc -bd . -o bar
  gwc bar -> ./bar.gwb
  ok    Compile        0 files                                                <1 s
  info  Config         bar.gwf created
  ok    Link           0 persons, 0 families, 2 strings                       <1 s
  ok    Save           base and indexes                                       <1 s
  ok    Notes          links                                                  <1 s
  ok    Keys           unchanged                                              <1 s
  ok    Godparents     skipped                                                <1 s
  ok    Done           bar                                                    <1 s

  $ gwc -gwo -bd . ../galichet.gw
  gwc galichet -> ./galichet.gwb
  ok    Compile        1 file                                                 <1 s
  info  Config         galichet.gwf created
  ok    Link           35 persons, 15 families, 93 strings                    <1 s
  ok    Save           base and indexes                                       <1 s
  ok    Check          35 persons                                             <1 s
  ok    Notes          links                                                  <1 s
  ok    Keys           unchanged                                              <1 s
  ok    Godparents     skipped                                                <1 s
  ok    Done           galichet                                               <1 s

  $ gwc -gwo -bd . ../galichet.gw
  gwc galichet -> ./galichet.gwb
  ok    Compile        1 file                                                 <1 s
  Error: Database "galichet" already exists. Use -f to overwrite.
  [2]

  $ gwc -gwo -bd . ../galichet.gw -f
  gwc galichet -> ./galichet.gwb
  ok    Compile        1 file                                                 <1 s
  ok    Link           35 persons, 15 families, 93 strings                    <1 s
  ok    Save           base and indexes                                       <1 s
  ok    Check          35 persons                                             <1 s
  ok    Notes          links                                                  <1 s
  ok    Keys           unchanged (skipped)                                    <1 s
  ok    Godparents     skipped                                                <1 s
  ok    Done           galichet                                               <1 s

  $ gwc -gwo -bd . ../galichet.gw -o foo
  gwc foo -> ./foo.gwb
  ok    Compile        1 file                                                 <1 s
  info  Config         foo.gwf created
  ok    Link           35 persons, 15 families, 93 strings                    <1 s
  ok    Save           base and indexes                                       <1 s
  ok    Check          35 persons                                             <1 s
  ok    Notes          links                                                  <1 s
  ok    Keys           unchanged                                              <1 s
  ok    Godparents     skipped                                                <1 s
  ok    Done           foo                                                    <1 s

  $ gwc -bd . ../galichet.gwo -f
  gwc galichet -> ./galichet.gwb
  ok    Compile        1 file                                                 <1 s
  ok    Link           35 persons, 15 families, 93 strings                    <1 s
  ok    Save           base and indexes                                       <1 s
  ok    Check          35 persons                                             <1 s
  ok    Notes          links                                                  <1 s
  ok    Keys           unchanged (skipped)                                    <1 s
  ok    Godparents     skipped                                                <1 s
  ok    Done           galichet                                               <1 s

  $ gwc -bd . ../galichet.gw -f && cmp ../galichet.gwo galichet.gwo && rm galichet.gwo
  gwc galichet -> ./galichet.gwb
  ok    Compile        1 file                                                 <1 s
  ok    Link           35 persons, 15 families, 93 strings                    <1 s
  ok    Save           base and indexes                                       <1 s
  ok    Check          35 persons                                             <1 s
  ok    Notes          links                                                  <1 s
  ok    Keys           unchanged (skipped)                                    <1 s
  ok    Godparents     skipped                                                <1 s
  ok    Done           galichet                                               <1 s
  ../galichet.gwo galichet.gwo differ: char 16, line 1
  [1]

  $ gwc -bd . -reindex galichet
  gwc galichet -> ./galichet.gwb
  ok    Index          names and strings                                      <1 s
  ok    Done           galichet                                               <1 s
  $ ls galichet.gwb/base.inx galichet.gwb/base.dat
  galichet.gwb/base.dat
  galichet.gwb/base.inx

  $ gwc -bd . -reindex nobase
  gwc nobase -> ./nobase.gwb
  Error: Database "nobase" not found.
  [2]

  $ gwc -bd . -reindex galichet.gwb
  gwc galichet -> ./galichet.gwb
  ok    Index          names and strings                                      <1 s
  ok    Done           galichet                                               <1 s

  $ gwc -bd . -o "foo bar"
  gwc: "foo bar" is not a valid database name.
  Allowed characters: a..z, A..Z, 0..9, -
  [2]

  $ cp galichet.gwb/notes_links galichet.gwb/cache_linked_pages .
  $ update_nldb -bd . galichet > /dev/null 2>&1
  $ cmp notes_links galichet.gwb/notes_links
  $ cmp cache_linked_pages galichet.gwb/cache_linked_pages

A base saved with errors gets the notes links of its own persons, not those
of the base it replaces.

  $ cat > loop.gw <<EOF
  > fam Durand Pierre + Martin Anne
  > beg
  > - h Jacques
  > end
  > 
  > fam Durand Jacques + Petit Marie
  > beg
  > - h Pierre
  > end
  > 
  > notes Durand Jacques
  > beg
  > Voir [[Anne/Martin]].
  > end notes
  > EOF
  $ gwc -bd . ../galichet.gw -o loop > /dev/null 2>&1
  $ gwc -bd . -f -nc -cg loop.gw
  gwc loop -> ./loop.gwb
  ok    Compile        1 file                                                 <1 s
  ok    Link           4 persons, 2 families, 11 strings                      <1 s
  ok    Save           base and indexes                                       <1 s
  error Consanguinity  1 error                                                <1 s
      Error: Loop in database, Pierre.0 Durand is his/her own ancestor.
  ok    Notes          links                                                  <1 s
  error Failed         loop has errors                                        <1 s
  [2]
  $ cp loop.gwb/notes_links loop.gwb/cache_linked_pages .
  $ update_nldb -bd . loop > /dev/null 2>&1
  $ cmp notes_links loop.gwb/notes_links
  $ cmp cache_linked_pages loop.gwb/cache_linked_pages

gwc -f replaces the misc notes and the wizard notes of the base by those of
the .gw, even when it has none; consang leaves them as they are.

  $ ls loop.gwb/notes_d
  $ mkdir loop.gwb/wiznotes && echo "Une note." > loop.gwb/wiznotes/ancien.txt
  $ gwc -bd . -f -q -nc loop.gw
  $ test -d loop.gwb/wiznotes || echo "no wiznotes"
  no wiznotes
  $ echo "Une page." > galichet.gwb/notes_d/Ajout.txt
  $ consang -bd . -qq -scratch galichet
  $ LC_ALL=C ls galichet.gwb/notes_d
  Ajout.txt
  Andre.txt
  Chantal.txt
  Gallery.txt
  copynotesdb.txt

Keys equal only with the current folding of the names: gwc links again with
the former folding, without saving nor checking the base of the first pass.

  $ cat > fold.gw <<EOF
  > encoding: utf-8
  > 
  > fam Martin Pierre + Durand Anne
  > beg
  > - h Jean Weiß 1950
  > end
  > 
  > fam Petit Louis + Leroy Marie
  > beg
  > - h Jean WEISS 1960
  > end
  > EOF
  $ gwc -bd . fold.gw
  gwc fold -> ./fold.gwb
  ok    Compile        1 file                                                 <1 s
  info  Config         fold.gwf created
  error Link           2 errors                                               <1 s
      Error: Person already defined: "Jean WEISS"
      as name: "Jean Weiß"
      Error: I cannot add "Jean.0 Weiß", child of
          - "Louis.0 Petit"
          - "Marie.0 Leroy",
      because this persons still exists as child of
          - "Pierre.0 Martin"
          - "Anne.0 Durand".
    -> keys equal only with the current folding of the names (as WEIẞ and WEISS):
      linking again with the former folding
  ok    Link           6 persons, 2 families, 14 strings                      <1 s
  ok    Save           base and indexes                                       <1 s
  ok    Check          6 persons                                              <1 s
  ok    Notes          links                                                  <1 s
  ok    Keys           1 changed, 1 renumbered                                <1 s
  ok    Godparents     skipped                                                <1 s
  ok    Done           fold, 1 entry in m=NOTES&f=gwfixbase                   <1 s

consang reports the highest consanguinity, and a loop of ancestors as an
error.

  $ consang -bd . -q -scratch galichet
  consang galichet -> ./galichet.gwb
  ok    Consanguinity  none                                                   <1 s
  ok    Done           galichet                                               <1 s
  $ consang -bd . -q loop
  consang loop -> ./loop.gwb
  error Consanguinity  1 error                                                <1 s
      Error: Loop in database, Pierre.0 Durand is his/her own ancestor.
  error Failed         loop                                                   <1 s
  [2]

A person whose death the .gw does not tell, alive (nothing) or unknown (?), is
dead at an unknown date (0) when its birth or baptism proves it born more than
125 years ago: only their number is logged. A birth "after 1735" or no date
proves nothing here, gwc not looking at the family. Rose and Marc, "of course
dead" (od), stay so. Luc, dead by his event, is not counted. They all get a
death event.

  $ cat > deaths.gw <<EOF
  > encoding: utf-8
  > gwplus
  > 
  > fam Noir Jean 1700 + Blanc Marie 1710 ?
  > beg
  > - h Paul >1735
  > - f Anne
  > - f Rose !1740 od
  > - h Luc 1742
  > end
  > 
  > pevt Noir Luc
  > #deat
  > end pevt
  > 
  > fam Petit Marc 1950 od + Roux Eve 1955
  > EOF
  $ gwc -bd . -nc deaths.gw 2>&1 | grep Deaths
  info  Deaths         2 persons set dead (1 alive, 1 unknown until now)
  $ gwu -bd . deaths -o deaths2.gw
  $ grep -E '^(fam|- )' deaths2.gw
  fam Noir Jean 1700 0 + Blanc Marie 1710 0
  - m Paul >1735
  - f Anne
  - f Rose !1740 od
  - m Luc 1742 0
  fam Petit Marc 1950 od + Roux Eve 1955
  $ gwu -old_evt_dup -bd . deaths -o full.gw
  $ tr -d '\r' < full.gw | grep -c '^#deat$'
  5

The status is kept by the next rebuild, which has nothing more to set.

  $ gwc -bd . -nc -f deaths2.gw -o deaths 2>&1 | grep Deaths
  [1]

gwfixbase -infer-death looks at the family: Paul and Anne are children of a
mother born in 1710. They are set dead (0), or "of course dead" with -od, which
is enough by itself. Without -apply, nothing is written.

  $ deaths () { even gwfixbase -bd . "$@" deaths | grep Deaths | sed 's/ *<1 s$//'; }
  $ deaths -infer-death
  ok    Deaths         2 persons set dead (1 alive, 1 unknown until now)
  $ deaths -od
  ok    Deaths         2 persons set of course dead (1 alive, 1 unknown until now)
  $ gwu -bd . deaths -o deaths3.gw
  $ cmp deaths2.gw deaths3.gw
  $ deaths -infer-death -apply
  ok    Deaths         2 persons set dead (1 alive, 1 unknown until now)
  $ gwu -bd . deaths -o deaths4.gw
  $ grep '^- ' deaths4.gw
  - m Paul >1735 0
  - f Anne 0 0
  - f Rose !1740 od
  - m Luc 1742 0
  $ deaths -od
  ok    Deaths         unchanged
  $ gwc -bd . -nc -f deaths2.gw -o deaths > /dev/null 2>&1
  $ deaths -infer-death -od -apply
  ok    Deaths         2 persons set of course dead (1 alive, 1 unknown until now)
  $ gwu -bd . deaths -o deaths5.gw
  $ grep '^- ' deaths5.gw
  - m Paul >1735 od
  - f Anne 0 od
  - f Rose !1740 od
  - m Luc 1742 0

The next rebuild keeps od.

  $ gwc -bd . -nc -f deaths5.gw -o deaths > /dev/null 2>&1
  $ gwu -bd . deaths -o deaths6.gw
  $ cmp deaths5.gw deaths6.gw

But od becomes 0 when a place, a note, a source or a witness of the death is
known, on the line of the person or by an event: the death is not only inferred.
An empty event tells nothing.

  $ cat > known.gw <<EOF
  > encoding: utf-8
  > gwplus
  > 
  > fam Brun Jean 1740 od + Vert Anne 1740 od
  > beg
  > - h Empty 1761 od
  > - h Place 1762 od #dp Granville
  > - h Source 1763 od #ds AD50
  > - h Event 1764 od
  > - h Note 1765 od
  > - h Witness 1766 od
  > - h Young 1767 mj #dp Granville
  > end
  > 
  > pevt Brun Empty
  > #deat
  > end pevt
  > 
  > pevt Brun Event
  > #deat #p Granville
  > end pevt
  > 
  > pevt Brun Note
  > #deat
  > note seen at the cemetery
  > end pevt
  > 
  > pevt Brun Witness
  > #deat
  > wit m: Brun Jean
  > end pevt
  > EOF
  $ gwc -bd . -nc known.gw > /dev/null 2>&1
  $ gwu -bd . known -o known2.gw
  $ grep -E '^(fam|- )' known2.gw
  fam Brun Jean 1740 od + Vert Anne 1740 od
  - m Empty 1761 od
  - m Place 1762 0 #dp Granville
  - m Source 1763 0 #ds AD50
  - m Event 1764 0 #dp Granville
  - m Note 1765 0
  - m Witness 1766 0
  - m Young 1767 mj #dp Granville

So does gwfixbase -od with a person which was not dead.

  $ cat > place.gw <<EOF
  > encoding: utf-8
  > gwplus
  > 
  > fam Brun Jean 1740 0 + Vert Anne 1740 0
  > beg
  > - h Place 0 ? #dp Granville
  > - h Nothing 0 ?
  > end
  > EOF
  $ gwc -bd . -nc place.gw > /dev/null 2>&1
  $ gwfixbase -bd . -od -apply place > /dev/null 2>&1
  $ gwu -bd . place -o place2.gw
  $ grep '^- ' place2.gw
  - m Place 0 0 #dp Granville
  - m Nothing 0 od

gwdiff takes od as 0: neither differs from a death with a date, nor from the
other.

  $ sed -e 's/ od$/ 0/' -e 's/ od / 0 /' deaths5.gw > zero.gw
  $ sed -e 's/^- f Rose !1740 od/- f Rose !1740 1800/' deaths5.gw > dated.gw
  $ for b in zero dated; do gwc -bd . -nc $b.gw -o $b > /dev/null 2>&1; done
  $ for b in zero dated; do
  >   gwdiff -bd . -pnoc_a "Jean.0 Noir" -pnoc_b "Jean.0 Noir" deaths $b |
  >     grep -c 'death (status or date)' || true
  > done
  0
  0

A marriage written twice, the second time with the witness that the family line
has too: the first one does not get this witness.

  $ cat > unions.gw <<EOF
  > encoding: utf-8
  > gwplus
  > 
  > fam Doe John 1960 +1/1/1990 Roe Jane 1965
  > wit m: Poe Richard 1955
  > fevt
  > #marr 1/1/1990
  > #marr 1/1/1990
  > wit m: Poe Richard
  > end fevt
  > EOF
  $ gwc -bd . unions.gw > /dev/null
  $ gwu -bd . unions -o unions2.gw
  $ grep -c '^wit ' unions2.gw
  1

A couple whose family line and events do not give the same relation gets the one
of its events: it is listed in the note gwfixbase, once.

  $ cat > relations.gw <<EOF
  > encoding: utf-8
  > gwplus
  > 
  > fam Noe Paul 1961 + #noment mf Moe Mary 1966
  > fevt
  > #marr 2/2/1991
  > #nmen
  > end fevt
  > EOF
  $ gwc -bd . relations.gw | grep -E 'Relations|Done' | sed 's/ *<1 s$//'
  warn  Relations      1 couple set to the relation of its events
  ok    Done           relations, 1 entry in m=NOTES&f=gwfixbase
  $ tr -d '\r' < relations.gwb/notes_d/gwfixbase.txt | grep '^\* '
  * [[Paul/Noe/0]] (1961–) and [[Mary/Moe/0]] (1966–): NoMention to Married
  $ gwu -bd . relations -o relations2.gw
  $ grep '^fam ' relations2.gw
  fam Noe Paul 1961 +2/2/1991 Moe Mary 1966
  $ gwc -bd . -f relations2.gw -o relations | grep Relations
  [1]

The dates of the years -1 and 0 do not stop the check of the base.

  $ cat > antiquity.gw <<EOF
  > encoding: utf-8
  > gwplus
  > 
  > fam Foo John -0 !-0J 33 + Bar Mary -1 40
  > beg
  > - h Paul 20
  > end
  > EOF
  $ gwc -bd . antiquity.gw > /dev/null
