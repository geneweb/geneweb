Every event of GeneWeb through the .gw files, GEDCOM and the forms. Each code is
written and read by hand in several places. The compiler tells when a new event
is not written, never when it is not read: its code is then that of a custom
event, without any error. events.txt is the only list to complete.

John and Jane have all the events with a date, a place, a source, a note and a
witness of each kind in turn, and a custom one; Paul and Anne have them without
any detail, but an empty birth or baptism, which is not kept. Each of the other
couples has one family event.

  $ events () { sed -n "s/^$1 //p" events.txt; }
  $ bare () { events $1 | sed -E 's/ .*//; /^#(birt|bapt)$/d'; }
  $ complete () {
  >   block=$1 year=$2
  >   set -- "" "#godp " "#offi " "#notr " "#reli " "#info " "#atte " "#ment " "#othe "
  >   events $block | while read -r code _; do
  >     name=${code#?}
  >     printf '%s 1/2/%d #p %s_place #s %s_source\n' $code $year $name $name
  >     printf 'wit m: %sDoe Jack\nwnote %s witness\nnote %s note\n' "$1" $name $name
  >     year=$((year + 1))
  >     set -- "$@" "$1"; shift
  >   done
  > }
  $ alone () {
  >   occ=1
  >   events fevt | while read -r code _; do
  >     printf 'fam Roe Adam.%d + Poe Eve.%d\n' $occ $occ
  >     printf 'fevt\n%s 1/2/%d\nend fevt\n\n' $code $((1950 + occ))
  >     occ=$((occ + 1))
  >   done
  > }
  $ cat > events.gw <<EOF
  > encoding: utf-8
  > gwplus
  > 
  > fam Doe John + Roe Jane
  > fevt
  > $(complete fevt 1930)
  > #feast 1/2/1990
  > end fevt
  > beg
  > - m Jack
  > end
  > 
  > fam Poe Paul + Roe Anne
  > fevt
  > $(bare fevt)
  > end fevt
  > 
  > $(alone)
  > 
  > pevt Doe John
  > $(complete pevt 1901)
  > #duel 1/2/1990
  > wit m: Doe Jack
  > wit f: #atte Roe Jane
  > end pevt
  > 
  > pevt Poe Paul
  > $(bare pevt)
  > end pevt
  > EOF

The base, then its copies by gwu, whose compact form leaves out what the line of
a person or of a couple says, and by GEDCOM, have the events of events.gw.

  $ gwc -bd . events.gw > /dev/null 2>&1
  $ gwu -bd . events -o compact.gw
  $ gwc -bd . compact.gw > /dev/null 2>&1
  $ gwb2ged -bd . events -o events.ged > /dev/null 2>&1
  $ ged2gwb -bd . events.ged -o imported > /dev/null 2>&1

  $ block () {
  >   tr -d '\r' < $1 | sed -n "/^$2/,/^end [pf]evt/p" | sed -n '/^#/,$p'
  > }
  $ same () {
  >   block events.gw "$1" | $2 > expected.txt
  >   block $base-full.gw "$1" | $2 | diff expected.txt -
  > }
  $ for base in events compact imported; do
  >   gwu -old_evt_dup -bd . $base -o $base-full.gw
  >   same "fam Doe John" cat
  >   same "pevt Doe John" cat
  >   same "fam Poe Paul" sort
  >   same "pevt Poe Paul" sort
  > done

Each event has its tag in GEDCOM. The places tell them apart.

  $ tr -d '\r' < events.ged | while read -r level tag value; do
  >   case "$level $tag" in
  >   "1 "*) event=$tag type= ;;
  >   "2 TYPE") type=" $value" ;;
  >   "2 PLAC") echo "#${value% place} $event$type" ;;
  >   esac
  > done | sort > tags.txt
  $ sed -n 's/^[pf]evt //p' events.txt | sort | diff - tags.txt

The couples imported from GEDCOM have the same relation, date, place and source
as those of gwc.

  $ unions () { sed -nE 's/^fam [^+]*\+(.*) [RP]oe .*/\1/p' $1 | sort; }
  $ unions events-full.gw > expected.txt
  $ unions imported-full.gw | diff expected.txt -

The menus of the forms offer all these events and no other one, and show the
type of each event of the base. Birth, baptism and death have their own sections.
A form sent back as it is changes nothing: gwd answers by the page of the person,
without saving. Its fields are those that a browser sends, one by line.

  $ cat > fields.sed <<'EOF'
  > /^input [^>]*type="(radio|checkbox)"/{/^[^>]* checked/!d;}
  > s/^input [^>]*name="([^"]*)"[^>]* value="([^"]*)".*/\1=\2/p
  > s/^textarea [^>]*name="([^"]*)"[^>]*>(.*)/\1=\2/p
  > /^select /h
  > /^option [^>]* selected/{G;s/^option value="([^"]*)".*name="([^"]*)".*/\2=\1/p;}
  > EOF
  $ form () {
  >   events $1 | sed -E 's/ .*//; /^#(birt|bapt|deat)$/d' | sort > expected.txt
  >   ../gwd/gwd-cgi.sh "b=events&m=$2" | tr '\n<' ' \n' > page.txt
  >   sed -nE '/^form .* id="upd(ind|fam)"/,/^\/form>/p' page.txt |
  >     sed '/^template/,/^\/template>/d' > form.txt
  >   for state in "" " selected"; do
  >     sed -nE "s/^option value=\"(#[a-z]+)\"[^>]*$state.*/\1/p" form.txt |
  >       sort -u | diff expected.txt -
  >   done
  >   sed -nE -f fields.sed form.txt | tr '\n' '&' > query.txt
  >   REQUEST_METHOD=POST CONTENT_LENGTH=$(($(wc -c < query.txt))) \
  >     ../gwd/gwd-cgi.sh < query.txt > answer.txt
  >   grep -q '^Location: .*&nomod=1' answer.txt || echo "$2: the record changed"
  > }
  $ form pevt "MOD_IND&p=john&n=doe"
  $ form pevt "MOD_IND&p=paul&n=poe"
  $ form fevt "MOD_FAM&p=john&n=doe"
  $ form fevt "MOD_FAM&p=paul&n=poe"
