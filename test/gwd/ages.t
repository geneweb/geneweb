The ages at the events of the time line. The marriage has a partial date of the
French Republican calendar, Marie has a date of baptism and none of birth. Their
son Paul is married twice.

  $ cat > ages.gw <<EOT
  > encoding: utf-8
  > gwplus 2
  > 
  > fam Martin Jean 10/5/1770 3/4/1840 + Durand Marie 0 !5/6/1772 0
  > fevt
  > #marr 3/8F
  > wit m: Blanc Luc 4/3/1760 1820
  > wit m: Noir Marc 1740 1790
  > end fevt
  > beg
  > - h Paul 1800
  > - f Anne 5/2/1802
  > end
  > 
  > fam Martin Paul +2/3/1821 Blanc Lise
  > 
  > fam Martin Paul +4/6/1833 Noir Rose
  > EOT
  $ gwc -bd . ages.gw > /dev/null 2>&1
  $ page () { ./gwd-cgi.sh "b=ages&p=$1&n=$2&p_mod=$3"; }
  $ ages () { grep -oE 'title="((~|≥) )?(−)?[0-9]+ (year|month|day)[^"]*"'; }
  $ echo "has_events=always" >> ages.gwf

An age counted from a date without its day is approximate.

  $ page jean martin c1 | ages
  title="2 years, 26 days"
  title="~ 29 years, 7 months"
  title="~ 30 years"
  title="31 years, 8 months, 26 days"
  title="50 years, 9 months, 23 days"
  title="63 years, 25 days"
  title="69 years, 10 months, 24 days"

Those of Marie are counted from her baptism, so that she is at least as old: the
head of the column tells it. Jean was born before.

  $ page marie durand c1 | ages
  title="≥ −2 years, 26 days"
  title="~ 27 years, 6 months"
  title="~ 28 years"
  title="≥ 29 years, 8 months"
  title="≥ 48 years, 8 months, 27 days"
  title="≥ 60 years, 11 months, 29 days"
  title="≥ 67 years, 9 months, 28 days"
  $ page marie durand c1 | grep -c "since the baptism"
  1
  $ page jean martin c1 | grep -c "since the baptism"
  0
  [1]

The page of Anne has the birth of her father, the baptism of her mother, whose
birth has no date, and their marriage, the birth and the two marriages of her
brother, and the death of her father.

  $ page anne martin c1 | ages
  title="−31 years, 8 months, 26 days"
  title="−29 years, 8 months"
  title="~ −2 years, 2 months"
  title="~ −2 years"
  title="19 years, 25 days"
  title="31 years, 3 months, 27 days"
  title="38 years, 1 month, 26 days"

The persons named have their age next to their name: Marie and Luc at the
marriage, but not Marc, who was already dead, and Paul at his own ones.

  $ named () { grep -oE 'data-tl="ages"> \([^)]*' | cut -d '(' -f 2; }
  $ page jean martin c1 | named
  ~27 years
  ~39 years
  ~21 years
  ~33 years
  $ page luc blanc c1 | named
  ~29 years
  ~27 years
  $ page anne martin c1 | named
  ~29 years
  ~27 years
  ~21 years
  ~33 years
  69 years

The ages of the relatives, opened from the one of the person: the parents at his
birth; himself, his parents, his wife and hers at his marriage; his wife at the
birth of their daughter; himself, his parents and his wife at a residence and at
his death. Those who died before have the time since their death. The birth of
his wife has the age of her father.

  $ cat > kin.gw <<EOT
  > encoding: utf-8
  > gwplus 2
  > 
  > fam Martin Pierre 1740 2/1/1795 + Petit Anne 3/4/1745 1830
  > beg
  > - h Jean 10/5/1770 1840
  > end
  > 
  > fam Durand Paul 1750 1820 + Roux Rose
  > beg
  > - f Marie 1772 1850
  > end
  > 
  > fam Martin Jean +12/8/1799 Durand Marie
  > beg
  > - f Lise 5/2/1802
  > end
  > 
  > pevt Martin Jean
  > #birt 10/5/1770
  > #resi 1/1/1805
  > #deat 1840
  > end pevt
  > EOT
  $ gwc -bd . kin.gw > /dev/null 2>&1
  $ echo "has_events=always" >> kin.gwf
  $ ./gwd-cgi.sh "b=kin&p=jean&n=martin&p_mod=c1" |
  >   grep -oE '<td class="text-nowrap">[^<]*' | cut -d '>' -f 2
  ~ 30 years
  25 years, 1 month, 7 days
  22 years
  29 years, 3 months, 2 days
  dead for 4 years, 7 months, 10 days
  54 years, 4 months, 9 days
  ~ 27 years
  ~ 49 years
  30 years
  34 years, 7 months, 22 days
  dead for 9 years, 11 months, 30 days
  59 years, 8 months, 28 days
  ~ 33 years
  ~ 70 years
  dead for ~ 45 years
  dead for ~ 10 years
  ~ 68 years

Each event of a relative has the keys of the boxes of the menu that show it. At
first the events of the parents and the siblings are hidden, and those of the
children after the death. A baptism that stands for a birth without date has the
keys of both. Paul and Anne are dead at an unknown date: gwc infers it from their
birth.

  $ keys () { grep -oE 'data-tl="(parent|sibling|spouse|child) [^"]*"( hidden)?'; }
  $ page anne martin c1 | keys
  data-tl="parent parent-n" hidden
  data-tl="parent parent-n|parent-b" hidden
  data-tl="parent parent-m" hidden
  data-tl="sibling sibling-n" hidden
  data-tl="sibling sibling-m" hidden
  data-tl="sibling sibling-m" hidden
  data-tl="parent parent-d" hidden
  data-tl="parent parent-d undated" hidden
  data-tl="sibling sibling-d undated" hidden
  $ page jean martin c1 | keys
  data-tl="spouse spouse-n|spouse-b"
  data-tl="child child-n"
  data-tl="child child-n"
  data-tl="child child-m"
  data-tl="child child-m"
  data-tl="spouse spouse-d undated"
  data-tl="child child-d undated"
  data-tl="child child-d undated"
  $ ./gwd-cgi.sh "b=kin&p=pierre&n=martin&p_mod=c1" | keys
  data-tl="spouse spouse-n"
  data-tl="child child-n"
  data-tl="child child-m child-after" hidden
  data-tl="spouse spouse-d spouse-after"
  data-tl="child child-d child-after" hidden

Those of the marriage are also in the tooltip that opens the form of the family,
when the page has no time line. The father of Jean was dead.

  $ wrench () {
  >   ./gwd-cgi.sh "b=kin&p=$1&n=$2&p_mod=$3" |
  >     grep -oE '<br>(<b>|—)[^<]*' | sed 's/<[^>]*>//g'
  > }
  $ wrench jean martin u2
  Him 29 years, 3 months, 2 days
  — mother 54 years, 4 months, 9 days
  Her ~ 27 years
  — father ~ 49 years
  $ wrench marie durand u2
  Her ~ 27 years
  — father ~ 49 years
  Him 29 years, 3 months, 2 days
  — mother 54 years, 4 months, 9 days
  $ wrench jean martin c1u2

A visitor does not see the birth of Lea, who is alive: the age of her father at
that time would tell it. Without a password for the friends, everyone is one.

  $ cat > hidden.gw <<EOT
  > encoding: utf-8
  > gwplus 2
  > 
  > fam Martin Jacques #apubl 1950 3/4/2010 + Petit Rose
  > beg
  > - f Lea 1990
  > end
  > EOT
  $ gwc -bd . hidden.gw > /dev/null 2>&1
  $ cat >> hidden.gwf <<EOT
  > has_events=always
  > wizard_passwd=secret
  > friend_passwd=secret2
  > EOT
  $ ./gwd-cgi.sh "b=hidden&p=jacques&n=martin&p_mod=c1" | ages
  title="~ 60 years"
