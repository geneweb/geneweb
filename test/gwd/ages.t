The ages at the events of the time line. The marriage has a partial date of the
French Republican calendar, Marie has a date of baptism and none of birth. Their
son Paul is married twice.

  $ cat > ages.gw <<EOT
  > encoding: utf-8
  > gwplus 2
  > 
  > fam Martin Jean 10/5/1770 3/4/1840 +3/8F Durand Marie 0 !5/6/1772 0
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
  $ ages () { grep -oE 'title="(~ )?(−)?[0-9]+ (year|month|day)[^"]*"'; }
  $ echo "has_events=always" >> ages.gwf

An age counted from a date without its day is approximate.

  $ page jean martin c1 | ages
  title="~ 29 years, 7 months"
  title="~ 30 years"
  title="31 years, 8 months, 26 days"
  title="50 years, 9 months, 23 days"
  title="63 years, 25 days"
  title="69 years, 10 months, 24 days"

Those of Marie are counted from her baptism, Jean was born before.

  $ page marie durand c1 | ages
  title="−2 years, 26 days"
  title="~ 27 years, 6 months"
  title="~ 28 years"
  title="29 years, 8 months"
  title="48 years, 8 months, 27 days"
  title="60 years, 11 months, 29 days"
  title="67 years, 9 months, 28 days"

The page of Anne has the birth and the marriage of her parents, the birth of her
brother and the death of her father.

  $ page anne martin c1 | ages
  title="−31 years, 8 months, 26 days"
  title="~ −2 years, 2 months"
  title="~ −2 years"
  title="38 years, 1 month, 26 days"

A visitor does not see the birth of Lea, who is alive: the age of her father at
that time would tell it.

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
  > EOT
  $ ./gwd-cgi.sh "b=hidden&p=jacques&n=martin&p_mod=c1" | ages
  title="~ 60 years"
