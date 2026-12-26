The relatives whose death is not known, in a form to tell who is alive or dead
(m=DEATH_STATUS).

  $ cat > family.gw <<EOT
  > encoding: utf-8
  > gwplus 2
  > 
  > fam Martin Jean 0 + Petit Rose 0
  > beg
  > - m Paul 1990
  > end
  > 
  > fam Durand Marc 0 + Roux Eve 0
  > beg
  > - f Anne 1992
  > end
  > 
  > fam Martin Paul + Durand Anne
  > beg
  > - f Lea
  > - m Luc
  > - f Zoe 0 nd
  > - m Max
  > end
  > EOT
  $ gwc -bd . family.gw > /dev/null 2>&1
  $ echo "history_diff=yes" >> family.gwf

  $ page () { ./gwd-cgi.sh "b=family&m=$1&p=$2&n=martin$3"; }
  $ listed () { grep -o 'tr><td title="[^"]*"' $1 | cut -d '"' -f 2; }

Paul and Anne, with a birth date, and Zoe are alive. The others are listed, each
one left on "don't know"; the parents of Anne are not relatives of Paul.

  $ page DEATH_STATUS paul > form.html
  $ listed form.html
  Jean.0 Martin
  Lea.0 Martin
  Luc.0 Martin
  Max.0 Martin
  Rose.0 Petit
  $ grep -c 'DontKnowIfDead" checked' form.html
  5

Lea is alive, Luc dead, nothing is said of Max. A choice sent with the index of
a person and the key of another one, as after a rebuild of the base, is refused.

  $ set -- $(grep -o 'name="s[0-9]*_[0-9a-f]*"' form.html | uniq | cut -d '"' -f 2)
  $ other=${4%_*}_${2#*_}
  $ page DEATH_STATUS_OK paul "&$2=NotDead&$3=DeadDontKnowWhen&$4=DontKnowIfDead&$other=NotDead" > after.html
  $ listed after.html
  Jean.0 Martin
  Max.0 Martin
  Rose.0 Petit

  $ gwu -bd . family -o family2.gw
  $ grep -E "^- . (Lea|Luc|Zoe|Max)" family2.gw
  - f Lea 0 nd
  - m Luc 0 0
  - f Zoe 0 nd
  - m Max

Two degrees of kinship from Max: himself, then his four grandparents.

  $ page DEATH_STATUS max "&v=2" > max.html
  $ listed max.html
  Max.0 Martin
  Marc.0 Durand
  Jean.0 Martin
  Rose.0 Petit
  Eve.0 Roux

The revision of Lea tells the change.

  $ ./gwd-cgi.sh "b=family&m=HIST_DIFF&t=DIFF&f=lea.0.martin&new=0&old=1" > diff.html
  $ grep -A 1 'Vital status</dt>' diff.html | grep -Eo '(unknown|alive)</span>'
  unknown</span>
  alive</span>

The revisions are numbered from the oldest: new=0&old=1, counted back from the
last one, is turned into their numbers, which give the same page.

  $ grep -Eo "'(new|old)=[0-9]+'" diff.html
  'new=2'
  'old=1'
  $ ./gwd-cgi.sh "b=family&m=HIST_DIFF&t=DIFF&f=lea.0.martin&new=2&old=1" > diff.html
  $ grep -A 1 'Vital status</dt>' diff.html | grep -Eo '(unknown|alive)</span>'
  unknown</span>
  alive</span>

Her two revisions are listed. Max, never modified, has none: the request is
refused.

  $ history () { ./gwd-cgi.sh "b=family&m=HIST_DIFF&t=SUM&f=$1.0.martin"; }
  $ history lea | grep -c 'name="old" value='
  2
  $ history max | grep '^Status' | tr -d '\r'
  Status: 400 Bad Request
