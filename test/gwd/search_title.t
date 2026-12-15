A person is found by first name and place of a title, the title being the
person's own or the father's, entered with or without its particle. The
title is shown in brackets after the name, the father's one prefixed.

  $ gwc -bd . lords.gw > /dev/null 2>&1

  $ search () { ./gwd-cgi.sh "b=lords&m=S&$1" | grep -E '^Location|<h2|"bullet"' | sed 's/<[^>]*>//g'; }

  $ search "pn=jehan+de+vezins"
  Search individual
  Exact results (1)
  •Jehan Vesin 1600–1650, married to Anne Durand in 1625.
  With the name of a fief (3)
  •Jehan Davy [seigneur de Vezins] 1400–1450, married to Jeanne Ferrey in 1425.
  •Jehan Davy [seigneur de Vezins] 1430–1490, son of Jehan and Jeanne Ferrey.
  •Jehan Davy [father: seigneur de Vezins] 1481–1540, son of Raoul and Marie Duval.

  $ search "pn=jehan+vezins"
  Search individual
  Exact results (1)
  •Jehan Vesin 1600–1650, married to Anne Durand in 1625.
  With the name of a fief (3)
  •Jehan Davy [seigneur de Vezins] 1400–1450, married to Jeanne Ferrey in 1425.
  •Jehan Davy [seigneur de Vezins] 1430–1490, son of Jehan and Jeanne Ferrey.
  •Jehan Davy [father: seigneur de Vezins] 1481–1540, son of Raoul and Marie Duval.

  $ search "pn=guillaume+de+vezins"
  Location: wicked?b=lords&p=guillaume&n=davy

  $ search "pn=jehan.1+de+vezins"
  Location: wicked?b=lords&p=jehan&n=davy&oc=1

  $ search "pn=louis+de+vezins"
  Location: wicked?b=lords&p=louis&n=davy
