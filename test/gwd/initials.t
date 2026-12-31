A long list is cut into the letters of the alphabet it is sorted by: É is not a
letter of its own in French, and no letter comes twice (#3352).

  $ {
  >   printf 'encoding: utf-8\n\nfam Cavry Jean 1800 + Minne Anne 1802\nbeg\n'
  >   for n in Adam Basile Camille Denis Élise Émile Estelle Étienne Eugénie \
  >     Félix Gaston Henri Isaac Jules Karl Léon Marc Noël Oscar Paul René Simon
  >   do echo "- m $n 1830"; done
  >   echo end
  > } > cavry.gw
  $ gwc -bd . cavry.gw > /dev/null 2>&1

  $ ./gwd-cgi.sh "b=cavry&m=N&o=i&v=Cavry&t=A" < /dev/null > page.html
  $ grep -oE '<a id="ai[0-9A-F]+">[^<]*</a>' page.html | sed 's/<[^>]*>//g' | tr -d '\n'; echo
  ABCDEFGHIJKLMNOPRS
  $ grep -oE '<a href="#ai[0-9A-F]+">[^<]*</a>' page.html | sed 's/<[^>]*>//g' | tr -d '\n'; echo
  ABCDEFGHIJKLMNOPRS
