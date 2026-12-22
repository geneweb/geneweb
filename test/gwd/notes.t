The notes of the galichet database, each written for an issue.

  $ gwc -bd . ../galichet.gw > /dev/null 2>&1
  $ page () { ./gwd-cgi.sh "b=galichet&$1"; }

The welcome page has a button to the notes that other notes link to.

  $ page "" | grep -o 'm=MISC_NOTES"' | sort -u
  m=MISC_NOTES"
  $ page "m=MISC_NOTES" | grep -oE 'm=(NOTES|GALLERY)&f=[A-Za-z]+' | LC_ALL=C sort -u
  m=GALLERY&f=Gallery
  m=NOTES&f=Andre
  m=NOTES&f=Chantal
  m=NOTES&f=copynotesdb

The pages linking to a person; the title of this page is plain text (#2998).

  $ page "m=LINKED&p=laurent&n=geruzet" > linked.html
  $ grep '<title>' linked.html
  <title>Linked pages: Laurent Geruzet</title>
  $ grep -oE 'm=NOTES&f=[A-Za-z]+' linked.html | sort -u
  m=NOTES&f=Chantal

A text in brackets that is not a link is kept, and so is what comes before it
(#2218).

  $ page "p=marie&n=dupond" > marie.html
  $ grep -oE 'je continue ma liste wiki|une ligne avec \[un commentaire entre crochets' marie.html | LC_ALL=C sort -u
  je continue ma liste wiki
  une ligne avec [un commentaire entre crochets

A <pre> block keeps its lines, in an HTML list and in a wiki one (#2221).

  $ page "p=anthoine&n=geruzet" | grep -o '^et une ligne terminale</pre>' | sort -u
  et une ligne terminale</pre>
  $ page "p=jean+pierre&n=galichet" | grep -o '^et une ligne terminale</pre>' | sort -u
  et une ligne terminale</pre>

An unknown person is told so on the welcome page (#2220).

  $ page "p=xxx&n=yyy" | grep -o 'Unknown person: [a-z ]*'
  Unknown person: xxx yyy
