The books of names, places, sources… (m=MOD_DATA).

  $ page () { ./gwd-cgi.sh "b=$1&m=$2"; }
  $ key () { page $1 "$2" | grep -o 'id="k[0-9]*"' | tr -dc '0-9'; }

A surname with a particle is in the page of its name without it: the list of its
persons links to this page, and a correction longer than the prefix only by its
particle is done.

  $ cat > foy.gw <<EOT
  > encoding: utf-8
  > 
  > fam de_Foy Jean + Roux Anne
  > beg
  > - h Paul
  > end
  > EOT
  $ gwc -bd . foy.gw > /dev/null 2>&1
  $ page foy "MOD_DATA&data=sn&s=Foy" | grep -o 'data-entry="[^"]*"'
  data-entry="Foy (de)"
  $ foy=$(key foy "MOD_DATA&data=sn&s=Foy")
  $ page foy "L&data=sn&key=$foy" | grep -oE 'MOD_DATA&data=sn&key=[0-9]+&s=[^"]*' | sed 's/key=[0-9]*/key/'
  MOD_DATA&data=sn&key&s=Foy
  $ page foy "MOD_DATA_OK&ajax=1&data=sn&key=$foy&s=Foy&nx_input=de+Ay" | grep -oE '"success":[a-z]*|&s=[^#]*#'
  "success":true
  &s=Ay#
