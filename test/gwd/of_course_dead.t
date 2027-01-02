A person "of course dead" (od) is displayed as one dead at an unknown date (0):
the same base, with one status then the other, gives the same pages.

  $ cat > zero.gw <<EOT
  > encoding: utf-8
  > gwplus 2
  > 
  > fam Martin Jean 1850 0 + Petit Rose 0 0
  > beg
  > - m Paul 1880 0
  > - f Lea 1882 0 #dp Granville
  > - m Luc 1884 1950
  > end
  > EOT
  $ sed -e 's/ 1850 0 / 1850 od /' -e 's/ 0 0$/ 0 od/' -e 's/1880 0$/1880 od/' \
  >   -e 's/1882 0 /1882 od /' zero.gw > course.gw
  $ grep -c ' od' course.gw
  3
  $ for b in zero course; do gwc -bd . $b.gw -o $b > /dev/null 2>&1; sleep 1; done
  $ page () {
  >   ./gwd-cgi.sh "b=$1&$2" |
  >     sed -e "s/b=$1/b=base/g" -e "s/\"$1\"/\"base\"/g" -e '/escache/s/[0-9]\{9,\}/TIME/g'
  > }
  $ compare () {
  >   page zero "$1" > zero.html
  >   page course "$1" > course.html
  >   diff zero.html course.html &&
  >     echo "$1: same, $(grep -ciE 'died|†|18[58][0-9]–' zero.html) lines with a death"
  > }
  $ for q in "p=jean&n=martin" "p=rose&n=petit" "p=paul&n=martin" "p=lea&n=martin" \
  >   "m=N&v=martin" "m=P&v=paul" "m=A&t=T&v=2&p=paul&n=martin" \
  >   "m=A&t=G&v=2&p=paul&n=martin" "m=D&t=L&v=2&p=jean&n=martin" \
  >   "m=D&t=N&v=2&p=jean&n=martin" "m=C&p=paul&n=martin"; do compare "$q"; done
  p=jean&n=martin: same, 7 lines with a death
  p=rose&n=petit: same, 7 lines with a death
  p=paul&n=martin: same, 8 lines with a death
  p=lea&n=martin: same, 8 lines with a death
  m=N&v=martin: same, 5 lines with a death
  m=P&v=paul: same, 1 lines with a death
  m=A&t=T&v=2&p=paul&n=martin: same, 4 lines with a death
  m=A&t=G&v=2&p=paul&n=martin: same, 5 lines with a death
  m=D&t=L&v=2&p=jean&n=martin: same, 6 lines with a death
  m=D&t=N&v=2&p=jean&n=martin: same, 1 lines with a death
  m=C&p=paul&n=martin: same, 4 lines with a death
