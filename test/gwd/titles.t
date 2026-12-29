The name of a person whose surname is the domain of its title, or ends with it
(#3323): short before the title, full anywhere else.

  $ cat > croy.gw <<EOF
  > encoding: utf-8
  > 
  > fam de_Croy Jean [*:duc:de_Croy:::] + Roux Anne
  > beg
  > - h Paul
  > - h Luc [*:comte:de_Croy:::]
  > end
  > 
  > fam Merode_de_Croy Louis [*:prince:de_Croy:::] + Blanc Rose
  > 
  > fam de_Croy Paul + Lenoir Marie
  > 
  > fam Grimaldi Rainier [Rainier_III:prince:de_Monaco:::] + Kelly Grace
  > 
  > rel de_Croy Luc
  > beg
  > - fost fath: Merode_de_Croy Louis
  > end
  > EOF
  $ gwc -bd . croy.gw > /dev/null 2>&1

The pages that print the title after the name: its text, without the tags, has
the name given then the title, and never the surname before the title. The one
of Louis Merode de Croy is cut, not dropped.
Only the requests that fail are printed.

  $ check () {
  >   while read -r name q; do
  >     ./gwd-cgi.sh "b=croy&$q" < /dev/null | tr '\r\n' '  ' |
  >       sed 's/<[^>]*>//g' | tr -s ' ' > text
  >     grep -qE "$name ?, ?(duc|comte|prince) de Croy" text || echo "$q: no title after $name"
  >     ! grep -qE "Croy ?, ?(duc|comte|prince) de Croy" text || echo "$q: surname before the title"
  >   done
  > }
  $ check <<EOF
  > Jean p=paul&n=de+croy&p_mod=p4
  > Jean p=anne&n=roux&p_mod=u4
  > Jean p=anne&n=roux&p_mod=u1
  > Jean p=anne&n=roux&p_mod=u2
  > Jean p=marie&n=lenoir&p_mod=u2
  > Jean p=paul&n=de+croy&p_mod=a2
  > Luc p=luc&n=de+croy&p_mod=a2
  > Jean m=A&t=L&v=2&p=paul&n=de+croy
  > Jean m=A&t=H&v=2&p=paul&n=de+croy
  > Jean m=A&t=N&v=2&p=paul&n=de+croy
  > Jean m=A&t=G&v=2&p=paul&n=de+croy
  > Jean m=A&t=M&v=2&p=paul&n=de+croy
  > Jean m=A&t=D&v=2&l=1&p1=jean&n1=de+croy&p=paul&n=de+croy
  > Jean m=A&t=Z&v=2&tt=1&p=paul&n=de+croy
  > Jean m=A&t=A&v=2&p=paul&n=de+croy
  > Jean m=D&t=L&v=1&p=jean&n=de+croy
  > Jean m=D&t=I&v=1&tt=1&p=jean&n=de+croy
  > Jean m=D&t=A&v=1&p=jean&n=de+croy
  > Luc m=D&t=D&v=1&p=jean&n=de+croy
  > Luc m=D&t=D&v=1&cgl=on&p=jean&n=de+croy
  > Jean m=R&p=anne&n=roux
  > Merode m=R&p=luc&n=de+croy
  > Luc m=R&p=louis&n=merode+de+croy
  > EOF

The two names, as the templates get them.

  $ mkdir -p etc/croy
  $ cat > etc/croy/trl.txt <<'EOF'
  > <p>full: %self;</p>
  > <p>short: %self.titled_name;,%title;</p>
  > EOF
  $ names () { ./gwd-cgi.sh "b=croy&$1" < /dev/null | grep -oE '<p>(full|short): .*</p>'; }
  $ names "p=jean&n=de+croy"
  <p>full: Jean de Croy</p>
  <p>short: Jean, <em>duc de Croy</em></p>
  $ names "p=louis&n=merode+de+croy"
  <p>full: Louis Merode de Croy</p>
  <p>short: Louis Merode, <em>prince de Croy</em></p>

A person known by another name under its title: this name before the title, its
own name anywhere else.

  $ names "p=rainier&n=grimaldi"
  <p>full: Rainier Grimaldi</p>
  <p>short: Rainier III, <em>prince de Monaco</em></p>
