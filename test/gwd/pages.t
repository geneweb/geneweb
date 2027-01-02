The pages of gwd on the galichet database, asked by a wizard. Each one must be
the page asked for, complete, without error in its template nor in the log.
Only the requests that fail are printed, with what is wrong.

  $ gwc -bd . ../galichet.gw > /dev/null 2>&1
  $ gwu -bd . galichet -o before.gw

  $ export GWD_OPTS= GWD_LOG=gwd.log
  $ check () {
  >   while read -r q; do
  >     wrong=$(
  >       ./gwd-cgi.sh "b=galichet&$q" < /dev/null > page.html || echo "gwd failed"
  >       sed -n '2{/^Status:/p;}' page.html
  >       grep -q '</html>' page.html || echo "truncated page"
  >       ! grep -q 'id="welcome"' page.html || echo "welcome page instead"
  >       grep -oE '%(get_var\.[^?<"]*|((foreach|apply);)?[a-z_][a-z_.]+)\?' page.html | LC_ALL=C sort -u
  >       grep -o 'nb_errors = [1-9][0-9]*' page.html
  >       grep '^ERROR' gwd.log
  >     )
  >     test -z "$wrong" || printf '%s\n%s\n' "$q" "$wrong"
  >   done | tr -d '\r'
  > }

What this check sees: an unknown variable in a template, printed or in a
condition, an unknown mode, an unknown person, a missing parameter.

  $ mkdir -p etc/galichet
  $ echo '%nobody;%if;(nobody.name="x")x%end;%query_time;</html>' > etc/galichet/broken.txt
  $ check <<EOF
  > m=H&v=broken
  > m=NOSUCHMODE
  > m=A&p=nobody&n=nobody
  > m=DEL_IND
  > EOF
  m=H&v=broken
  %nobody?
  nb_errors = 2
  m=NOSUCHMODE
  welcome page instead
  m=A&p=nobody&n=nobody
  welcome page instead
  m=DEL_IND
  Status: 400 Bad Request
  truncated page

The page gives to the wizards the errors of its templates, with their place, the
same one once however many times it is met. The argument of a macro may be the
name of a variable of set_var.

  $ laurent="p=laurent&n=geruzet"
  $ cat > etc/galichet/trl.txt <<'EOF'
  > %for;i;0;3;%if;(nobody.name="x")x%end;%end;
  > %apply;setvar(known,"a")%apply;getvar(known)
  > %nobody; %apply;nomacro(1) %foreach;noloop;%end;
  > %if;("x</script>">1)x%end;
  > EOF
  $ ./gwd-cgi.sh "b=galichet&$laurent" < /dev/null > page.html
  $ sed -n '/id="templ_errors_title"/p;/^<tr><td><code>/p' page.html
  <h2 class="modal-title fs-5" id="templ_errors_title">Template errors: 5 (7 occurrences)</h2>
  <tr><td><code>galichet/trl.txt:1</code></td><td>unbound variable: nobody.name</td><td class="text-end">×3</td></tr>
  <tr><td><code>galichet/trl.txt:3</code></td><td>unbound variable: nobody</td><td class="text-end"></td></tr>
  <tr><td><code>galichet/trl.txt:3</code></td><td>unknown macro: nomacro</td><td class="text-end"></td></tr>
  <tr><td><code>galichet/trl.txt:3</code></td><td>unknown loop: noloop</td><td class="text-end"></td></tr>
  <tr><td><code>galichet/trl.txt:4</code></td><td>int value expected (Found = x&#60;/script&#62;)</td><td class="text-end"></td></tr>
  $ GWD_OPTS=--debug ./gwd-cgi.sh "b=galichet&$laurent" < /dev/null > page.html
  $ grep -o 'Template error:.*' gwd.log | tr '\\' /
  Template error: ./etc/galichet/trl.txt:1: unbound variable: nobody.name (base galichet, page "")
  Template error: ./etc/galichet/trl.txt:3: unbound variable: nobody (base galichet, page "")
  Template error: ./etc/galichet/trl.txt:3: unknown macro: nomacro (base galichet, page "")
  Template error: ./etc/galichet/trl.txt:3: unknown loop: noloop (base galichet, page "")
  Template error: ./etc/galichet/trl.txt:4: int value expected (base galichet, page "")
  $ rm etc/galichet/trl.txt

Persons: Laurent has three families and a sister, Anthoine no grandparents,
Marie no parents.

  $ check <<EOF
  > $laurent
  > p=anthoine&n=geruzet
  > p=marie&n=dupond
  > m=PERSO&$laurent
  > m=F&$laurent
  > EOF

Each module of the person page, with all its options.

  $ check <<EOF
  > $laurent&p_mod=a1a2a3a4
  > $laurent&p_mod=c1c2
  > $laurent&p_mod=d1
  > $laurent&p_mod=f1f2f3f4
  > $laurent&p_mod=g1g2
  > $laurent&p_mod=h1h2h3h4h5
  > $laurent&p_mod=i1i2i3
  > $laurent&p_mod=l1
  > $laurent&p_mod=n1n2
  > $laurent&p_mod=p1p2p3p4p5
  > $laurent&p_mod=r1r2
  > $laurent&p_mod=s1s2
  > $laurent&p_mod=u1u2u3u4u5
  > EOF

Ancestors and descendants.

  $ check <<EOF
  > m=A&$laurent
  > m=A&$laurent&t=A&v=5&sp=1
  > m=A&$laurent&t=C&v=5
  > m=A&$laurent&t=FC&v=5
  > m=A&$laurent&t=G&v=3&maxv=19&siblings=on&alias=on&parents=on&rel=on&witn=on&notes=on&src=on&hide=on
  > m=A&$laurent&t=H&v=5
  > m=A&$laurent&t=I&v=5
  > m=A&$laurent&t=M&v=5
  > m=A&$laurent&t=T&v=5
  > m=A&$laurent&t=T&t1=7&v=5
  > m=A&$laurent&t=T&t1=CT&v=5&sosa=on
  > m=A&$laurent&t=T&t1=h6&v=5
  > m=A&$laurent&t=T&t1=m&v=5
  > m=A&$laurent&t=Z&v=6&maxv=19&num=on&birth=on&birth_place=on&marr=on&marr_date=on&marr_place=on&child=on&death=on&death_place=on&age=on&occu=on&repeat=on&gen=1&ns=1&hl=1
  > m=D&$laurent
  > m=D&$laurent&t=A&num=on&v=3
  > m=D&$laurent&t=D&v=3
  > m=D&$laurent&t=I&v=3&num=on&birth=on&birth_place=on&marr=on&marr_date=on&marr_place=on&child=on&death=on&death_place=on&age=on&occu=on&gen=1&ns=1&hl=1
  > m=D&$laurent&t=L&v=3&maxv=3&siblings=on&alias=on&parents=on&rel=on&witn=on&notes=on&src=on&hide=on
  > m=D&$laurent&t=TV&v=3
  > m=D&$laurent&t=V&v=3
  > EOF

Cousins and relationships: Laurent and his sister, Laurent and his wife.

  $ check <<EOF
  > m=C&$laurent
  > m=C&$laurent&t=AN
  > m=C&$laurent&v1=2&v2=2
  > m=LIFELINES&$laurent
  > m=LIFELINES&$laurent&v=6
  > m=LIFELINES&p=marie&n=dupond&v=1
  > m=R&$laurent
  > m=R&p1=laurent&n1=geruzet&p2=marie-jeanne&n2=geruzet
  > m=RL&p=jacques&n=geruzet&l1=1&p1=laurent&n1=geruzet&l2=1&p2=marie-jeanne&n2=geruzet
  > m=RLM&p1=laurent&n1=geruzet&p2=marie&n2=dupond
  > m=RLM&only=on&p1=laurent&n1=geruzet&p2=marie&n2=dupond&t2=*
  > m=RM&p1=laurent&n1=geruzet&p2=marie&n2=dupond
  > EOF

Searches, lists, anniversaries and statistics.

  $ check <<EOF
  > m=AD
  > m=AM
  > m=AN
  > m=AN&v=1
  > m=ANM
  > m=AS
  > m=CAL
  > m=H&v=conf
  > m=HIST&k=20
  > m=ISOLATED
  > m=L&data=place&lv=Australie
  > m=LB&k=30
  > m=LD&k=30
  > m=LL&k=30
  > m=LM&k=30
  > m=N&tri=A
  > m=N&tri=F
  > m=N&v=geruzet
  > m=OA&k=30
  > m=OE&k=30
  > m=P&tri=A
  > m=P&tri=F
  > m=PLACES
  > m=PLACES&lv=Australie
  > m=POP_PYR
  > m=S&pn=anthoine+geruzet
  > m=STAT
  > m=STATS
  > m=TT
  > m=TT&p=*
  > EOF

Notes and galleries.

  $ check <<EOF
  > m=GALLERY&f=Gallery
  > m=LINKED&$laurent
  > m=MISC_NOTES
  > m=MISC_NOTES_SEARCH&s=syntax
  > m=MOD_GALLERY&f=Gallery
  > m=MOD_NOTES&f=
  > m=MOD_NOTES&f=Chantal
  > m=NOTES
  > m=NOTES&v=1
  > m=NOTES&f=Chantal
  > EOF

Edit forms.

  $ check <<EOF
  > m=ADD_FAM
  > m=ADD_FAM&$laurent
  > m=ADD_PAR&p=marie&n=dupond
  > m=CHG_CHN&$laurent
  > m=DEL_FAM&$laurent&f=1
  > m=DEL_IND&$laurent
  > m=HIST_CLEAN&f=laurent.0.geruzet
  > m=MEDIA
  > m=MEDIA&$laurent
  > m=MOD_FAM&$laurent&f=1
  > m=MOD_IND&$laurent
  > m=MRG&$laurent
  > m=MRG_DUP&$laurent
  > EOF

Dictionaries and checks of the data.

  $ check <<EOF
  > m=CHK_DATA&d_fn=1&d_sn=1&d_pl=1&d_sr=1&e_ic=1&e_ms=1&e_nb=1
  > m=GWD_STATS
  > m=MOD_DATA&data=fn
  > m=MOD_DATA&data=occu
  > m=MOD_DATA&data=place
  > m=MOD_DATA&data=place&s=Australie
  > m=MOD_DATA&data=sn
  > m=MOD_DATA&data=src
  > m=OCCU_TERMS
  > m=PLACE_TERMS
  > m=SOURCE_TERMS
  > m=UNKNOWN&ph=
  > EOF

The unions and the children the fanchart shows under its central person: the
length of each union, the forms of the wizards, and what tells the children who
have a union or descendants.

  $ page () { ./gwd-cgi.sh "b=galichet&$1"; }
  $ page "m=A&$laurent&t=FC&v=2" | sed -n '/^var spouses/,/^window/p' |
  > grep -oE '"(SP|CH)[0-9]"|"(marriage_length|nb_families|nb_children|family|sex)":"?[0-9]*|"mod_fam"'
  "SP0"
  "marriage_length":"21
  "mod_fam"
  "SP1"
  "marriage_length":"3
  "mod_fam"
  "SP2"
  "marriage_length":"18
  "mod_fam"
  "CH0"
  "family":1
  "sex":0
  "nb_families":1
  "nb_children":1

The quotes of a place are escaped in the data of the fanchart, also in its
subplace and in its main place.

  $ cat > quote.gw <<EOF
  > gwplus
  > 
  > fam Orleans Gaston 1842 1922 #dp _[steamer_"Massilia"]_-_"South"_Atlantic + Braganca Isabel 1846
  > EOF
  $ gwc -bd . -o quote quote.gw > /dev/null 2>&1
  $ ./gwd-cgi.sh "b=quote&p=gaston&n=orleans&m=A&t=FC&v=1" | grep -oE '"death_(place|sub|main)":"[^"]*",'
  "death_place":"steamer &#34;Massilia&#34; - &#34;South&#34; Atlantic",
  "death_sub":"steamer &#34;Massilia&#34;",
  "death_main":"&#34;South&#34; Atlantic",

The person picker sorts the homonyms by date: the father, born in 1640, comes
before the son, whatever their numbers.

  $ page "m=PNOC_LOOKUP&q=geruzet/anthoine" | grep -oE '"label":"Anthoine Geruzet[.0-9]*' | head -1
  "label":"Anthoine Geruzet.1

The link of a person, pasted in a form, is looked up by its key or its index.

  $ page "m=PNOC_LOOKUP&exact=1&fn=anthoine&sn=geruzet&oc=1" | grep -o '^\[{.*' > key.json
  $ grep -oE '^\[\{"fn":"Anthoine","sn":"Geruzet","oc":1' key.json
  [{"fn":"Anthoine","sn":"Geruzet","oc":1
  $ i=$(grep -oE '"i":"[0-9]+"' key.json | head -1 | tr -dc 0-9)
  $ page "m=PNOC_LOOKUP&exact=1&i=$i" | grep -o '^\[{.*' | cmp - key.json
  $ page "m=PNOC_LOOKUP&exact=1&i=999999" | grep -o '^\[\]'
  []

The title of the pages of the pyramids is plain text.

  $ for t in "" "&t=D"; do page "m=POP_PYR$t" | grep -c '<title>[^<]*</title>'; done
  1
  1

The places as m=PLACES asks for them in JSON: a level, a search, then the
surnames of the places received.

  $ page "m=PLACES&json=list&lv=Australie" > places.json
  $ grep -oE 'Nouvelle-Galles|Queensland' places.json | LC_ALL=C sort -u
  Nouvelle-Galles
  Queensland
  $ page "m=PLACES&json=list&k=Brisbane" | grep -o Brisbane | sort -u
  Brisbane
  $ ids=$(sed -n 's/.*"i":\[\([0-9,]*\)\].*/\1/p' places.json)
  $ page "m=PLACES&json=sn&g=$ids" | grep -oE 'Galichet|femme[12]' | LC_ALL=C sort -u
  Galichet
  femme1
  femme2

A new order of the families, the events or the titles is refused when the
stored one changed since the window was opened (prev), and when it contradicts
the dates.

  $ for m in CHG_FAM_ORD_OK CHG_EVT_IND_ORD_OK CHG_EVT_FAM_ORD_OK CHG_TIT_ORD_OK; do
  >   page "m=$m&$laurent&o=0&prev=0" | grep -o '"message":"This list has changed'
  > done
  "message":"This list has changed
  "message":"This list has changed
  "message":"This list has changed
  "message":"This list has changed
  $ page "m=CHG_FAM_ORD_OK&$laurent&o=12,11,13&prev=11,12,13" | grep -o '"message":"This order contradicts the union dates'
  "message":"This order contradicts the union dates

The value of a %let; may come from a loop, and hold another %let;.

  $ echo '%let;keys;%foreach;env_binding;%env.key;,%end;%in;%let;x;%let;y;ab%in;%y;c%in;(%x;) (%keys;)' > etc/galichet/loop.txt
  $ page "m=H&v=loop" | tr '(,)' '\n' | grep -xE 'abc|v'
  abc
  v

None of these requests changed the base.

  $ gwu -bd . galichet -o after.gw
  $ cmp before.gw after.gw

With a file of passwords, the forms ask for one, and the wizards have notes.

  $ echo "hg:secret:Henri" > wizards.txt
  $ cat >> galichet.gwf <<EOF
  > authorized_wizards_notes=yes
  > wizard_passwd_file=wizards.txt
  > EOF
  $ check <<EOF
  > m=MOD_IND&$laurent
  > w=hg:secret&m=MOD_IND&$laurent
  > w=hg:secret&m=CONN_WIZ
  > w=hg:secret&m=MOD_WIZNOTES&f=hg
  > w=hg:secret&m=WIZNOTES
  > EOF
  m=MOD_IND&p=laurent&n=geruzet
  Status: 401 Unauthorized

The welcome page shows either classic password controls or the OIDC sign-in.

  $ ./gwd-cgi.sh "b=galichet" > classic.html
  $ grep -q 'name="w"' classic.html
  $ grep -q 'w=w' classic.html
  $ ! grep -q 'm=OIDC_LOGIN' classic.html
  $ cat >> galichet.gwf <<EOF
  > oidc_provider_url=https://identity.example/realms/geneweb
  > oidc_client_id=geneweb
  > oidc_client_secret=secret
  > oidc_redirect_uri=https://example.org/galichet
  > EOF
  $ ./gwd-cgi.sh "b=galichet" > oidc.html
  $ grep -q 'm=OIDC_LOGIN' oidc.html
  $ ! grep -q 'name="w"' oidc.html
  $ ! grep -q 'w=w' oidc.html
