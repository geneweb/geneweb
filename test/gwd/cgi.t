  $ gwc -bd . ../galichet.gw > /dev/null 2>&1

  $ alias gwd-cgi="./gwd-cgi.sh"
  $ gwd-cgi | grep '</html>'
  </html>

  $ gwd-cgi "m=S&pn=galichet&p=&n=" | grep 'Galichet'
  <title>Galichet</title>
  <h1><a href="wicked?b=galichet&m=N&t=A&v=Galichet">Galichet</a></h1>
  <div>Display by<i class="fa fa-code-fork ms-3 me-1"></i>line (2)<i class="fa fa-arrow-down-a-z ms-3 me-1"></i><a href="wicked?b=galichet&m=N&v=Galichet&o=i"
  </script></div><div id="surname_by_branch"><dl><dt><a href="wicked?b=galichet&m=N&v=Galichet&br=1"
  </li></ul></li></ul></dd><dt><a href="wicked?b=galichet&m=N&v=Galichet&br=2"

  $ gwd-cgi "m=S&pn=galichot&p=&n=" | grep 'Galichot'
  [1]

The files out of the directories of the templates and of the languages cannot
be read:

  $ mkdir -p etc
  $ echo 'user:secret' > secret.auth
  $ echo 'secret' > secret.txt
  $ gwd-cgi "m=H&v=../secret.auth" | grep 'user:secret'
  [1]
  $ gwd-cgi "m=H&v=../secret" | grep '^secret'
  [1]
  $ gwd-cgi "m=H&v=secret&lang=." | grep '^secret'
  [1]

A base offers the languages of its variable `languages` only: another one is
ignored, whether asked by the URL or by the browser, whose next one is read,
else the default one of the base.

  $ printf 'default_lang=fr\nlanguages=fr, en\n' >> galichet.gwf
  $ served () { grep -Eo "<html lang=\"[a-z-]+\"|offered = '[^']*'"; }
  $ ./gwd-cgi.sh "b=galichet&lang=fr" | served
  <html lang="fr"
  offered = 'en,fr'
  $ ./gwd-cgi.sh "b=galichet&lang=es" | served
  <html lang="en"
  offered = 'en,fr'
  $ export HTTP_ACCEPT_LANGUAGE="es-ES,es;q=0.9,en;q=0.8"
  $ ./gwd-cgi.sh "b=galichet" | served
  <html lang="en"
  offered = 'en,fr'
  $ export HTTP_ACCEPT_LANGUAGE="es"
  $ ./gwd-cgi.sh "b=galichet" | served
  <html lang="fr"
  offered = 'en,fr'
