  $ gwc -bd . ../galichet.gw
  gwc galichet -> ./galichet.gwb
  ok    Compile        1 file                                                 <1 s
  info  Config         galichet.gwf created
  ok    Link           35 persons, 15 families, 93 strings                    <1 s
  ok    Save           base and indexes                                       <1 s
  info  Deaths         8 persons set dead (0 alive, 8 of course dead, 0 unknown until now)
  ok    Check          35 persons                                             <1 s
  ok    Notes          links                                                  <1 s
  ok    Keys           unchanged                                              <1 s
  ok    Godparents     skipped                                                <1 s
  ok    Done           galichet                                               <1 s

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
