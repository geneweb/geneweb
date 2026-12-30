The sources of a person: its own, that of each event in the order of the dates,
then those of its families. Jean married Rose twice, and his death, the date of
which is unknown, comes before his burial.

  $ cat > sources.gw <<EOT
  > encoding: utf-8
  > gwplus 2
  > 
  > fam Martin Jean #src srcPerson 1800 0 + Petit Rose 1802 0
  > src srcFamily
  > fevt
  > #marr 10/5/1825 #s srcFirst
  > #marr 3/6/1830 #s srcSecond
  > #marc 1/5/1825 #s srcContract
  > end fevt
  > 
  > pevt Martin Jean
  > #birt 1800 #s srcBirth
  > #deat #s srcDeath
  > #buri 4/7/1850 #s srcBurial
  > end pevt
  > EOT
  $ gwc -bd . sources.gw > /dev/null 2>&1
  $ ./gwd-cgi.sh "b=sources&p=jean&n=martin&p_mod=s2" |
  >   sed -n '/id="mod_sources"/,/<\/ul>/p' | grep -oE 'src[A-Z][a-z]+' | uniq
  srcPerson
  srcBirth
  srcContract
  srcFirst
  srcSecond
  srcDeath
  srcBurial
  srcFamily
