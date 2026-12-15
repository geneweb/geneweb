  $ ged2gwb -bd . SIMPLE.GED -o SIMPLE
  info  Config         SIMPLE.gwf created
  *** pass 1 (note)
  *** pass 2 (indi)
  *** pass 3 (fam)
  *** Trailer ok

  $ ged2gwb -bd . ALLGED.GED -o ALLGED
  info  Config         ALLGED.gwf created
  *** pass 1 (note)
  *** pass 2 (indi)
  *** pass 3 (fam)
  Not implemented typ = SUBN
  Not implemented typ = This
  *** Trailer ok
  Other parents for given name.0 surname
  - ?.9 ?
  - x.0 Adoptive mother
  => deleted in this family
  
  given name.0 surname's benediction before his/her birth
  
  given name.0 surname's death before his/her bat mitzvah
  
  given name.0 surname's benediction before his/her birth
  
  given name.0 surname's death before his/her bat mitzvah
  
  given name.0 surname married at age 0
  

  $ ged2gwb -bd . LTERCR.GED -o LTERCR
  info  Config         LTERCR.gwf created
  *** pass 1 (note)
  *** pass 2 (indi)
  *** pass 3 (fam)
  *** Trailer ok

  $ ged2gwb -bd . LTERLF.GED -o LTERLF
  info  Config         LTERLF.gwf created
  *** pass 1 (note)
  *** pass 2 (indi)
  *** pass 3 (fam)
  *** Trailer ok

  $ ged2gwb -bd . LTERCRLF.GED -o LTERCRLF
  info  Config         LTERCRLF.gwf created
  *** pass 1 (note)
  *** pass 2 (indi)
  *** pass 3 (fam)
  *** Trailer ok

  $ ged2gwb -bd . LTERLFCR.GED -o LTERLFCR
  info  Config         LTERLFCR.gwf created
  *** pass 1 (note)
  *** pass 2 (indi)
  *** pass 3 (fam)
  *** Trailer ok

Impossible days overflow into the next month, valid in their own calendar or not
  $ ged2gwb -bd . INVDATES.GED -o INVDATES
  info  Config         INVDATES.gwf created
  *** pass 1 (note)
  *** pass 2 (indi)
  Warning: invalid date "29 FEB 1965", read as 1/3/1965
  Warning: invalid date "31 APR 1900", read as 1/5/1900
  Warning: invalid date "@#DJULIAN@ 30 FEB 1700", read as 1/3/1700
  *** pass 3 (fam)
  *** Trailer ok
  Adding parents to isolated person: A.0 Invalid
  Adding parents to isolated person: B.0 Invalid
  Adding parents to isolated person: C.0 Invalid
  Adding parents to isolated person: D.0 Invalid
  Adding parents to isolated person: E.0 Invalid
  Adding parents to isolated person: F.0 Invalid

Check the support for ANSEL encoding 
  $ ged2gwb -bd . ANSEL.GED -o ANSEL
  info  Config         ANSEL.gwf created
  *** pass 1 (note)
  *** pass 2 (indi)
  *** pass 3 (fam)
  *** Trailer ok

Check the support for UTF-16 LE encoding without BOM mark.
  $ ged2gwb -bd . ULHCL.GED -o ULHCL
  Error: UTF-16LE encoding detected, not supported
  Convert to UTF-8 first:
  iconv -f UTF-16LE -t UTF-8 ULHCL.GED > ULHCL_UTF8.GED
  [2]

Check the support for UTF-16 LE encoding with BOM mark
  $ ged2gwb -bd . ULHBOMCL.GED -o ULHBOMCL
  Error: UTF-16LE encoding detected, not supported
  Convert to UTF-8 first:
  iconv -f UTF-16LE -t UTF-8 ULHBOMCL.GED > ULHBOMCL_UTF8.GED
  [2]

Check the support for UTF-16 BE encoding with BOM mark
  $ ged2gwb -bd . UHLBOMCL.GED -o UHLBOMCL
  Error: UTF-16BE encoding detected, not supported
  Convert to UTF-8 first:
  iconv -f UTF-16BE -t UTF-8 UHLBOMCL.GED > UHLBOMCL_UTF8.GED
  [2]

  $ ged2gwb -bd . SIMPLE.GED -o "foo bar"
  ged2gwb: "foo bar" is not a valid database name.
  Allowed characters: a..z, A..Z, 0..9, -
  [2]
