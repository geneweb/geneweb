{
  lib,
  buildDunePackage,
  alcotest,
  ancient,
  brotli,
  cmdliner,
  crunch,
  base64,
  pcre2,
  benchmark,
  calendars,
  dune-site,
  camlp-streams,
  decompress,
  fmt,
  logs,
  logs-syslog,
  markup,
  ounit,
  ppx_blob,
  ppx_deriving,
  qcheck,
  qcheck-alcotest,
  stdlib-shims,
  uutf,
  uunf,
  uucp,
  re,
  uri,
  yojson,
  digestif,
  pp_loc,
  ptime,
  ipaddr,
  geneweb-compat,
  geneweb-http,
  gitMinimal,
}:

buildDunePackage {
  pname = "geneweb";
  version = "dev";
  src = lib.cleanSource ../.;
  doCheck = true;

  nativeBuildInputs = [
    brotli
    crunch
  ];

  nativeCheckInputs = [ gitMinimal ];

  buildInputs = [
    alcotest
    qcheck
    qcheck-alcotest
  ];

  propagatedBuildInputs = [
    geneweb-compat
    geneweb-http
    ancient
    base64
    cmdliner
    pcre2
    benchmark
    calendars
    dune-site
    camlp-streams
    decompress
    fmt
    logs
    logs-syslog
    markup
    ounit
    ppx_blob
    ppx_deriving
    stdlib-shims
    uutf
    uunf
    uucp
    re
    uri
    yojson
    digestif
    pp_loc
    ptime
    ipaddr
  ];

  postPatch = "patchShebangs test/gwd/gwd-cgi.sh";
}
