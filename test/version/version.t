At its start gwd tells the tag it is built from. Out of a clean tag come the
number of commits made since, their last one and a modified tree.

  $ unset $(git rev-parse --local-env-vars)
  $ export GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1
  $ git init -q
  $ git config user.name test
  $ git config user.email test@example.com
  $ commit () { git add version.txt && git commit -q -m "$1"; }
  $ version () { bash ../../lib/generate_version.sh version.txt | sed -n 's/-g[0-9a-f]\{7\}/-gSHA/; /ver/p'; }
  $ echo 'let ver_short = "%VER_SHORT%"' > version.txt
  $ echo 'let ver = "7.1.0~beta3"' >> version.txt
  $ commit beta3
  $ git tag -a v7.1.0-beta3 -m beta3
  $ version
  let ver_short = "7.1.0~beta3"
  let ver = "7.1.0-beta3"
  $ echo >> version.txt
  $ version
  let ver_short = "7.1.0~beta3"
  let ver = "7.1.0-beta3-0-gSHA-dirty"
  $ commit next
  $ version
  let ver_short = "7.1.0~beta3"
  let ver = "7.1.0-beta3-1-gSHA"
  $ echo >> version.txt
  $ version
  let ver_short = "7.1.0~beta3"
  let ver = "7.1.0-beta3-1-gSHA-dirty"

The profile of dune is given by its rule: "release" is optimized, "dev" is not.

  $ echo 'let profile = "%PROFILE%"' > profile.txt
  $ bash ../../lib/generate_version.sh profile.txt release
  let profile = "release"

A tag without annotation counts too.

  $ commit testing
  $ git tag v7.1.0-testing
  $ version
  let ver_short = "7.1.0~beta3"
  let ver = "7.1.0-testing"
