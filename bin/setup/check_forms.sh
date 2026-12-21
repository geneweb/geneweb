#!/bin/sh
# Check that the gwsetup forms only send options the tools accept.
#
# usage: bin/setup/check_forms.sh [BIN_DIR]
#   BIN_DIR: directory of the built tools (default: _build/install/default/bin)
#
# For each form, every field name is turned into the option gwsetup passes
# (name -> -name, key1/key2 -> -key, ...) and looked up in the output of
# "<tool> -help". An option the tool does not know makes it exit with
# "unknown option" when gwsetup runs it: the script lists them and exits 1.

set -u
here=$(dirname "$0")
lang="$here/statics/lang"
bin=${1:-_build/install/default/bin}
status=0

# fields gwsetup consumes itself, or turns into the tool's anonymous argument
ignored=' anon anon_a anon_b lang opt od fname fn_a fn_b oc_a oc_b sn_a sn_b bd ot robots body_prop sel '

# form tool [included forms...]
check() {
  form=$1
  tool=$2
  shift 2
  exe="$bin/$tool"
  if [ ! -x "$exe" ]; then
    echo "skip $form: $exe not found"
    return
  fi
  help=$("$exe" -help 2>&1)
  names=$(for f in "$lang/$form" "$@"; do
            grep -oiE 'name="?[A-Za-z_][A-Za-z0-9_-]*' "$f" | sed -E 's/^name="?//I'
          done | sort -u)
  for n in $names; do
    case "$ignored" in *" $n "*) continue ;; esac
    if [ "$n" = help ]; then
      echo "$form: field \"help\" makes $tool print its usage and do nothing"
      status=1
      continue
    fi
    opt="-$(echo "$n" | sed -E 's/^(key|sn|sep|o)[1-9]$/\1/')"
    if ! printf '%s\n' "$help" | grep -qE -- "^ *$opt( |$)"; then
      echo "$form: field \"$n\" -> $opt, unknown to $tool"
      status=1
    fi
  done
}

check anoma.htm anoma
check cache_files.htm cache_files
check connex.htm connex
check consang.htm consang
check ged2gwb.htm ged2gwb
check gwb2ged.htm gwb2ged
check gwc.htm gwc
check gwdiff.htm gwdiff
check gwfix.htm gwfixbase
check gwu.htm gwu "$lang/gwexport.htm"
check update_nldb.htm update_nldb

[ $status = 0 ] && echo "gwsetup forms: all fields are known options"
exit $status
