#!/bin/bash
# Follow and bump what GeneWeb ships or pins, outside Dependabot.
#
# usage: etc/deps.sh                        list the newer releases
#        etc/deps.sh -bump NAME [VERSION]   bump a library (default: the latest)
#
# The JS/CSS libraries are those the templates load from jsDelivr, which serves
# the files of the npm packages: their addresses hold the versions, there is no
# other list. NAME is the one of the listing (chart, datatables...).
#
# The listing also tells the security advisories open on the shipped versions,
# the minified files of hd/etc without jsDelivr address, hence not followed, and
# the newer ocamlformat (.ocamlformat) and opam (release.yml).
#
# -bump downloads the files from jsDelivr, compares them with the npm release,
# then replaces the local copies, and in the templates the versions and hashes.
# Nothing is changed when a step fails.

set -u
cd "$(dirname "$0")/.." || exit 1
registry=https://registry.npmjs.org
cdn=https://cdn.jsdelivr.net/npm
stable='[0-9]+\.[0-9]+\.[0-9]+'

get() { curl -fsSL --compressed --max-time 60 "$@"; }
die() { echo "$*" >&2; exit 1; }

# datatables.net-bs5 -> datatables, @fortawesome/fontawesome-free -> fontawesome
short() { sed -E 's|^@[^/]*/||; s/\.(js|net)//; s/-(bs5|free)$//' <<<"$1"; }

latest_of() {
  get "$registry/$1" | grep -oE '"latest":"[^"]+"' | head -1 | cut -d'"' -f4
}

sri() {
  printf "$(sha384sum <"$1" | cut -d' ' -f1 | sed 's/../\\x&/g')" | base64 -w0
}

# hd/etc/js/datatables.min.js for .../js/dataTables.min.js
local_of() {
  local base=${1##*/}
  base=${base,,}
  echo "hd/etc/${base##*.}/$base"
}

# "package version path" lines
files=$(grep -rhoE --include='*.txt' "$cdn/[^\"'% ]+" hd/etc |
  sed -nE "s|^$cdn/(@?[^@]+)@($stable)/(.*)|\1 \2 \3|p" | sort -u)

list() {
  local query= name version json latest missed page repo file
  # only templm loads jQuery, from its local copy: its advisories are enough
  while read -r name version; do
    query="$query,\"$name\":[\"$version\"]"
    # the Bootstrap 5 integrations follow the version of their library
    case $name in jquery | *-bs5) continue ;; esac
    json=$(get "$registry/$name") || { echo "$name: no answer"; continue; }
    latest=$(grep -oE '"latest":"[^"]+"' <<<"$json" | head -1 | cut -d'"' -f4)
    [ "$latest" != "$version" ] || continue
    # "time" maps each version to its date: keep the stable ones from ours
    # to the latest
    missed=$(grep -oE "\"$stable\":\"[0-9]{4}-[0-9]{2}-[0-9]{2}T" <<<"$json" |
      tr -d '"T' | sed 's/:/ /' | sort -uV |
      awk -v v="$version" -v l="$latest" \
        'seen { printf "  %s (%s)", $1, $2 } $1 == v { seen = 1 } $1 == l { exit }')
    page=$(grep -oE '"repository":\{[^}]*\}' <<<"$json" | tail -1 |
      grep -oE 'github\.com/[^"/]+/[^"/]+' | sed 's/\.git$//')
    # DataTables has its own page of releases
    case $name in
    datatables.net*) page=https://cdn.datatables.net/releases.html ;;
    *) page=https://$page/releases ;;
    esac
    printf '%s %s ->%s\n  %s\n' "$(short "$name")" "$version" "$missed" "$page"
  done < <(
    cut -d' ' -f1,2 <<<"$files" | sort -u
    sed -nE "s|.*jQuery v($stable).*|jquery \1|p" hd/etc/js/jquery.min.js
  )

  while read -r repo version; do
    latest=$(git ls-remote --tags --refs "https://github.com/$repo" |
      sed -nE "s|.*refs/tags/($stable)$|\1|p" | sort -V | tail -1)
    [ "$latest" = "$version" ] ||
      printf '%s %s -> %s\n  %s\n' "${repo#*/}" "$version" \
        "${latest:-no answer}" "https://github.com/$repo/releases"
  done <<END
ocaml-ppx/ocamlformat $(sed -nE 's/^version *= *//p' .ocamlformat)
ocaml/opam $(sed -nE "s|.*opam/releases/download/($stable)/.*|\1|p" .github/workflows/release.yml | head -1)
END

  echo "Security advisories:"
  json=$(get -H 'Content-Type: application/json' -d "{${query#,}}" \
    "$registry/-/npm/v1/security/advisories/bulk") || die "  no answer"
  grep -oE '"(url|title|severity)":"[^"]*"' <<<"$json" | cut -d'"' -f4 |
    paste - - - | grep . || echo "  none"

  for file in hd/etc/js/*[.-]min.js hd/etc/css/*[.-]min.css; do
    [ "${file##*/}" = jquery.min.js ] ||
      grep -qiE "/${file##*/}\$" <<<"$files" || echo "Not followed: $file"
  done
}

bump() {
  local want=$1 to=${2:-} name version path dest new old edits= n=0
  local -a dests=()
  tmp=$(mktemp -d) || exit 1
  trap 'rm -rf "$tmp"' EXIT
  while read -r name version path; do
    [ "$(short "$name")" = "$want" ] || continue
    [ -n "$to" ] || to=$(latest_of "$name")
    [ -n "$to" ] || die "$name: no answer"
    [ "$to" != "$version" ] || die "$want is already at $to"
    dest=$(local_of "$path")
    old=$(sri "$dest")
    grep -rqF --include='*.txt' "$old" hd/etc ||
      die "$dest is not the file of $name $version (reduced or edited copy): bump it by hand"
    new=$tmp/$((n += 1))
    get "$cdn/$name@$to/$path" >"$new" ||
      die "$name@$to/$path: not on jsDelivr"
    # the file of the CDN is the one of the release
    mkdir -p "$tmp/$name@$to"
    [ -f "$tmp/$name@$to/package.json" ] ||
      get "$registry/$name/-/${name##*/}-$to.tgz" |
      tar xz -C "$tmp/$name@$to" --strip-components=1
    cmp "$tmp/$name@$to/$path" "$new" ||
      die "$name@$to/$path: jsDelivr and npm differ"
    echo "$dest $to$(cmp -s "$dest" "$new" && echo ' (same content)')"
    dests+=("$dest")
    edits="$edits
s|/$name@$version/|/$name@$to/|g
s|$old|$(sri "$new")|g
s|/${dest##*/}?version=$version|/${dest##*/}?version=$to|g"
  done <<<"$files"
  [ "$n" -gt 0 ] || die "unknown library: $want
known: $(cut -d' ' -f1 <<<"$files" | while read -r name; do short "$name"; done | sort -u | paste -sd' ')"
  for ((n = 1; n <= ${#dests[@]}; n++)); do
    cat "$tmp/$n" >"${dests[n - 1]}"
  done
  grep -rlE --include='*.txt' "$cdn|\?version=$stable" hd/etc | xargs sed -i "$edits"
  git --no-pager diff --stat -- hd/etc
  echo "bump $want to $to"
}

case ${1:-} in
'') list ;;
-bump) [ $# -ge 2 ] || die "usage: $0 -bump NAME [VERSION]"; bump "$2" "${3:-}" ;;
*) die "usage: $0 [-bump NAME [VERSION]]" ;;
esac
