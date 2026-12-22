#!/usr/bin/env bash
set -euo pipefail

: ${HTTP_COOKIE=""}
: ${CONTENT_TYPE="text/html; encoding UTF-8"}
: ${HTTP_ACCEPT_LANGUAGE="en"}
: ${HTTP_ACCEPT_ENCODING="UTF-8"}
: ${HTTP_REFERER=""}
: ${HTTP_USER_AGENT="Oz"}
: ${SCRIPT_NAME="wicked"}

# The assets of the sources, a dependency of the tests: they run again when a
# template changes. The path is relative because the pages print it.
GW_PREFIX="../../hd"

# HACK: Always use english language for reproductibilty.
export LANG="en.UTF-8"

QUERY_STRING="${1-}"

echo "=========== QUERY_STRING: $QUERY_STRING ========="

export HTTP_COOKIE
export CONTENT_TYPE
export HTTP_ACCEPT_LANGUAGE
export HTTP_ACCEPT_ENCODING
export HTTP_REFERER
export HTTP_USER_AGENT
export QUERY_STRING
export SCRIPT_NAME

gwd \
  --predictable-mode \
  --cgi \
  --gw-prefix "$GW_PREFIX" \
  --bd . \
  2>/dev/null
