#!/bin/sh
cd "$(dirname "$0")" || exit 1
exec gw/gwsetup -gd gw "$@"
