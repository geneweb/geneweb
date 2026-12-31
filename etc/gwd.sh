#!/bin/sh
cd "$(dirname "$0")" || exit 1
# Load all the plugins, unless the arguments already choose them
PLUGINS=--load-all-plugins
case " $* " in
  *" -plugin"*|*" --load-plugins"*|*" --load-all-plugins"*) PLUGINS= ;;
esac
exec gw/gwd --log log.txt $PLUGINS "$@"
