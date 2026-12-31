#!/bin/bash
# stop the previous gwsetup and gwd on the same ports
# start gwsetup and gwd
# minimize window
# open start page
#
# Environment variables, to run several instances side by side
# (use one bases directory and one pair of ports per instance):
#   GWD_PORT      port of gwd (default 2317)
#   GWSETUP_PORT  port of gwsetup (default 2316)
#   BASES_DIR     directory of the bases and logs (default: the default bases
#                 directory of gwd and gwsetup, and logs next to this script)
# Example: GWD_PORT=2327 GWSETUP_PORT=2326 BASES_DIR=~/test ./geneweb.sh

set -euo pipefail

GWD_PORT="${GWD_PORT:-2317}"
GWSETUP_PORT="${GWSETUP_PORT:-2316}"
BASES_DIR="${BASES_DIR:-}"

# Determine language based on LANG environment variable
detect_language() {
    case "${LANG:-}" in
        de*) echo "de" ;;
        es*) echo "es" ;;
        fr*) echo "fr" ;;
        it*) echo "it" ;;
        lv*) echo "lv" ;;
        sv*) echo "sv" ;;
        *)   echo "en" ;;
    esac
}

# Localized messages
msg() {
    case "$UI_LANG:$1" in
        de:start_*)  echo "${1#start_} wird gestartet..." ;;
        es:start_*)  echo "Iniciando ${1#start_}..." ;;
        fr:start_*)  echo "Démarrage de ${1#start_}..." ;;
        it:start_*)  echo "Avvio di ${1#start_}..." ;;
        lv:start_*)  echo "Palaiž ${1#start_}..." ;;
        sv:start_*)  echo "Startar ${1#start_}..." ;;
        *:start_*)   echo "Starting ${1#start_}..." ;;

        de:failed_*) echo "${1#failed_} konnte nicht gestartet werden" ;;
        es:failed_*) echo "Error al iniciar ${1#failed_}" ;;
        fr:failed_*) echo "Échec ${1#failed_}" ;;
        it:failed_*) echo "Avvio di ${1#failed_} non riuscito" ;;
        lv:failed_*) echo "Neizdevās palaist ${1#failed_}" ;;
        sv:failed_*) echo "Det gick inte att starta ${1#failed_}" ;;
        *:failed_*)  echo "Failed ${1#failed_}" ;;

        de:keep_open)
            echo "Lassen Sie dieses Fenster geöffnet, solange"
            echo "Sie GeneWeb in Ihrem Browser verwenden"
            ;;
        es:keep_open)
            echo "Mantenga esta ventana abierta mientras"
            echo "utilice GeneWeb en su navegador"
            ;;
        fr:keep_open)
            echo "Gardez cette fenêtre ouverte tant que"
            echo "vous voulez utiliser GeneWeb dans votre navigateur"
            ;;
        it:keep_open)
            echo "Tenete aperta questa finestra finché"
            echo "usate GeneWeb nel vostro browser"
            ;;
        lv:keep_open)
            echo "Neaizveriet šo logu, kamēr"
            echo "lietojat GeneWeb savā pārlūkprogrammā"
            ;;
        sv:keep_open)
            echo "Håll det här fönstret öppet så länge"
            echo "du använder GeneWeb i din webbläsare"
            ;;
        *:keep_open)
            echo "Keep this window open while you"
            echo "are using GeneWeb on your browser"
            ;;
    esac
}

# Stop the instance of a program that listens on a port. Other instances, on
# other ports, are left alone, and so is any other program: the server then
# fails to start and its log says that it cannot bind the port.
stop_listener() {
    local name="$1" port="$2" pid found=""
    command -v lsof >/dev/null 2>&1 || return 0
    for pid in $(lsof -nP -iTCP:"$port" -sTCP:LISTEN -t 2>/dev/null || true); do
        case "$(ps -o comm= -p "$pid" 2>/dev/null || true)" in
            "$name"|*/"$name") kill "$pid" 2>/dev/null && found=1 || true ;;
        esac
    done
    if [[ -n "$found" ]]; then sleep 0.5; fi
}

# Stop the servers started by this script
GWSETUP_PID=""
GWD_PID=""
cleanup() {
    trap - EXIT INT TERM HUP
    local pid
    for pid in $GWSETUP_PID $GWD_PID; do
        kill "$pid" 2>/dev/null || true
    done
}

# Open a page in the default browser
open_page() {
    if [[ "$(uname)" = "Darwin" ]]; then
        open "$1" || true
    elif command -v xdg-open >/dev/null 2>&1; then
        xdg-open "$1" >/dev/null 2>&1 || true
    else
        echo "$1"
    fi
}

# Rotate log file
rotate_log() {
    local logfile="$1"
    if [[ -f "$logfile" ]]; then
        mv "$logfile" "${logfile}.old"
    fi
}

# Check that a server is still alive one second after its start
check_process() {
    local pid="$1"
    local name="$2"
    sleep 1
    if ! kill -0 "$pid" 2>/dev/null; then
        msg "failed_$name"
        tail -n 20 "$name.log" || true
        read -r _ || true
        exit 1
    fi
}

# Main execution
main() {
    # Setup paths
    local SCRIPT_DIR
    SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
    
    UI_LANG=$(detect_language)
    
    trap cleanup EXIT
    trap 'exit 130' INT
    trap 'exit 143' TERM HUP

    # Stop the previous instances on the same ports
    stop_listener gwd "$GWD_PORT"
    stop_listener gwsetup "$GWSETUP_PORT"
    
    # Prepare directories and logs
    if [[ -n "$BASES_DIR" ]]; then
        mkdir -p "$BASES_DIR"
        cd "$BASES_DIR"
        BASES_DIR="$(pwd)"
    else
        cd "$SCRIPT_DIR"
    fi
    rotate_log "gwsetup.log"
    rotate_log "gwd.log"
    
    # Start gwsetup
    msg "start_gwsetup"
    "$SCRIPT_DIR/gw/gwsetup" ${BASES_DIR:+-bd "$BASES_DIR"} -gd "$SCRIPT_DIR/gw" -lang "$UI_LANG" -p "$GWSETUP_PORT" -gwd_p "$GWD_PORT" > gwsetup.log 2>&1 &
    GWSETUP_PID=$!
    check_process "$GWSETUP_PID" "gwsetup"
    
    # Start gwd
    msg "start_gwd"
    "$SCRIPT_DIR/gw/gwd" ${BASES_DIR:+-bd "$BASES_DIR"} -hd "$SCRIPT_DIR/gw" -p "$GWD_PORT" --load-all-plugins > gwd.log 2>&1 &
    GWD_PID=$!
    check_process "$GWD_PID" "gwd"
    
    # Success message
    echo
    msg "keep_open"
    
    # Open browser and minimize terminal
    if [[ "$GWD_PORT:$GWSETUP_PORT" = "2317:2316" ]]; then
        open_page "$SCRIPT_DIR/START.htm"
    else
        # The links of START.htm only know the default ports
        open_page "http://localhost:$GWSETUP_PORT/$UI_LANG"
        open_page "http://localhost:$GWD_PORT/?lang=$UI_LANG"
    fi
    [[ "$(uname)" != "Darwin" ]] || osascript -e 'tell application "Terminal" to set miniaturized of first window whose name contains "GeneWeb" to true' 2>/dev/null || true
    
    # Keep running until the servers stop, or Ctrl-C / window closed
    wait
}

main "$@"
