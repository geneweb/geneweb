#!/bin/bash
GENEWEB_HOME="/usr/local/share/geneweb"
GW=${GENEWEB_HOME}/share/dist/gw
GENEWEB_BASE_PATH=${GENEWEB_HOME}/share/data
GENEWEB_DB=${GENEWEB_DB:=database}
GENEWEB_DB_PATH=${GENEWEB_BASE_PATH}/${GENEWEB_DB}
GENEWEB_ADMIN=${GENEWEB_ADMIN:=admin}
GENEWEB_ADMIN_PASS=${GENEWEB_ADMIN_PASS:=$(openssl rand -hex 32)}
GENEWEB_LANG=${GENEWEB_LANG:=en}
GENEWEB_AUTH_MODE=${GENEWEB_AUTH_MODE:=classic}
# gwsetup has no password: 0.0.0.0 opens it to the ports published by Docker
GWSETUP_INTERFACE=${GWSETUP_INTERFACE:=127.0.0.1}
# More options for gwd, such as --trusted-proxy 172.20.0.2
GWD_ARGS=${GWD_ARGS:=}

gwlaunch_log() {
	echo "$(date +%Y-%m-%d_%H:%M:%S) geneweb-launch: $1"
}

case "$GENEWEB_AUTH_MODE" in
	keycloak|classic) ;;
	*)
		echo "GENEWEB_AUTH_MODE must be keycloak or classic." >&2
		exit 1
		;;
esac

set_db_config() {
	SETTING_NAME=${1,,}
	SETTING_VALUE=$2
	# Without the value, which may be a secret
	gwlaunch_log "-- Setting $SETTING_NAME in database ${GENEWEB_DB}."
	if grep -q "^$SETTING_NAME=.*$" ${GENEWEB_DB_PATH}.gwf; then
		SETTING_VALUE=$(sed 's|[\\/&]|\\&|g' <<< "$SETTING_VALUE")
		sed -i "s/^$SETTING_NAME=.*$/$SETTING_NAME=$SETTING_VALUE/" ${GENEWEB_DB_PATH}.gwf
	else
		echo "$SETTING_NAME=$SETTING_VALUE" >> ${GENEWEB_DB_PATH}.gwf
	fi
}

init() {
	cd ${GENEWEB_BASE_PATH} || exit 1

	# Before the base: gwc creates a configuration without password, thus open
	# to everybody, when there is none
	if [ ! -f ${GENEWEB_DB_PATH}.gwf ]; then
		cp ${GW}/a.gwf ${GENEWEB_DB_PATH}.gwf
		set_db_config "wizard_passwd_file" "wizard_passwd"
		if [ ! -f wizard_passwd ]; then
			echo "${GENEWEB_ADMIN}:${GENEWEB_ADMIN_PASS}" > wizard_passwd
			gwlaunch_log "-- ADMIN USERNAME: ${GENEWEB_ADMIN}"
			gwlaunch_log "-- ADMIN PASSWORD: ${GENEWEB_ADMIN_PASS}"
		fi
		gwlaunch_log "Configured access control."
	fi

	# Never replace an existing base: import or create only a missing one
	if [ ! -d ${GENEWEB_DB_PATH}.gwb ]; then
		if [ -f ${GENEWEB_DB}.gw ]; then
			gwlaunch_log "Database ${GENEWEB_DB} not found, importing ${GENEWEB_DB}.gw..."
			${GW}/gwc -bd ${GENEWEB_BASE_PATH} -cg -o ${GENEWEB_DB} ${GENEWEB_DB}.gw > comm.log 2>&1 \
			&& mv ${GENEWEB_DB}.gw ${GENEWEB_DB}.gw.imported
		elif [ -f ${GENEWEB_DB}.ged ]; then
			gwlaunch_log "Database ${GENEWEB_DB} not found, importing ${GENEWEB_DB}.ged..."
			${GW}/ged2gwb -bd ${GENEWEB_BASE_PATH} -o ${GENEWEB_DB} ${GENEWEB_DB}.ged > comm.log 2>&1 \
			&& ${GW}/consang -bd ${GENEWEB_BASE_PATH} ${GENEWEB_DB} >> comm.log 2>&1 \
			&& mv ${GENEWEB_DB}.ged ${GENEWEB_DB}.ged.imported
		else
			gwlaunch_log "Database ${GENEWEB_DB} not found, creating empty database..."
			${GW}/gwc -bd ${GENEWEB_BASE_PATH} -o ${GENEWEB_DB} > comm.log 2>&1
		fi || {
			gwlaunch_log "-- Failed. Is ${GENEWEB_BASE_PATH} writable by the user $(id -u)?"
			cat comm.log
			exit 1
		}
	else
		gwlaunch_log "Database ${GENEWEB_DB} exists."
	fi

	gwlaunch_log "Configuring settings for database ${GENEWEB_DB}"...
	for variable in ${!GENEWEB_CONFIG_@}; do
		set_db_config "${variable#GENEWEB_CONFIG_}" "${!variable}"
	done
	if [ "$GENEWEB_AUTH_MODE" = "keycloak" ]; then
		for setting in wizard_passwd wizard_passwd_file friend_passwd friend_passwd_file; do
			set_db_config "$setting" ""
		done
	else
		for setting in oidc_provider_url oidc_client_id oidc_client_secret \
			oidc_client_secret_file oidc_redirect_uri oidc_user_claim \
			oidc_role_claim oidc_wizard_role oidc_friend_role oidc_provider_name; do
			set_db_config "$setting" ""
		done
	fi
}

start() {
	cd ${GENEWEB_HOME}/share/data || exit 1

	# Its messages, and its failure if any, go to the log of the container
	gwlaunch_log "Starting gwsetup."
	${GW}/gwsetup \
	-daemon \
	-gd ${GW} \
	-bd ${GENEWEB_BASE_PATH} \
	-i ${GWSETUP_INTERFACE} \
	>${GENEWEB_HOME}/log/gwsetup.log 2>&1
	tail -n +1 -f ${GENEWEB_HOME}/log/gwsetup.log | sed -u "s/^/gwsetup: /" &

	GWD_AUTH_FILE=${GWD_AUTH_FILE:=${GENEWEB_HOME}/etc/gwd_passwd}
	if [ -f $GWD_AUTH_FILE ]; then
		AUTH_ARG="--authorization-file $GWD_AUTH_FILE"
	else
		AUTH_ARG=""
	fi

	# Index of the search in the notes, which gwc does not write: beside gwd,
	# as it takes time on a large base
	gwlaunch_log "Building the index of the notes."
	${GW}/cache_files -bd ${GENEWEB_BASE_PATH} -notes ${GENEWEB_DB} 2>&1 \
	| sed -u "s/^/cache_files: /" &

	# In the foreground: the container stops with gwd, and Docker sees it
	gwlaunch_log "Starting gwd."
	${GW}/gwd \
	--load-all-plugins \
	--default-lang ${GENEWEB_LANG} \
	--bd ${GENEWEB_BASE_PATH} \
	--gw-prefix ${GW} \
	--cache-database ${GENEWEB_DB} \
	$AUTH_ARG $GWD_ARGS
	STATUS=$?
	gwlaunch_log "gwd stopped (exit code $STATUS)."
	exit $STATUS
}

init
start
