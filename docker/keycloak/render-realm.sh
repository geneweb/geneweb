#!/bin/sh
set -eu

: "${GENEWEB_DOMAIN:?GENEWEB_DOMAIN is required}"
: "${GENEWEB_DB:?GENEWEB_DB is required}"
: "${KEYCLOAK_ADMIN_PASSWORD:?KEYCLOAK_ADMIN_PASSWORD is required}"
: "${KEYCLOAK_DB_PASSWORD:?KEYCLOAK_DB_PASSWORD is required}"

case "$GENEWEB_DOMAIN" in
  ''|*[!a-zA-Z0-9.-]*)
    echo "GENEWEB_DOMAIN must be a hostname without a scheme or path." >&2
    exit 1
    ;;
  example.org|*.example.org|example.com|*.example.com|example.net|*.example.net)
    echo "Replace the example hostname in .env before starting." >&2
    exit 1
    ;;
esac

case "$GENEWEB_DB" in
  ''|*[!a-zA-Z0-9-]*)
    echo "GENEWEB_DB must contain only letters, digits, and hyphens." >&2
    exit 1
    ;;
esac

for password in "$KEYCLOAK_ADMIN_PASSWORD" "$KEYCLOAK_DB_PASSWORD"; do
  if [ "${#password}" -lt 32 ] || [ "$password" = "CHANGE_ME" ]; then
    echo "Set two different passwords of at least 32 characters in .env." >&2
    exit 1
  fi
done

if [ "$KEYCLOAK_ADMIN_PASSWORD" = "$KEYCLOAK_DB_PASSWORD" ]; then
  echo "KEYCLOAK_ADMIN_PASSWORD and KEYCLOAK_DB_PASSWORD must be different." >&2
  exit 1
fi

client_secret_file=/run/oidc/oidc_client_secret
if [ -s "$client_secret_file" ]; then
  client_secret=$(cat "$client_secret_file")
else
  client_secret=$(od -An -v -N32 -tx1 /dev/urandom | tr -d ' \n')
  umask 077
  printf '%s\n' "$client_secret" > "${client_secret_file}.tmp"
  mv "${client_secret_file}.tmp" "$client_secret_file"
fi

case "$client_secret" in
  ''|*[!a-fA-F0-9]*)
    echo "The persisted OIDC client secret must contain only hexadecimal characters." >&2
    exit 1
    ;;
esac

if [ "${#client_secret}" -ne 64 ]; then
  echo "The persisted OIDC client secret must contain 64 hexadecimal characters." >&2
  exit 1
fi

chown 1000:0 "$client_secret_file"
chmod 0400 "$client_secret_file"

umask 077
sed \
  -e "s|__GENEWEB_DOMAIN__|$GENEWEB_DOMAIN|g" \
  -e "s|__GENEWEB_DB__|$GENEWEB_DB|g" \
  -e "s|__OIDC_CLIENT_SECRET__|$client_secret|g" \
  /template/geneweb-realm.json > /output/geneweb-realm.json

chown 1000:0 /output/geneweb-realm.json
chmod 0440 /output/geneweb-realm.json
