# GeneWeb with Keycloak and TOTP

This example connects GeneWeb's existing OpenID Connect support to Keycloak.
Keycloak requires a password and a TOTP code for GeneWeb sign-ins.

## Setup

1. Copy `.env.example` to `.env`.
2. Set `GENEWEB_AUTH_MODE` to `keycloak` (the default) or `classic`.
   Keycloak mode starts Keycloak and PostgreSQL and uses GeneWeb's OIDC
   authentication. Classic mode does not start those services and uses the
   wizard and friend passwords configured in the database's `.gwf` file.
   Compose activates the Keycloak profile from this setting.
   Keycloak mode clears GeneWeb's local password settings so that OIDC is the
   only login. If switching back to classic mode, configure the local wizard
   and friend credentials again in the `.gwf` file.
3. Set `GENEWEB_DOMAIN`, `HTTPS_PROXY_IP`, and, in Keycloak mode, two different
   Keycloak passwords. Use two different 64-character hexadecimal passwords
   (for example, generate each with `openssl rand -hex 32`).
   `HTTPS_PROXY_IP` must be the address or CIDR of the HTTPS proxy as seen by
   Caddy.
   Set `GWSETUP_LANG` to `de`, `en`, `es`, `fr`, `it`, `lv`, or `sv` to choose
   gwsetup's startup language. This does not change GeneWeb's page language.
4. Use a GeneWeb image that includes these authentication-mode changes. If
   `7.3.0-beta1` is not yet published with them, build the current source locally
   with the same tag:

   ```sh
   docker build -f ../../docker/Dockerfile -t ghcr.io/a2line/geneweb:7.3.0-beta1 ../..
   ```

5. Check that `BACKEND_SUBNET` does not overlap another host or Docker network,
   and that `CADDY_BACKEND_IP` belongs to it and is unused. GeneWeb trusts that
   fixed Caddy address and `HTTPS_PROXY_IP`, rather than the whole Docker subnet.
6. Start the services:

   ```sh
   docker compose up -d
   ```

GeneWeb data is stored in `bases/`. The current `2317:2317` mapping publishes
GeneWeb on all host interfaces and bypasses Caddy; for a public deployment,
replace it with `expose: ["2317"]` so GeneWeb is reachable only through the
HTTPS proxy. Gwsetup's port 2316 is bound to the Docker host's loopback
interface only; it is not routed through Caddy.

## Gwsetup

Gwsetup has no password, so access it only through an SSH tunnel:

```sh
ssh -L 2316:127.0.0.1:2316 user@geneweb-host
```

Then visit `http://localhost:2316`. Do not change the host binding to
`0.0.0.0` or add a public Caddy route for gwsetup.

## HTTPS proxy

Caddy listens on `127.0.0.1:8080` by default. Configure the HTTPS proxy to
forward `GENEWEB_DOMAIN` and all paths to that address, preserve the original
`Host` header, and set `X-Forwarded-Proto: https`. The Caddy site is restricted
to `GENEWEB_DOMAIN`.

If the HTTPS proxy runs on another host, set `CADDY_BIND_ADDRESS` to the
GeneWeb host's private address and restrict access to `CADDY_HTTP_PORT` to that
proxy. If it runs in another Compose project, connect both projects to the
same Docker network and set `PROXY_NETWORK_NAME` and
`PROXY_NETWORK_EXTERNAL=true`.

The public Caddy site blocks the Keycloak administration endpoints. To open
the administration console, use an SSH tunnel to the loopback-only port:

```sh
ssh -L 8081:127.0.0.1:8081 user@geneweb-host
```

Then visit `http://localhost:8081/auth/admin/`. Keep
`KEYCLOAK_ADMIN_BIND_ADDRESS` set to `127.0.0.1`.
This console is available only in Keycloak mode.

## Users and roles

Create users in the `geneweb` realm using the Keycloak administration console.
Assign `geneweb-wizard` to users who may edit the GeneWeb database, or
`geneweb-friend` to users who should have friend access. The realm requires
TOTP during sign-in and enables Keycloak's brute-force protection.
