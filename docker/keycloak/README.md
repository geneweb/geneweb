# GeneWeb with Keycloak and TOTP

This example connects GeneWeb's existing OpenID Connect support to Keycloak.
Keycloak requires a password and a TOTP code for GeneWeb sign-ins.

## Setup

1. Copy `.env.example` to `.env`.
2. Set `GENEWEB_DOMAIN`, two different Keycloak passwords, and
   `HTTPS_PROXY_IP`. Use two different 64-character hexadecimal passwords
   (for example, generate each with `openssl rand -hex 32`).
   `HTTPS_PROXY_IP` must be the address or CIDR of the HTTPS proxy as seen by
   Caddy.
3. The Compose file pins GeneWeb to `7.3.0-beta1`. If that image is not yet
   published, build the current master image locally with the same tag for
   testing:

   ```sh
   docker build -f ../../docker/Dockerfile -t ghcr.io/a2line/geneweb:7.3.0-beta1 ../..
   ```

4. Check that `BACKEND_SUBNET` does not overlap another host or Docker network,
   and that `CADDY_BACKEND_IP` belongs to it and is unused. GeneWeb trusts that
   fixed Caddy address and `HTTPS_PROXY_IP`, rather than the whole Docker subnet.
5. Start the services:

   ```sh
   docker compose up -d
   ```

GeneWeb data is stored in `bases/`. Port 2317 is available only inside the
Compose network. Gwsetup's port 2316 is bound to the Docker host's loopback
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

## Users and roles

Create users in the `geneweb` realm using the Keycloak administration console.
Assign `geneweb-wizard` to users who may edit the GeneWeb database, or
`geneweb-friend` to users who should have friend access. The realm requires
TOTP during sign-in and enables Keycloak's brute-force protection.
