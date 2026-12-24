#!/bin/bash
# Startup script of the staging rendezvous server, the GCE VM
# `glp-rendezvous-ws` in Dan's project `grassroots-492516` (WebRTC transport
# plan 1, Task 5, step 7): the rendezvous server of
# networking/glue/bin/rendezvous_server.dart on UDP 9516 with its WebSocket
# listener on 127.0.0.1:9517, behind Caddy on TCP 80 and 443, which obtains a
# Let's Encrypt certificate for the VM's IP address and passes wss://<ip>/rv on
# (WebRTC transport design, Section 3).
#
# Runs as root at every boot.  It fetches, from the private bucket
# gs://grassroots-492516-glp-rv-staging, the server compiled for linux-x64
# (`rendezvous_server`), the GLP programs (`programs.tar.gz`, the repository's
# programs/ directory), Caddy (`caddy`) and a web build of the Grassroots App
# (`web.tar.gz`, lib/main_web.dart of this repository on the networking
# layer's browser profile, built by deploy.sh with --base-href /grassroots/
# and a services.json naming only this VM), which Caddy serves at
# https://<ip>/grassroots/, so a redeploy is an upload and a reset of the VM.  The server's key, queue and agent state are in
# /var/lib/glp-rv and survive both, but for the agent state, which a
# deployed program that differs replaces (below).  Debian 12.
# Replaced 2026-12-04 (plan 5 Task 5, the web build is this repository's):
# (`web.tar.gz`, from Nimrod Talmon's branch app-web-relay, built with
# --base-href /grassroots/ and no relay.json), which Caddy serves at
set -euo pipefail

BUCKET=grassroots-492516-glp-rv-staging
PUBLIC_IP=$(curl -fsS -H 'Metadata-Flavor: Google' \
  http://metadata.google.internal/computeMetadata/v1/instance/network-interfaces/0/access-configs/0/external-ip)
APP=/opt/glp-rv
STATE=/var/lib/glp-rv
CADDY_STATE=/var/lib/caddy-rv

apt-get update -y
apt-get install -y libsodium23 curl ca-certificates python3

id glp-rv >/dev/null 2>&1 || useradd --system --home-dir "$STATE" --shell /usr/sbin/nologin glp-rv
id caddy-rv >/dev/null 2>&1 || useradd --system --home-dir "$CADDY_STATE" --shell /usr/sbin/nologin caddy-rv
mkdir -p "$APP" "$STATE" "$CADDY_STATE" /etc/caddy-rv
chown glp-rv:glp-rv "$STATE"
chown caddy-rv:caddy-rv "$CADDY_STATE"

# The bucket's objects, read with the VM's service account (no gcloud needed).
TOKEN=$(curl -fsS -H 'Metadata-Flavor: Google' \
  http://metadata.google.internal/computeMetadata/v1/instance/service-accounts/default/token |
  python3 -c 'import json,sys; print(json.load(sys.stdin)["access_token"])')
fetch() {
  curl -fsS -H "Authorization: Bearer $TOKEN" -o "$2" \
    "https://storage.googleapis.com/storage/v1/b/$BUCKET/o/$1?alt=media"
}
fetch rendezvous_server "$APP/rendezvous_server.new"
fetch caddy "$APP/caddy.new"
fetch programs.tar.gz "$APP/programs.tar.gz"
chmod 755 "$APP/rendezvous_server.new" "$APP/caddy.new"
mv "$APP/rendezvous_server.new" "$APP/rendezvous_server"
mv "$APP/caddy.new" "$APP/caddy"
rm -rf "$APP/programs" && tar -xzf "$APP/programs.tar.gz" -C "$APP"

# A deployed program replaces the one the server ran (Dan, 2026-12-08: "we
# never need to support an older version").  The runtime restores the agent
# with the program its saved state was made under (rv-state.program), so
# where the server's program --- the rendezvous directory's sources and the
# root self.glp --- differs from the one the saved state was made under, the
# saved state, its program and its running mark are dropped, and the server
# starts afresh from the deployed program, under its key (rv-identity.json)
# and with its layer's queue (rv-queue.json).  A reboot with no new program
# keeps the state.
PROGRAM_SUM=$(cat "$APP"/programs/examples/rendezvous/*.glp "$APP"/programs/self.glp | sha256sum | cut -d' ' -f1)
if [ "$(cat "$STATE/rv-program.sha256" 2>/dev/null)" != "$PROGRAM_SUM" ]; then
  systemctl stop glp-rv.service 2>/dev/null || true
  rm -f "$STATE/rv-state" "$STATE/rv-state.program" "$STATE/rv-state.running"
  echo "$PROGRAM_SUM" >"$STATE/rv-program.sha256"
  chown glp-rv:glp-rv "$STATE/rv-program.sha256"
fi
fetch web.tar.gz "$APP/web.tar.gz"
rm -rf "$APP/web" && mkdir -p "$APP/web" && tar -xzf "$APP/web.tar.gz" -C "$APP/web"
# The GNA demo application in a browser, served at /gna/ (deploy.sh).
fetch gna-web.tar.gz "$APP/gna-web.tar.gz"
rm -rf "$APP/gna-web" && mkdir -p "$APP/gna-web" && tar -xzf "$APP/gna-web.tar.gz" -C "$APP/gna-web"

cat >/etc/caddy-rv/Caddyfile <<EOF
# Let's Encrypt issues a certificate for an IP address only under the
# shortlived profile (about six days); Caddy renews it.  A browser sends no
# server name (SNI) to a bare IP address, so the certificate is chosen by
# default_sni.
{
	default_sni $PUBLIC_IP
}
$PUBLIC_IP {
	tls {
		issuer acme {
			profile shortlived
		}
	}
	handle /rv {
		reverse_proxy 127.0.0.1:9517
	}
	redir /grassroots /grassroots/
	handle_path /grassroots/* {
		root * $APP/web
		file_server
	}
	redir /gna /gna/
	handle_path /gna/* {
		root * $APP/gna-web
		file_server
	}
}
EOF

# This is a staging server: development-signed iPhone builds reach it, whose
# attestations are of App Attest's development environment.
cat >/etc/systemd/system/glp-rv.service <<EOF
[Unit]
Description=Staging rendezvous server (GNA Section 6) at $PUBLIC_IP:9516, browsers at wss://$PUBLIC_IP/rv
After=network-online.target
Wants=network-online.target

[Service]
User=glp-rv
Group=glp-rv
ExecStart=$APP/rendezvous_server --identity $STATE/rv-identity.json --port 9516 --public-address $PUBLIC_IP:9516 --outbound-queue-file $STATE/rv-queue.json --state-file $STATE/rv-state --program $APP/programs/examples/rendezvous/rv_agent.glp --root-self $APP/programs/self.glp --websocket-port 9517 --allow-app-attest-development
Restart=always
NoNewPrivileges=yes
ProtectSystem=full
ReadWritePaths=$STATE

[Install]
WantedBy=multi-user.target
EOF

cat >/etc/systemd/system/caddy-rv.service <<EOF
[Unit]
Description=Caddy: TLS for the staging rendezvous server's browsers
After=network-online.target glp-rv.service
Wants=network-online.target

[Service]
User=caddy-rv
Group=caddy-rv
Environment=XDG_DATA_HOME=$CADDY_STATE XDG_CONFIG_HOME=$CADDY_STATE
ExecStart=$APP/caddy run --config /etc/caddy-rv/Caddyfile --adapter caddyfile
Restart=always
AmbientCapabilities=CAP_NET_BIND_SERVICE
NoNewPrivileges=yes

[Install]
WantedBy=multi-user.target
EOF

systemctl daemon-reload
systemctl enable glp-rv.service caddy-rv.service
systemctl restart glp-rv.service caddy-rv.service
