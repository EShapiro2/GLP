#!/usr/bin/env bash
# Deploys this checkout to Dan's staging VM `glp-rendezvous-ws` (GCP project
# grassroots-492516, us-east1-b, 136.108.40.104; WebRTC transport plan 5,
# Task 5): the rendezvous server, the GLP programs, the web build of the
# Grassroots App and the web build of the GNA demo application, uploaded to
# the bucket startup.sh reads at every boot, and then a reset of the VM.  The
# server keeps its key across the reset (/var/lib/glp-rv), so the key the web
# builds name is the one it has now; its saved state is dropped where the
# program changed (startup.sh).
# Replaced 2026-12-08 (the GNA demo in a browser): "the rendezvous server, the
# GLP programs and the web build of the Grassroots App, uploaded"
#
# The web build's services.json names only this VM's rendezvous server, and no
# directory: the repository's services.json, which the phones read, is left as
# it is; the copy in the build's assets is replaced.
#
# Run from the repository's root, on a machine where gcloud is logged in to the
# project, with Flutter 3.47.9 (Dart 3.13.7) on the PATH:
#
#   bash networking/glue/deploy/staging/deploy.sh
#
# Or only build, into a directory, with the server's key given:
#
#   bash networking/glue/deploy/staging/deploy.sh --build-only <dir> <key>
set -euo pipefail

PROJECT=grassroots-492516
ZONE=us-east1-b
VM=glp-rendezvous-ws
IP=136.108.40.104
BUCKET=grassroots-492516-glp-rv-staging

root="$(git rev-parse --show-toplevel)"
cd "$root"

if [ "${1:-}" = "--build-only" ]; then
  out="$2"; key="$3"; upload=no
else
  out="$(mktemp -d)"; upload=yes
  # The key the server prints at its start, `READY <port> <key>`.
  key="$(gcloud compute ssh "$VM" --project "$PROJECT" --zone "$ZONE" --command \
    "sudo journalctl -u glp-rv --no-pager | grep -o 'READY [0-9]* [0-9a-f]*' | tail -1" |
    awk '{print $3}')"
fi
if ! printf '%s' "$key" | grep -Eq '^[0-9a-f]{64}$'; then
  echo "the server's key is not 64 hex digits: '$key'" >&2
  exit 1
fi
mkdir -p "$out"
echo "server key $key, build $(git rev-parse --short HEAD), into $out"

# The server, compiled for the VM (`dart build cli`: a dependency has build
# hooks, which `dart compile exe` refuses).  startup.sh fetches the one
# executable, so the bundle must hold no library beside it.
(cd networking/glue && dart pub get >/dev/null &&
  dart build cli -t bin/rendezvous_server.dart --target-os linux --target-arch x64 \
    -o "$out/server")
if [ -n "$(ls -A "$out/server/bundle/lib" 2>/dev/null)" ]; then
  echo "the server's bundle holds libraries startup.sh does not fetch: $(ls "$out/server/bundle/lib")" >&2
  exit 1
fi
cp "$out/server/bundle/bin/rendezvous_server" "$out/rendezvous_server"

# The programs, as startup.sh extracts them into /opt/glp-rv/programs.
COPYFILE_DISABLE=1 tar -czf "$out/programs.tar.gz" programs

# The web build, its services.json naming only this VM.
(
  cd glp_multiagent
  bash tool/sync_glp_assets.sh >/dev/null
  bash tool/fetch_sodium_js.sh
  services="{\"rendezvous\":[{\"key\":\"$key\",\"address\":\"$IP:9516\"}]}"
  printf '%s' "$services" > assets/glp/programs/social/graph/core/services.json
  n="$(awk -F'\t' '$2 == "programs/social/graph/core/services.json" {print $1}' assets/glp/manifest.txt)"
  [ -n "$n" ] || { echo "services.json is not in the asset manifest" >&2; exit 1; }
  printf '%s' "$services" > "assets/glp/bundle/$n"
  flutter build web --wasm --pwa-strategy=none --base-href /grassroots/ -t lib/main_web.dart
  grep -q "$key" "build/web/assets/assets/glp/bundle/$n" ||
    { echo "the build's services.json does not name the server" >&2; exit 1; }
  COPYFILE_DISABLE=1 tar -czf "$out/web.tar.gz" -C build/web .
  # The assets go back to the repository's services.json.
  bash tool/sync_glp_assets.sh >/dev/null
)

# The GNA demo application in a browser (networking/lib/main_web.dart), served
# at /gna/, its rendezvous.json naming this VM's server.  It runs the same
# Flutter build tree as the phones' build of the demo, so it builds in place.
(
  cd networking
  bash tool/fetch_sodium_js.sh >/dev/null
  flutter build web --wasm --pwa-strategy=none --base-href /gna/ -t lib/main_web.dart
  printf '{"key":"%s","address":"%s:9516"}' "$key" "$IP" > build/web/rendezvous.json
  COPYFILE_DISABLE=1 tar -czf "$out/gna-web.tar.gz" -C build/web .
)

ls -l "$out"
[ "$upload" = yes ] || exit 0

for f in rendezvous_server programs.tar.gz web.tar.gz gna-web.tar.gz; do
  gcloud storage cp "$out/$f" "gs://$BUCKET/$f"
done
# The VM's startup script is this checkout's, which drops the server's saved
# state where the deployed program differs from the one it was made under.
gcloud compute instances add-metadata "$VM" --project "$PROJECT" --zone "$ZONE" \
  --metadata-from-file startup-script=networking/glue/deploy/staging/startup.sh
gcloud compute instances reset "$VM" --project "$PROJECT" --zone "$ZONE"
echo "reset; startup.sh lays out the new build at the next boot"
echo "then: https://$IP/grassroots/, https://$IP/gna/ and wss://$IP/rv"
