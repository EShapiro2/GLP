#!/bin/bash
# update_servers.sh --- bring the two network servers on the peoplesweb VPS, the
# rendezvous server (GRV, unit rendezvous, UDP 9516) and the directory (GDS, unit
# directory, UDP 9518), to the commit of main given, in one step (Code #27,
# 2026-11-09, for the update to protocol 9, GNA's decisions 40 to 42: the layer
# refuses protocol 8 at the handshake, so the servers and the phones move
# together).  Run from the Mac by Udi; it changes the VPS.
#
#   bash tools/live/update_servers.sh <commit of main>                       show what it would do
#   bash tools/live/update_servers.sh <commit of main> --go                  do it, the queues kept
#   bash tools/live/update_servers.sh <commit of main> --go --move-queues    do it, the queues moved aside
#   bash tools/live/update_servers.sh <commit of main> --go --new-state      do it, the rendezvous server started with a new state
#   bash tools/live/update_servers.sh <earlier commit> --go --back           go back to an earlier commit, the queues and the state kept
#
# What it does on the VPS, as root:
#   1. shows what runs now: the clone's commit, the two units, the two queues;
#   2. fetches the clone at /srv/glp, fast-forwards it to the commit given (not to
#      main's tip, which may have moved on), and checks it is there;
#      With --back it checks out the commit given, which is an ancestor of
#      what the clone has, and a later update goes forward from there (Code T51,
#      2026-12-30: until then the script could not go back);
#   3. stops the two units;
#   4. with --move-queues, moves each layer's queue file aside, into
#      /var/lib/glp/queues-before-<commit>/: a kept message saved by protocol 8
#      has no senderMessageId, and a queue holding one is refused when read, so
#      the server would not start (GNA's appendix, The queue).  Without it the
#      queues stay, as an update that keeps the protocol needs (Code T50,
#      2026-12-28: until then every update moved them aside, and the messages
#      kept for delivery were lost).  The keys, the agents' state and the
#      listings stay.  With --new-state, moves the rendezvous agent's state and
#      the program saved with it into /var/lib/glp/state-before-<commit>/, so
#      that the agent starts afresh under the new program.  An update that
#      changes the type of a procedure needs it: on the state it saved, the
#      agent refuses such a program and restarts under the program it ran
#      before (IGLP, Termination and Restart; tested by Code T50, 2026-12-29,
#      on GSA T15's d55ce0112).  The registrations are lost with the state; the
#      keys, the directory's state and the listings stay.  From the deployment
#      of the reconnection by permissions (GSA T15, 2026-12-29) on, the state
#      has the permissions that people withdrew, and --new-state would admit
#      them again: a later program takes the saved state, or the withdrawn
#      permissions are carried over (GSA T15, Code_inbox.md, 2026-12-29 13:02
#      UTC, item 9).
#   5. installs the rendezvous unit from the clone (it carries --state-file) and
#      the directory's, builds the directory's executable into /srv/directory;
#   6. starts the two units and shows their state and last log lines.
# Then, on the Mac: bash tools/live/run_live.sh vps 1 2
set -euo pipefail
COMMIT="${1:?the commit of main the servers are to run}"
GO="${2:-}"
QUEUES=""; STATE=""; BACK=""
shift; if [ $# -gt 0 ]; then shift; fi
for a do
  case "$a" in
    --move-queues) QUEUES="$a" ;;
    --new-state) STATE="$a" ;;
    --back) BACK="$a" ;;
    *) echo "update_servers.sh: no such option: $a" >&2; exit 2 ;;
  esac
done
case "$GO" in ''|--go) ;; *) echo "update_servers.sh: the second argument is --go or nothing, not $GO" >&2; exit 2 ;; esac
VPS="${VPS:-root@162.35.126.126}"
ssh -o ConnectTimeout=10 "$VPS" COMMIT="$COMMIT" GO="$GO" QUEUES="$QUEUES" STATE="$STATE" BACK="$BACK" bash -s <<'REMOTE'
set -euo pipefail
export PATH=/opt/flutter/bin:$PATH
say() { printf '\n== %s\n' "$*"; }
say "now: clone $(git -C /srv/glp log -1 --format='%h %cd' --date=format:'%Y-%m-%d %H:%M')"
systemctl is-active rendezvous directory || true
# The name service of GPW, of which no session knows whether it runs since the move of 2026-11-08 (GW T7, 2026-12-29), and
# the machine's IPv6 addresses, which GLP issue 227 needs.  Read only.
echo "gpw-name-service: $(systemctl is-active gpw-name-service || true)"
if [ -d /var/lib/gpw ]; then ls -1 /var/lib/gpw | sed 's|^|  /var/lib/gpw/|'; else echo "  /var/lib/gpw: none"; fi
echo "global IPv6: $(ip -6 -o addr show scope global 2>/dev/null | awk '{print $4}' | tr '\n' ' ')"
for q in rv-queue.json gds-queue.json; do
  f=/var/lib/glp/$q
  if [ -f "$f" ]; then echo "$q: $(wc -c < "$f") bytes"; else echo "$q: none"; fi
done
for a in rv-state gds-state; do
  f=/var/lib/glp/$a.program
  if [ -f "$f" ]; then echo "$a: its program saved $(date -u -r "$f" '+%Y-%m-%d %H:%M UTC'), $(sha256sum "$f" | cut -c1-12)"; else echo "$a: none"; fi
done
if [ "$GO" != "--go" ]; then
  say "dry run: nothing changed; add --go to update to $COMMIT"
  exit 0
fi
say "bring the clone to $COMMIT"
sudo -u glp git -C /srv/glp fetch -q origin
if [ "$BACK" = "--back" ]; then
  sudo -u glp git -C /srv/glp merge-base --is-ancestor "$COMMIT" HEAD || { echo "$COMMIT is not an earlier commit of the clone: stopping, nothing restarted"; exit 1; }
  sudo -u glp git -C /srv/glp checkout -q --detach "$COMMIT"
else
  sudo -u glp git -C /srv/glp merge -q --ff-only "$COMMIT"
fi
HEAD=$(git -C /srv/glp rev-parse HEAD)
case "$HEAD" in "$COMMIT"*) echo "clone at $HEAD" ;; *) echo "the clone is at $HEAD, not $COMMIT: stopping, nothing restarted"; exit 1 ;; esac
say "stop the two units"
systemctl stop rendezvous directory
if [ "$QUEUES" = "--move-queues" ]; then
  say "move the queues aside"
  B=/var/lib/glp/queues-before-${COMMIT:0:8}
  mkdir -p "$B"
  for q in rv-queue.json gds-queue.json; do [ -f /var/lib/glp/$q ] && mv /var/lib/glp/$q "$B/" && echo "moved $q to $B"; done
  chown -R glp:glp "$B"
else
  say "the queues stay"
fi
if [ "$STATE" = "--new-state" ]; then
  say "move the rendezvous agent's state aside"
  B=/var/lib/glp/state-before-${COMMIT:0:8}
  mkdir -p "$B"
  for f in rv-state rv-state.program; do
    if [ -f "/var/lib/glp/$f" ]; then mv "/var/lib/glp/$f" "$B/" && echo "moved $f to $B"; fi
  done
  chown -R glp:glp "$B"
else
  say "the agents' state stays"
fi
say "install the units and build the directory"
cp /srv/glp/networking/glue/deploy/rendezvous.service /etc/systemd/system/rendezvous.service
cp /srv/glp/servers/directory/deploy/directory.service /etc/systemd/system/directory.service
systemctl daemon-reload
( cd /srv/glp/servers/directory && dart pub get >/dev/null && dart build cli -t bin/directory_server.dart -o /srv/directory )
say "start the two units"
systemctl start rendezvous directory
sleep 20
systemctl is-active rendezvous directory || true
journalctl -u rendezvous --no-pager -n 8 --since -2min | cut -c1-200
journalctl -u directory --no-pager -n 8 --since -2min | cut -c1-200
for u in rendezvous directory; do
  if journalctl -u $u --no-pager --since -2min | grep "the new program is refused"; then say "NOT UPDATED: the agent of $u runs its old program; report this line to Code"; fi
done
say "done: the servers run $HEAD"
REMOTE
