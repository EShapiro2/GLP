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
#   1. shows what runs now: the commit of the servers' clone, the two units, the
#      two queues;
#   2. brings the servers' own clone, /srv/glp-servers, to the commit given, which
#      is on main and later than the one it has; with --back, earlier.  It makes
#      the clone if there is none.  Only this script moves it, so a restart of a
#      server, after a crash or a reboot, runs the commit last deployed.  Until
#      2026-12-30 the servers ran from /srv/glp, which the website brings to
#      main's tip, and twice on that day this script then stopped (GSA #3,
#      2026-11-10; Code T51);
#   3. gets the packages and builds the directory's executable beside the old one,
#      and only then stops the two units;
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
#   5. installs the two units from the clone, with the servers' clone in place of
#      /srv/glp in those of a commit before 2026-12-30, and puts the directory's
#      executable into /srv/directory;
#   6. starts the two units, waits until each says READY, at most 90 seconds, and
#      shows their state and last log lines.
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
S=/srv/glp-servers
g() { sudo -u glp -H git -C "$S" "$@"; }
if [ -d "$S/.git" ]; then say "now: the servers' clone $S at $(g log -1 --format='%h %cd' --date=format:'%Y-%m-%d %H:%M')"
elif [ -e "$S" ]; then say "$S is there and is no clone: stopping, nothing changed"; exit 1
else say "now: no clone $S yet, --go makes it; the servers run from $(sed -n 's/^WorkingDirectory=//p' /etc/systemd/system/rendezvous.service 2>/dev/null || echo "no unit")"; fi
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
say "bring the servers' clone to $COMMIT"
if [ ! -d "$S/.git" ]; then
  # A clone cut short leaves no .git at $S, so that the next run makes it again.
  rm -rf "$S.new"; install -d -o glp -g glp "$S.new"
  sudo -u glp -H git clone -q --no-checkout --filter=blob:none https://github.com/EShapiro2/GLP "$S.new"
  mv "$S.new" "$S"; OLD=""
else
  OLD=$(g rev-parse HEAD)
fi
# Until the servers stop, a failure brings the clone back to the commit that runs, and takes away a clone that this run made.
undo() { if [ -n "$OLD" ]; then g checkout -q --force --detach "$OLD"; else rm -rf "$S"; fi; say "stopped here: nothing restarted, the servers run as before"; }
trap undo EXIT
g fetch -q origin
FULL=$(g rev-parse --verify -q "$COMMIT^{commit}") || { echo "no commit $COMMIT"; exit 1; }
g merge-base --is-ancestor "$FULL" origin/main || { echo "$FULL is not on main"; exit 1; }
if [ "$BACK" = "--back" ]; then
  [ -z "$OLD" ] || g merge-base --is-ancestor "$FULL" "$OLD" || { echo "$FULL is not earlier than $OLD, which the clone has"; exit 1; }
else
  [ -z "$OLD" ] || g merge-base --is-ancestor "$OLD" "$FULL" || { echo "the clone has $OLD, which is not earlier than $FULL; add --back to go back"; exit 1; }
fi
g checkout -q --force --detach "$FULL"
HEAD=$(g rev-parse HEAD); echo "clone at $HEAD"
say "get the packages and build the directory"
( cd "$S/networking/glue" && sudo -u glp -H /opt/flutter/bin/dart pub get >/dev/null )
rm -rf /srv/directory.new
( cd "$S/servers/directory" && dart pub get >/dev/null && dart build cli -t bin/directory_server.dart -o /srv/directory.new )
test -x /srv/directory.new/bundle/bin/directory_server
trap - EXIT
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
say "install the units and the directory"
# A unit of a commit before 2026-12-30 names /srv/glp, the website's clone.
unit() { sed -E 's#/srv/glp([/ ]|$)#/srv/glp-servers\1#g' "$1" > "/etc/systemd/system/$2"; }
unit "$S/networking/glue/deploy/rendezvous.service" rendezvous.service
unit "$S/servers/directory/deploy/directory.service" directory.service
systemctl daemon-reload
rm -rf /srv/directory.old; if [ -d /srv/directory ]; then mv /srv/directory /srv/directory.old; fi
mv /srv/directory.new /srv/directory; rm -rf /srv/directory.old
say "start the two units"
T=$(date +%s)
systemctl start rendezvous directory
ready() { journalctl -u "$1" --no-pager --since "@$T" | grep "READY " | tail -1 || true; }
for i in $(seq 45); do
  if [ -n "$(ready rendezvous)" ] && [ -n "$(ready directory)" ]; then break; fi
  sleep 2
done
for u in rendezvous directory; do
  r=$(ready $u)
  if [ -n "$r" ]; then echo "$u: $(systemctl is-active $u), ${r##*: }"; else say "NOT READY: $u said nothing of READY in 90 seconds; report this line to Code"; fi
done
journalctl -u rendezvous --no-pager -n 8 --since "@$T" | cut -c1-200
journalctl -u directory --no-pager -n 8 --since "@$T" | cut -c1-200
for u in rendezvous directory; do
  if journalctl -u $u --no-pager --since "@$T" | grep "the new program is refused"; then say "NOT UPDATED: the agent of $u runs its old program; report this line to Code"; fi
done
say "done: the servers run $HEAD"
REMOTE
