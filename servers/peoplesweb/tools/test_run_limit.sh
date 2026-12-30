#!/bin/bash
# Tests that bin/server.dart stops a world whose run never ends (RUN_LIMIT), says so, goes on serving, and starts the world over.
# It makes a world of its own, whose agent never ends the run of day 2, in a directory under programs/ that it removes.
# Needs dart, curl and `dart pub get` in servers/peoplesweb.  Run it from anywhere: bash servers/peoplesweb/tools/test_run_limit.sh
cd "$(dirname "$0")/.." || exit 1
root=$(cd ../.. && pwd) t=$(mktemp -d) port=${PORT:-8797}
worlds=$root/programs/run_limit_test_$$
mkdir -p "$worlds/live_endless" "$t/www"
cat > "$worlds/live_endless/self.glp" <<'G'
%% A test's world: cal(alice, N) in this line makes the server give days; the run of day 2 never ends.
HostAct ::= me(Constant) ; world ; cal(Integer).
HostIn  ::= [HostAct | HostIn].
exported procedure agent(Channel(HostIn, Stream(Constant))?, Channel(Stream(NetMsg(Constant)), Stream(NetMsg(Constant)))?).
agent(ch(Ins, []), ch(_, [])) :- days(Ins?).

procedure days(HostIn?).
days([cal(2) | _]) :- spin(0).
days([_ | Ins]) :- otherwise | days(Ins?).

procedure spin(Integer?).
spin(N) :- ground(N?) | N1 := N? + 1, spin(N1?).
G
PORT=$port HOST=127.0.0.1 RUN_LIMIT=3 WORLDS_DIR=$worlds WEB_DIR=$t/www COMPILED_DIR=$t/compiled HOST_SEED=$t/seed dart run bin/server.dart > "$t/log" 2>&1 &
trap 'pkill -P $! 2>/dev/null; kill $! 2>/dev/null; rm -rf "$worlds" "$t"' EXIT
bad=0
api() { curl -s "$@"; }
# until <words> <seconds> <what is tested>
until_status() {
	for _ in $(seq 1 $(($2 * 2))); do
		s=$(api "http://127.0.0.1:$port/api/endless/state?since=-1" | sed 's/.*"status":"\([^"]*\)".*/\1/')
		[ "$s" = "$1" ] && { echo "PASS $3"; return; }
		sleep 0.5
	done
	echo "FAIL $3: the status is '$s'"; bad=1
}
until_status ready 90 "the world starts"
api -X POST "http://127.0.0.1:$port/api/endless/day" -d '{}' > /dev/null
until_status 'stopped: 3' 12 "the server stops a run that never ends, and says so"
grep -q 'stopped: its agents worked for 3 s' "$t/log" && echo "PASS the log says so" || { echo "FAIL the log says so"; bad=1; }
api -X POST "http://127.0.0.1:$port/api/endless/reset" -d '{}' > /dev/null
until_status ready 30 "the world starts over"
sleep 5
until_status ready 1 "a world at rest is not stopped"
[ $bad = 0 ] || tail -20 "$t/log"
exit $bad
