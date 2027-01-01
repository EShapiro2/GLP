#!/bin/sh
# runs.sh [OUT] --- the random runs of cvgi_run.py for the review of the IVMAT paper, each repeated by its command and its seed.
# The input of a scenario is a printed contract: programs/tests/vglp/cvgi/NAME.cvgi, or, where there is none, what cvgi.glp prints of NAME.term there, which it keeps as NAME.out beside the traces.  It takes three sets of runs: with each phone on; with phones that go off and one that stops; and with the planted fault, that an agent votes with no regard to the attempts ahead in its line, which the runs must find.  Four sets run at once, and the runs of coins, which are the longest, are fewer.
# A line for each set: the set, the start of the sha256 of the input, that of the trace, and what cvgi_run.py says of the runs.  The trace has each transition of each run, in turn.  With OUT the traces and the inputs are kept in that directory, as NAME.SET.trace.
# programs/tests/vglp/cvgi/runs.lines has the lines that it printed, and it ends with exit 1 if it prints others.  RUNS=K takes K runs of each set, and compares nothing.
D=$(cd "$(dirname "$0")" && pwd); R=$(cd "$D/../../../.." && pwd); C="$R/programs/tests/vglp/cvgi"
W=$(mktemp -d "${TMPDIR:-/tmp}/runs.XXXXXX"); trap 'rm -r "$W"' EXIT
O=${1:-$W/traces}; mkdir -p "$O"
sum256() { if command -v sha256sum >/dev/null; then sha256sum; else shasum -a 256; fi | cut -c 1-16; }
contract() { { echo "load ../programs/vglp/cva/compiler/cvgi.glp"; echo ":limit 2000000000"; printf 'cvgi(%s,%s).\n' "$(sed -n 1p "$C/$1.term")" "$(sed -n 2p "$C/$1.term")"; echo ":quit"; } | (cd "$R/glp_runtime" && ${GLPC:-bin/glpc}) 2>&1 | sed -n "s/^GLP> //; /^[a-z_]*(/p; /^→/p" > "$O/$1.out"; }
# runs FILE SCENARIO SET K OPTION ...
runs() {
  f=$1; n=$2; s=$3; k=$4; shift 4
  if [ -f "$C/$f.cvgi" ]; then i="$C/$f.cvgi"; set -- "$i" "$n" "$@"; else i="$O/$f.out"; set -- --term "$C/$f.term" "$i" "$n" "$@"; fi
  python3 "$D/cvgi_run.py" --runs "${RUNS:-$k}" --seed 1 --show "$@" > "$O/$n.$s.trace" 2>&1
  echo "$n $s: input $(sum256 < "$i"), trace $(sum256 < "$O/$n.$s.trace"), $(tail -1 "$O/$n.$s.trace")" > "$W/$n.$s.line"
}
for f in tell way minutes trio; do contract "$f" & done; wait
for fn in coins:coins friendship:three hosts:hosts friendship:friends no_guard:no_guard tell:tell way:way minutes:minutes trio:trio; do
  f=${fn%:*}; n=${fn#*:}; k=10; [ "$n" != coins ] || k=4
  for s in "on $k" "off $k --off --stop" "planted $((k / 2)) --planted"; do
    runs "$f" "$n" $s & t=$((t + 1)); [ $((t % 4)) -ne 0 ] || wait
  done
done; wait
cat "$W"/*.line | LC_ALL=C sort > "$W/lines"; cat "$W/lines"
[ -n "$RUNS" ] || diff "$C/runs.lines" "$W/lines" > /dev/null || { echo "FAIL: other lines than runs.lines" >&2; exit 1; }
