#!/bin/sh
# app_test.sh --- compiles contracts of programs/tests/vglp/cvgi to their apps (IVMAT, Appendix B), and runs scenes of persons who press the buttons, by app.test.txt.
# NAME.scene has a goal on each line, a scene of the contract of NAME.term, and NAME.seen has each act that is committed in them, and each decline, in turn.
# They run at the same time.  A line for each contract, and exit 1 if one has other lines.
D=$(cd "$(dirname "$0")" && pwd); R=$(cd "$D/../../../.." && pwd); C="$R/programs/tests/vglp/cvgi"
W=$(mktemp -d "$D/../tmp.XXXXXX"); trap 'rm -r "$W"' EXIT
scenes() {
  if ! APP=1 DAY=4 sh "$D/compile.sh" "$C/$1.term" "$W/$1" "$D/network.test.txt" "$D/app.test.txt" "$D/minutes.test.txt" > "$W/$1.log" 2>&1; then echo "FAIL $1: no program"; tail -5 "$W/$1.log"; return; fi
  { echo ":limit 2000000000"; echo "../${W#"$R/"}/$1/"; cat "$C/$1.scene"; echo ":quit"; } | (cd "$R/glp_runtime" && ${GLPC:-bin/glpc}) > "$W/$1.out" 2>&1
  sed 's/^GLP> //' "$W/$1.out" | grep '^committed\|^declined\|^→' > "$W/$1.seen"
  if diff "$C/$1.seen" "$W/$1.seen" > "$W/$1.diff"; then echo "ok $1: $(grep -c '^→' "$W/$1.seen") scenes"; else echo "FAIL $1"; head -20 "$W/$1.diff"; tail -3 "$W/$1.out"; fi
}
for f in "$C"/*.scene; do n=$(basename "$f" .scene); scenes "$n" > "$W/$n.all" & done
wait
cat "$W"/*.all | cut -c1-300; ! grep -q '^FAIL' "$W"/*.all
