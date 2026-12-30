#!/bin/sh
# test.sh [NAME ...] --- the plays of the child-safe social network (CSSN, Section 4.6) on the app that programs/vglp/cva/platform compiles from Digital Children (IVMAT, Section 8 and Appendix B).
# NAME.scene is a play, a goal of ../../vglp/cva/platform/app.test.txt: each person presses the buttons of the app, and looks at the phone of a child whose guardian the person is.  NAME.seen has each act that is committed in it, and each decline, in turn.
# The contract is that of programs/tests/vglp/cvgi/children.term, which term.sh prints of Digital Children.  The plays run at the same time.  A line for each, and exit 1 if one has other lines.
D=$(cd "$(dirname "$0")" && pwd); R=$(cd "$D/../../.." && pwd); P="$R/programs/vglp/cva/platform"
W=$(mktemp -d "$P/../tmp.XXXXXX"); trap 'rm -r "$W"' EXIT
[ $# -gt 0 ] || set -- $(cd "$D" && ls *.scene | sed 's/\.scene$//')
if ! APP=1 DAY=4 sh "$P/compile.sh" "$R/programs/tests/vglp/cvgi/children.term" "$W/app" "$P/network.test.txt" "$P/app.test.txt" "$P/minutes.test.txt" > "$W/log" 2>&1; then echo "FAIL: no program"; tail -5 "$W/log"; exit 1; fi
play() {
  { echo ":limit 2000000000"; echo "../${W#"$R/"}/app/"; cat "$D/$1.scene"; echo ":quit"; } | (cd "$R/glp_runtime" && ${GLPC:-bin/glpc}) > "$W/$1.out" 2>&1
  sed 's/^GLP> //' "$W/$1.out" | grep '^committed\|^declined\|^→' > "$W/$1.seen"
  if diff "$D/$1.seen" "$W/$1.seen" > "$W/$1.diff"; then echo "ok $1: $(grep -c '^committed' "$W/$1.seen") acts"; else echo "FAIL $1"; head -20 "$W/$1.diff"; tail -3 "$W/$1.out"; fi
}
for n; do play "$n" > "$W/$n.all" & done
wait
cat "$W"/*.all | cut -c1-300; ! grep -q '^FAIL' "$W"/*.all
