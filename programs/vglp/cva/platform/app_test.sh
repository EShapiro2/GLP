#!/bin/sh
# app_test.sh [NAME ...] --- compiles contracts of programs/tests/vglp/cvgi to their apps (IVMAT, Appendix B), and runs scenes of persons who press the buttons, by app.test.txt.
# NAME.scene has a goal on each line, a scene of the contract of NAME.term, and NAME.seen has the icon and the colours that the app of each person gives, the name of the contract that it asks them to undertake with the number of the lines of each text that it shows, each atom and each list that a step waits for, in their words, each act that is committed in them, each decline, and each value that a procedure does not find, in turn.
# NAME.scene.txt, if there is one, has procedures that the scenes call.  The networking layer observes no agent here, so address.test.txt is in place of peer_address in the algorithms of Rendezvous.
# A key is random, and so is which of two guards proposes an act: a line of an act with a key in it is the name of the act.
# With SCENES=DIR the terms, the scenes and the files NAME.seen are those of the directory DIR.
# They run at the same time, those that are named, or all.  A line for each contract, and exit 1 if one has other lines.
D=$(cd "$(dirname "$0")" && pwd); R=$(cd "$D/../../../.." && pwd); C="${SCENES:-$R/programs/tests/vglp/cvgi}"
W=$(mktemp -d "$D/../tmp.XXXXXX"); trap 'rm -r "$W"' EXIT
scenes() {
  if ! APP=1 DAY=4 sh "$D/compile.sh" "$C/$1.term" "$W/$1" "$D/network.test.txt" "$D/app.test.txt" "$D/minutes.test.txt" $([ -f "$C/$1.scene.txt" ] && echo "$C/$1.scene.txt") > "$W/$1.log" 2>&1; then echo "FAIL $1: no program"; tail -5 "$W/$1.log"; return; fi
  if [ -f "$W/$1/rendezvous.glp" ]; then
    sed 's/| peer_address(D?, A)/| observed(D?, A)/' "$W/$1/rendezvous.glp" | cat - "$D/address.test.txt" > "$W/$1.r"; mv "$W/$1.r" "$W/$1/rendezvous.glp"
  fi
  { echo ":limit 2000000000"; echo "../${W#"$R/"}/$1/"; cat "$C/$1.scene"; echo ":quit"; } | (cd "$R/glp_runtime" && ${GLPC:-bin/glpc}) > "$W/$1.out" 2>&1
  sed 's/^GLP> //' "$W/$1.out" | grep '^look\|^shown\|^shows_text\|^committed\|^declined\|^no_value\|^noted\|^→' | sed -E 's/[0-9a-f]{64}/KEY/g; s/^([a-z]*)\([^,]*, ([a-z_0-9]*)\(.*KEY.*/\1 \2(KEY)/' > "$W/$1.seen"
  if diff "$C/$1.seen" "$W/$1.seen" > "$W/$1.diff"; then echo "ok $1: $(grep -c '^→' "$W/$1.seen") scenes"; else echo "FAIL $1"; head -20 "$W/$1.diff"; tail -3 "$W/$1.out"; fi
}
[ $# -gt 0 ] || set -- $(cd "$C" && ls *.scene | sed 's/\.scene$//')
for n in "$@"; do scenes "$n" > "$W/$n.all" & done
wait
cat "$W"/*.all | cut -c1-300; ! grep -q '^FAIL' "$W"/*.all
