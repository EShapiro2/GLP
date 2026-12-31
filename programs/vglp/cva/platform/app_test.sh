#!/bin/sh
# app_test.sh [NAME ...] --- compiles contracts of programs/tests/vglp/cvgi to their apps (IVMAT, Appendix B), and runs scenes of persons who press the buttons, by app.test.txt.
# NAME.scene has a goal on each line, a scene of the contract of NAME.term, and NAME.seen has the icon and the colours that the app of each person gives, the name of the contract that it asks them to undertake with the number of the lines of each text that it shows, each atom and each list that a step waits for, in their words, each act that is committed in them, each decline, each value that a procedure does not find, each sound, with the agent of it, and the sites whose pages the app opens, in turn.
# NAME.scene.txt, if there is one, has procedures that the scenes call.  The networking layer observes no agent here, so address.test.txt is in place of peer_address in the algorithms of Rendezvous.
# A key is random, and so is which of two guards proposes an act: a line of an act with a key in it is the name of the act.
# With SCENES=DIR the terms, the scenes and the files NAME.seen are those of the directory DIR.
# If the lines differ, it names the step with which each person waits at the end of a scene.  The name stops tests that.  The name no_server runs the first scene of rendezvous.scene with the app that is made for no server.
# They run at the same time, those that are named, or all.  A line for each contract, and exit 1 if one has other lines.
D=$(cd "$(dirname "$0")" && pwd); R=$(cd "$D/../../../.." && pwd); C="${SCENES:-$R/programs/tests/vglp/cvgi}"
W=$(mktemp -d "$D/../tmp.XXXXXX"); trap 'rm -r "$W"' EXIT
# The step with which each person of a scene waits at its end, by the last line waits(PERSON, STEP) of the person, unless the line ends(PERSON) is after it.  A scene that a limit of time stops has no line of its end.
waiting() { sed 's/^GLP> //' "$1" | awk -F'[(,)]' '/^waits\(/ { l[$2] = $0 } /^ends\(/ { delete l[$2] } /^→/ { n++; for (q in l) print "scene " n ": " l[q]; split("", l) } END { for (q in l) print "scene " n + 1 ": " l[q] }'; }
# The lines of each scene of a file in the order of the alphabet: two persons act at the same time, so which of two lines is first is no matter, and each person's steps are in turn by the scene.
# Two implications that are one, of two contracts, have acts with one volition, and the agent proposes the one act once the other is refused.  NAME.same, if there is one, is a script of sed that gives the two one name.
in_order() { sed 's/^→/~→/' "$1" | if [ -f "$2" ]; then sed -f "$2"; else cat; fi | awk '{ print n + 0 "\t" $0 } /^~→/ { n++ }' | LC_ALL=C sort -t "$(printf '\t')" -k1,1n -k2; }
scenes() {
  if ! APP=1 DAY=4 sh "$D/compile.sh" "$C/$1.term" "$W/$1" "$D/network.test.txt" "$D/app.test.txt" "$D/minutes.test.txt" $([ -f "$C/$1.scene.txt" ] && echo "$C/$1.scene.txt") > "$W/$1.log" 2>&1; then echo "FAIL $1: no program"; tail -5 "$W/$1.log"; return; fi
  if [ -f "$W/$1/rendezvous.glp" ]; then
    sed 's/| peer_address(D?, A)/| observed(D?, A)/' "$W/$1/rendezvous.glp" | cat - "$D/address.test.txt" > "$W/$1.r"; mv "$W/$1.r" "$W/$1/rendezvous.glp"
  fi
  if [ -n "$NO_SERVER" ]; then sed 's/^service(yes)\./service(no)./' "$W/$1/developer.glp" > "$W/$1.d"; mv "$W/$1.d" "$W/$1/developer.glp"; fi
  { echo ":limit 2000000000"; echo "../${W#"$R/"}/$1/"; cat "$C/$1.scene"; echo ":quit"; } | (cd "$R/glp_runtime" && ${GLPC:-bin/glpc}) > "$W/$1.out" 2>&1
  sed 's/^GLP> //' "$W/$1.out" | grep '^look\|^shown\|^shows_text\|^committed\|^declined\|^no_value\|^name_taken\|^page_lines\|^starts\|^sounds\|^web_pages\|^noted\|^→' | sed -E 's/[0-9a-f]{64}/KEY/g; s/^([a-z]*)\([^,]*, ([a-z_0-9]*)\(.*KEY.*/\1 \2(KEY)/' > "$W/$1.seen"
  in_order "$C/$1.seen" "$C/$1.same" > "$W/$1.a"; in_order "$W/$1.seen" "$C/$1.same" > "$W/$1.b"
  if diff "$W/$1.a" "$W/$1.b" > "$W/$1.diff"; then echo "ok $1: $(grep -c '^→' "$W/$1.seen") scenes"; else echo "FAIL $1"; waiting "$W/$1.out"; head -20 "$W/$1.diff"; tail -3 "$W/$1.out"; fi
}
# A scene that stops: the last step of one_button.scene waits for an atom that never comes, and the test is to name the step.
stops() {
  mkdir "$W/planted"; cp "$C"/one_button.* "$W/planted"; sed 's/has_atom(wet,\[cup\])/has_atom(wet,[plate]),note(after)/' "$C/one_button.scene" > "$W/planted/one_button.scene"
  awk '/^→/ { print "noted(after)" } { print }' "$C/one_button.seen" > "$W/planted/one_button.seen"
  SCENES="$W/planted" sh "$D/app_test.sh" one_button > "$W/stops.out"
  if grep -qF 'scene 1: waits(alice, has_atom(wet, [plate]))' "$W/stops.out"; then echo "ok stops: the step that waits is named"; else echo "FAIL stops"; head -20 "$W/stops.out"; fi
}
# The app that is made for no server: in the first scene of rendezvous.scene Alice requests Open server, rendezvous_27, and Wendy's phone does not agree, since Wendy is no service.
no_server() {
  mkdir "$W/plain"; cp "$C"/rendezvous.* "$W/plain"; sed 1q "$C/rendezvous.scene" > "$W/plain/rendezvous.scene"
  sed -e '/^committed(alice, rendezvous_27(/d' -e '/^→/q' "$C/rendezvous.seen" > "$W/plain/rendezvous.seen"
  NO_SERVER=1 SCENES="$W/plain" sh "$D/app_test.sh" rendezvous > "$W/no_server.out"
  # The lines are those of the first scene but one, the last says that the scene ended as it does with a server, and the persons wait with no other step.
  k=$(sed '/^→/q' "$C/rendezvous.seen" | wc -l); m=$(wc -l < "$W/plain/rendezvous.seen")
  if grep -q "^ok" "$W/no_server.out" && [ "$m" -eq $((k - 1)) ]; then echo "ok no_server: nobody opens a server"; else echo "FAIL no_server"; head -40 "$W/no_server.out"; fi
}
[ $# -gt 0 ] || set -- $(cd "$C" && ls *.scene | sed 's/\.scene$//') $([ ! -f "$C/one_button.scene" ] || echo stops) $([ ! -f "$C/rendezvous.scene" ] || echo no_server)
for n in "$@"; do if [ "$n" = stops ]; then stops; elif [ "$n" = no_server ]; then no_server; else scenes "$n"; fi > "$W/$n.all" & done
wait
cat "$W"/*.all | cut -c1-300; ! grep -q '^FAIL' "$W"/*.all
