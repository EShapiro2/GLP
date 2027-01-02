#!/bin/sh
# questions_test.sh --- the questions of the app on two requests of one will (IVMAT, Appendix B): the app shows no question on a request once the act is taken, though the request is not cancelled yet, and after a yes it cancels the volition only when no request by the same will of that person is left.  The program of children.term, by questions.test.txt.  Exit 1 if an answer is another.
D=$(cd "$(dirname "$0")" && pwd); R=$(cd "$D/../../../.." && pwd)
W=$(mktemp -d "$D/../tmp.XXXXXX"); trap 'rm -r "$W"' EXIT
APP=1 DAY=4 sh "$D/compile.sh" "$R/programs/tests/vglp/cvgi/children.term" "$W/out" "$D/network.test.txt" "$D/app.test.txt" "$D/minutes.test.txt" "$D/questions.test.txt" > "$W/log" 2>&1 || { tail -5 "$W/log"; exit 1; }
{ echo "../${W#"$R/"}/out/"; echo 'shows(0, 0, R1).'; echo 'shows(0, 1, R2).'; echo 'shows(1, 1, R3).'; echo 'cancels(alice, 1, R4).'; echo 'cancels(alice, 2, R5).'; echo 'cancels(carol, 1, R6).'; echo ':quit'; } | (cd "$R/glp_runtime" && ${GLPC:-bin/glpc}) > "$W/got" 2>&1
if [ "$(sed 's/^GLP> //' "$W/got" | sed -n 's/^R[1-6] = //p' | tr '\n' ' ')" = 'yes no yes no yes yes ' ]; then echo 'ok questions: 6 answers'; else echo 'FAIL questions'; tail -20 "$W/got" | cut -c1-600; exit 1; fi
