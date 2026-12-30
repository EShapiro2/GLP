#!/bin/sh
# test.sh --- compiles the contracts of programs/tests/vglp/cvgi and runs their programs, with the check of each run by the function σ of Section 4 of the IVMAT paper.
# They run at the same time.  Friendship, Coins and Bonds have persons who act at random: three in Friendship, where the friend who is introduced is a recipient of the act and no voter, and two in the others.  Stays has a script, with the consent of a guest at an earlier act.
# Withdrawn has a script for the contracts of Friendship: a person cancels a request 0 to 3 inputs after it, and only the last two are taken, with a third that they do not cancel.
# Derived and Ward have a script and the lines that it is to print, NAME.lines: the first has the derived literals of both signs, with and without a witness, and the second a request that comes before the act that creates its agent.  Requests has them too, with its own answers of the persons, NAME.approves: a person refuses a request, for which there are two acts, with one answer.  A line for each, and exit 1 if a run has a fault, takes no act or prints other lines.
D=$(cd "$(dirname "$0")" && pwd); R=$(cd "$D/../../../.." && pwd); C="$R/programs/tests/vglp/cvgi"
W=$(mktemp -d "$D/../tmp.XXXXXX"); trap 'rm -r "$W"' EXIT
# run NAME GOAL WANT FILE ...: the program of NAME.term with the files, and the goal, whose output has a line that matches WANT
run() {
  n=$1; g=$2; w=$3; shift 3; t="$C/$n.term"; [ -f "$t" ] || t="$C/friendship.term"; a="$C/$n.approves"; [ -f "$a" ] || a="$D/approves.test.txt"
  if ! ANY=1 DAY=4 sh "$D/compile.sh" "$t" "$W/$n" "$D/network.test.txt" "$D/test.glp.txt" "$a" "$@" "$D/minutes.test.txt" > "$W/$n.log" 2>&1; then echo "FAIL $n: no program"; tail -5 "$W/$n.log"; return; fi
  printf ':limit 2000000000\n../%s/\n%s\n:quit\n' "${W#"$R/"}/$n" "$g" | (cd "$R/glp_runtime" && ${GLPC:-bin/glpc}) > "$W/$n.out" 2>&1
  if [ -f "$C/$n.lines" ] && ! sed 's/^GLP> //' "$W/$n.out" | sed -n '/^p_0/,/^ended/p' | diff "$C/$n.lines" - > "$W/$n.diff"; then echo "FAIL $n: other lines"; cat "$W/$n.diff"; return; fi
  if l=$(sed 's/^GLP> //' "$W/$n.out" | grep "$w"); then echo "ok $n: $l"; else echo "FAIL $n"; tail -5 "$W/$n.out"; fi
}
for n in friendship coins bonds; do p=alice,bob; [ $n != friendship ] || p=$p,carol; OFFERS=1 run $n "runs([$p],1,40,1)." '^seed(1, [1-9][0-9]*, \[\],' "$D/persons.glp.txt" > "$W/$n.all" & done
run withdrawn "$(cat "$C/withdrawn.goal")" '^ended(3, \[\])' "$D/script.glp.txt" > "$W/withdrawn.all" &
for n in stays derived ward requests; do run $n "$(cat "$C/$n.goal")" '^ended([1-9][0-9]*, \[\])' "$D/script.glp.txt" > "$W/$n.all" & done
wait
cat "$W"/*.all | cut -c1-300; ! grep -q '^FAIL' "$W"/*.all
