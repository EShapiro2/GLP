#!/bin/sh
# test.sh [NAME ...] --- compiles the contracts of programs/tests/vglp/cvgi and runs their programs, with the check of each run by the function σ of Section 4 of the IVMAT paper.
# They run at the same time, those that are named, or all.  Friendship, Coins and Bonds have persons who act at random: three in Friendship, where the friend who is introduced is a recipient of the act and no voter, and two in the others.  Stays has a script, with the consent of a guest at an earlier act.
# Withdrawn has a script for the contracts of Friendship: a person cancels a request 0 to 5 inputs after it, and only the last two are taken, with a third that they do not cancel, since Ask, Attempt, Line up, Vote and Decide each wait for an input.
# Agent has goals on procedures of agent.glp.txt, agent.goal, by agent.test.txt with the program of Requests, and what the REPL is to print of them, agent.lines.
# Phones has scripts for the contracts of Friendship, and Guardians for those of Children, with phones that stop and start again, phones.goal and guardians.goal, and the attempts, votes no, commits and answers that they are to print, NAME.lines.
#   Phones 1. Unfriend, where alice knows that the phone of bob is off: one attempt, once it is on.
#   Phones 2. The same, where alice learns it after her attempt: she gives the attempt up, and takes one more once it is on.
#   Phones 3. Both unfriend, and neither has read of the other: one act is taken.
#   Phones 4. The phone of the proposer, bob, stops before it reads the vote of alice: her act waits until it is on.
#   Phones 5. Bob cancels before he votes, so he votes no and is asked again.  Once he requests the act he consents, and the second attempt commits.
#   Phones 6. Both request.  Alice cancels her request, and then says yes to that of bob, whose phone is off.
#   Phones 7. Alice cancels while the phone of bob is off, and bob says yes before he reads it: he wills the act, and his agent asks alice.
#   Phones 8. The same, and bob says yes after he reads it: his yes does nothing.
#   Phones 9. Alice cancels, and requests the act again, while the phone of bob is off: her request is cancelled and she has a new one, which bob is asked about.
#   Phones 10. The same, where the phone of bob stops before it reads the attempt: her agent gives the attempt up at once, and the second request commits.
#   Guardians 1. Wendy attempts to create a group with her guardian Zoe, whose phone stops.  Her act with Alice, which conflicts with it, waits.  Once Wendy learns that the phone is off she gives the attempt up, and the act with Alice is taken.
#   Guardians 2. Zoe allows Wendy an act, and her phone stops before it reads the vote of Wendy.  The same by Alice waits until the phone of Zoe is on.
# Starts has scripts in the same way for the contract of Ward, with an act that creates an agent.
#   Starts 1. Alice creates zoe, and is the first voter in the order of the keys.
#   Starts 2. The same, where the phone of zoe reads the attempt before the message started.
#   Starts 3. The same, where alice withdraws before the phone of zoe is on, and wills the act again.
#   Starts 4. Bob creates ada, and is the second voter in the order of the keys.
#   Starts 5. The same, where the phone of ada reads the attempt before the message started.
#   Starts 6. The same, where bob withdraws before the phone of ada is on, and wills the act again.
# Conflicts has goals on the conflicts of two acts, conflicts.glp.txt, in the same way: conflicts.goal, conflicts.test.txt and conflicts.lines, with the program of Bonds.
# Proposer has a contract with the atoms that proposer.sh names, and with some that keep the assumption: what it is to print, proposer.lines, of proposer.term and of what its algorithms read, proposer.reads.
# Places has goals on the place of a phone, sphere.glp.txt, in the same way: places.goal, places.test.txt and places.lines, with the program of Encounters.
# Names has goals on the cards of the agents, sphere.glp.txt, in the same way: names.goal, names.test.txt and names.lines, with the program of Names.
# Fair has a machine that answers each question at once: the agent goal is to read a message that arrives later, fair.test.txt.  That run does not end by itself, so it has a limit of reductions.
# Derived and Ward have a script and the lines that it is to print, NAME.lines: the first has the derived literals of both signs, with and without a witness, and the second a request that comes before the act that creates its agent.  Requests has them too, with its own answers of the persons, NAME.approves: a person refuses a request, for which there are two acts, with one answer.  Organisation has a script and lines too: a Join by the motion for another person, and a second Join by the same motion, are not taken.
# Offline has two scripts for the same contracts: Alice presents Bob's permission to the server Dave while Bob's phone is off, and the act is taken; in the second his phone is on again, he withdraws the permission, and Dave votes no to the next request.
# Directory has scripts for the contract Directory, in which the directory Dora may give Bob the link of Alice and may find it expired: the gift is first, or the expiry, or both are ready at once, and then the seed draws one of the two.  After the one the other is not taken.
# Links has a script and lines for the contracts of Rendezvous, with the algorithms of links_test.glp in place of those of Rendezvous: a ward presents a link, and is refused.  A line for each, and exit 1 if a run has a fault, takes no act or prints other lines.
D=$(cd "$(dirname "$0")" && pwd); R=$(cd "$D/../../../.." && pwd); C="$R/programs/tests/vglp/cvgi"
W=$(mktemp -d "$D/../tmp.XXXXXX"); trap 'rm -r "$W"' EXIT
# run NAME GOAL WANT FILE ...: the program of NAME.term with the files, and the goal, whose output has a line that matches WANT
run() {
  n=$1; g=$2; w=$3; shift 3; t="$C/$n.term"; [ -f "$t" ] || t="$W/$n.term"; [ -f "$t" ] || t="$C/friendship.term"; a="$C/$n.approves"; [ -f "$a" ] || a="$D/approves.test.txt"
  if ! ANY=1 DAY=4 sh "$D/compile.sh" "$t" "$W/$n" "$D/network.test.txt" "$D/test.glp.txt" "$a" "$@" "$D/minutes.test.txt" > "$W/$n.log" 2>&1; then echo "FAIL $n: no program"; tail -5 "$W/$n.log"; return; fi
  printf ':limit 2000000000\n../%s/\n%s\n:quit\n' "${W#"$R/"}/$n" "$g" | (cd "$R/glp_runtime" && ${GLPC:-bin/glpc}) > "$W/$n.out" 2>&1
  if [ -f "$C/$n.lines" ] && ! sed 's/^GLP> //' "$W/$n.out" | sed -n -E '/^(p_0|digital_identity_0)/,/^ended/p' | diff "$C/$n.lines" - > "$W/$n.diff"; then echo "FAIL $n: other lines"; cat "$W/$n.diff"; return; fi
  if l=$(sed 's/^GLP> //' "$W/$n.out" | grep "$w"); then echo "ok $n: $l"; else echo "FAIL $n"; tail -5 "$W/$n.out"; fi
}
# goals NAME TERM FILE ...: the program of TERM.term with the files, the goals of NAME.goal, and the lines that they print, NAME.lines
goals() {
  n=$1; t=$2; shift 2
  if ! ANY=1 DAY=4 sh "$D/compile.sh" "$C/$t.term" "$W/$n" "$@" > "$W/$n.log" 2>&1; then echo "FAIL $n: no program"; tail -5 "$W/$n.log"; return; fi
  { echo ":limit 2000000000"; echo "../${W#"$R/"}/$n/"; cat "$C/$n.goal"; echo ":quit"; } | (cd "$R/glp_runtime" && ${GLPC:-bin/glpc}) > "$W/$n.out" 2>&1
  if sed 's/^GLP> //' "$W/$n.out" | grep '^[A-Z][A-Za-z0-9]* = ' | diff "$C/$n.lines" - > "$W/$n.diff"; then echo "ok $n: $(grep -c . "$C/$n.lines") lines"; else echo "FAIL $n: other lines"; cat "$W/$n.diff"; fi
}
# phones NAME TERM APPROVES: the scripts of NAME.goal, with the program of TERM.term and the answers of APPROVES
phones() {
  n=$1
  if ! ANY=1 DAY=4 sh "$D/compile.sh" "$C/$2.term" "$W/$n" "$D/network.test.txt" "$D/test.glp.txt" "$3" "$D/script.glp.txt" "$D/minutes.test.txt" > "$W/$n.log" 2>&1; then echo "FAIL $n: no program"; tail -5 "$W/$n.log"; return; fi
  { echo ":limit 2000000000"; echo "../${W#"$R/"}/$n/"; cat "$C/$n.goal"; echo ":quit"; } | (cd "$R/glp_runtime" && ${GLPC:-bin/glpc}) > "$W/$n.out" 2>&1
  if sed 's/^GLP> //' "$W/$n.out" | grep -E '^took\([a-z]+, (attempts|gives_up|cancels|consents_again|votes_no|commits)\(|^answered\(|^ended\(' | grep -v '_0(' | diff "$C/$n.lines" - > "$W/$n.diff"; then echo "ok $n: $(grep -c '^ended([0-9]*, \[\])' "$C/$n.lines") scripts"; else echo "FAIL $n: other lines"; cat "$W/$n.diff"; fi
}
fair() {
  sed 's/^machine(_, \[\])\./machine(_, [report([])])./' "$D/test.glp.txt" > "$W/fair.glp"
  if ! ANY=1 DAY=4 sh "$D/compile.sh" "$C/requests.term" "$W/fair" "$D/network.test.txt" "$W/fair.glp" "$D/approves.test.txt" "$D/fair.test.txt" "$D/minutes.test.txt" > "$W/fair.log" 2>&1; then echo "FAIL fair: no program"; tail -5 "$W/fair.log"; return; fi
  printf ':limit 1000000\n../%s/\ntest_fair(Read).\n:quit\n' "${W#"$R/"}/fair" | (cd "$R/glp_runtime" && ${GLPC:-bin/glpc}) > "$W/fair.out" 2>&1
  if l=$(sed 's/^GLP> //' "$W/fair.out" | grep '^Read = yes$'); then echo "ok fair: $l"; else echo "FAIL fair"; tail -5 "$W/fair.out"; fi
}
[ $# -gt 0 ] || set -- agent phones guardians starts conflicts proposer places names fair friendship coins bonds withdrawn stays derived ward requests counts organisation links offline directory
for n in "$@"; do
  case $n in
    agent) goals agent requests "$D/network.test.txt" "$D/test.glp.txt" "$D/approves.test.txt" "$D/agent.test.txt" "$D/minutes.test.txt" ;;
    phones) phones phones friendship "$C/phones.approves" ;;
    guardians) phones guardians children "$C/children_acts.approves" ;;
    starts) phones starts ward "$D/approves.test.txt" ;;
    conflicts) goals conflicts bonds "$D/network.test.txt" "$D/test.glp.txt" "$D/approves.test.txt" "$D/conflicts.test.txt" "$D/minutes.test.txt" ;;
    proposer) if sh "$D/proposer.sh" "$C/$n.term" "$C/$n.reads" '[]' | diff "$C/$n.lines" -; then echo "ok $n: $(grep -c . "$C/$n.lines") warnings"; else echo "FAIL $n"; fi ;;
    names) APP=1 goals names names "$D/sphere.glp.txt" "$D/texts.test.txt" "$D/names.test.txt" ;;
    places) APP=1 goals places encounters "$D/sphere.glp.txt" "$D/texts.test.txt" "$D/places.test.txt" ;;
    fair) fair ;;
    friendship) OFFERS=1 run $n "runs([alice,bob,carol],1,40,1)." '^seed(1, [1-9][0-9]*, \[\],.*n(digital_friendship_1, ' "$D/persons.glp.txt" ;;
    coins|bonds) OFFERS=1 run $n "runs([alice,bob],1,40,1)." '^seed(1, [1-9][0-9]*, \[\],' "$D/persons.glp.txt" ;;
    withdrawn) run $n "$(cat "$C/$n.goal")" '^ended(3, \[\])' "$D/script.glp.txt" ;;
    offline|directory) t=$n; [ $n = directory ] || t=rendezvous
      sed "4s/heir('rendezvous',/heir('links_test',/;4s/heir('directory',/heir('links_test',/" "$C/$t.term" > "$W/$n.term"; phones $n "../../../vglp/cva/${W##*/}/$n" "$C/links.approves" ;;
    links) sed "4s/heir('rendezvous',/heir('links_test',/" "$C/rendezvous.term" > "$W/$n.term"; run $n "$(cat "$C/$n.goal")" '^ended([1-9][0-9]*, \[\])' "$D/script.glp.txt" ;;
    *) run $n "$(cat "$C/$n.goal")" '^ended([1-9][0-9]*, \[\])' "$D/script.glp.txt" ;;
  esac > "$W/$n.all" &
done
wait
cat "$W"/*.all | cut -c1-300; ! grep -q '^FAIL' "$W"/*.all
