#!/bin/sh
# steps.sh [-k DIR] [-p PLAYS] [NAME ...] --- compiles contracts of programs/tests/vglp/cvgi, runs their programs, and tests each step of each run against the printed contract, by compiler/cvgi_steps.py.
# With no app a program shows what each agent goal read and took.  Here it shows also the state of the agent goal after each.  The printed contract is what cvgi.glp prints of the set of the implications of the contracts, the first line of NAME.term, with the recipients that the program has.
# A contract with a goal, NAME.goal, runs by its script.  Each other one has persons who act at random, with SEEDS runs (3) of STEPS requests of each person (15), or those from the seed FROM to SEEDS, and the seed of a script is FROM; each of them operates two more agents.  The contracts run at the same time, four of them at once.
# With -p the program has its app, and the runs are the plays PLAYS/*.scene, of persons who press the buttons, as those of programs/cssn/scenes for children.  The REPL prints a text with no quotes, so a text of a play is given with no comma.
# With the name faults it plants a fault in the program of Friendship, one after the other, each in one clause, and the test is to find it: an act that adds another atom, a condition that the contract does not have, the order of the voters, a vote yes that is sent as no, a vote that is not taken, and a will of a volition of which the agent has a request.
# The name children_acts is a script of requests for the acts of Digital Children that random runs seldom take, children_acts.goal.  The algorithm by which the machine of a ward judges a friendship to end says no always; there it says yes, so that Judged end is taken.
# The last line for each contract has the number of its steps and of the implications that they took.  With TAKEN=1 it has these before it.  With -k the files of the runs stay in DIR.
D=$(cd "$(dirname "$0")" && pwd); R=$(cd "$D/../../../.." && pwd); C="$R/programs/tests/vglp/cvgi"
W=$(mktemp -d "$D/../tmp.XXXXXX"); trap 'rm -r "$W"' EXIT
K=; P=
while [ "$1" = -k ] || [ "$1" = -p ]; do
  if [ "$1" = -k ]; then K=$2; mkdir -p "$K"; else P=$(cd "$2" && pwd); fi
  shift 2
done
repl() { { echo ":limit 2000000000"; cat; echo ":quit"; } | (cd "$R/glp_runtime" && ${GLPC:-bin/glpc}) 2>&1; }
# program FILE ...: the program of the contract n in the directory O, with the files
program() {
  g=1; [ ${n%_acts} != children ] || g=            # Children has an algorithm for each of its computable predicates
  APP=${P:+1} OFFERS=$f ANY=$g DAY=4 sh "$D/compile.sh" "$t" "$O" "$D/network.test.txt" "$@" "$D/minutes.test.txt" > "$O.log" 2>&1 || { echo "FAIL $n: no program"; tail -5 "$O.log"; return 1; }
  # each show is printed, with the states
  sed -e 's/^shows_state(_, Sh?, Sh)\.$/shows_state(S, [now(Me?, S1?)|Sh?], Sh) :- me_of(S?, Me, S1)./' -e '/^happened(\[took(/d' -e '/^happened(\[read(/d' -e '/^commits_shown(\[took(/d' -e '/^commits_shown(\[read(/d' \
    -e 's/^happened(\[_|Xs\]) :- otherwise | .*/happened([X|Xs]) :- send_to_user([X?]), happened(Xs?)./' -e '/^deeds(\[took(/d' -e '/^deeds(\[read(/d' -e 's/^deeds(\[_|Xs\]) :- otherwise | .*/deeds([X|Xs]) :- send_to_user([X?]), deeds(Xs?)./' -e 's/^commits_shown(\[_|Sh\]) :- otherwise | .*/commits_shown([X|Sh]) :- send_to_user([X?]), commits_shown(Sh?)./' "$O/self.glp" > "$O.self" && mv "$O.self" "$O/self.glp"
  # The contract that cvgi.glp prints, with the recipients of the program.
  { echo "../programs/vglp/cva/compiler/cvgi.glp"; printf 'cvgi(%s,%s).\n' "$S" "$(sed -n 's/^%% The recipients of the acts: \(.*\)\.$/\1/p' "$O/self.glp")"; } | repl > "$O.contract" &
  I=$!
}
steps() {
  n=$1; O="$W/$n"; m=${n%_faults}; t="$C/${m%_acts}.term"; a="$C/$m.approves"
  case $m in offline|directory) t="$C/rendezvous.term"; [ $m = offline ] || t="$C/$m.term"; a="$C/links.approves"
    sed "4s/heir('rendezvous',/heir('links_test',/;4s/heir('directory',/heir('links_test',/" "$t" > "$W/$m.term"; t="$W/$m.term" ;; starts) t="$C/ward.term" ;; twice) t="$C/coins.term" ;; guardians) t="$C/children.term"; a="$C/children_acts.approves" ;; esac
  [ -f "$t" ] || t="$C/friendship.term"; [ -f "$a" ] || a="$D/approves.test.txt"
  S=$(sed -n 1p "$t")
  I=; f=
  if [ -n "$P" ]; then
    program "$D/app.test.txt" || return
    for s in "$P"/*.scene; do s=$(basename "$s" .scene); { echo "../${O#"$R/"}/"; sed 's/, / /g' "$P/$s.scene"; echo; } | repl > "$O.$s.run" & I="$I $!"; done
  elif [ -f "$C/$m.goal" ]; then
    program "$D/test.glp.txt" "$a" "$D/script.glp.txt" || return
    # The machine of a ward judges no friendship to end, by its algorithm; here it judges so, for the act that it may take then.
    [ $n != children_acts ] || { sed 's/^judges_end(_, _, _, no)\./judges_end(_, _, _, yes)./' "$O/guardians.glp" > "$O.g" && mv "$O.g" "$O/guardians.glp"; }
    scripts "$O" > "$O.out"; cut_runs "$O" "$O.out"
  else
    f=1; program "$D/test.glp.txt" "$a" "$D/persons.glp.txt" || return
    s=${FROM:-1}; while [ $s -le ${SEEDS:-3} ]; do { echo "../${O#"$R/"}/"; echo "one($2,${STEPS:-15},$s)."; } | repl > "$O.$s.run"; s=$((s + 1)); done
  fi
  wait $I
  [ $n != children_acts ] || export JUDGES=1        # in the process of this contract
  python3 "$D/../compiler/cvgi_steps.py" "$t" "$O.contract" "$O/self.glp" "$O".*.run > "$O.steps" 2>&1 && w=ok || w=FAIL
  sed -e 's|'"$W"'/||g' -e '$s/^/'"$w $n"': /' "$O.steps"
}
# scripts DIR: the program in DIR runs each script of the contract.  cut_runs NAME FILE: the output of each goal is a run, in NAME.K.run.
scripts() { { echo "../${1#"$R/"}/"; sed "s/,1)\.\$/,${FROM:-1})./" "$C/$m.goal"; echo; } | repl; }
cut_runs() { awk -v n="$1" 'BEGIN { k = 1 } { print > (n "." k ".run") } /^(GLP> )*→/ { k++ }' "$2"; for f in "$1".*.run; do grep -q '^\(GLP> \)*now(' "$f" || rm "$f"; done; }
# plant NAME BASE EXPRESSION: the program of BASE, faults or phones_faults, with a fault, by the expression of sed.
plant() {
  mkdir "$W/$1"; sed -e "$3" "$W/$2/self.glp" > "$W/$1/self.glp"
  if cmp -s "$W/$1/self.glp" "$W/$2/self.glp"; then echo "FAIL fault $1: not planted"; return; fi
  if [ "$2" = faults ]; then
    for s in 1 2 3; do { echo "../${W#"$R/"}/$1/"; echo "one([alice,bob,carol],15,$s)."; } | repl > "$W/$1.$s.run"; done
  else
    m=${2%_faults}; scripts "$W/$1" > "$W/$1.out"; cut_runs "$W/$1" "$W/$1.out"
  fi
  case $m in twice) t="$C/coins.term" ;; *) t="$C/$m.term" ;; esac; [ -f "$t" ] || t="$C/friendship.term"
  python3 "$D/../compiler/cvgi_steps.py" "$t" "$W/$2.contract" "$W/$2/self.glp" "$W/$1".*.run > "$W/$1.steps" 2>&1
  if grep -q '^FAULT' "$W/$1.steps"; then echo "ok fault $1: $(sed -n 's/^FAULT [^ ]*: //p' "$W/$1.steps" | sed -n 1p | cut -c1-200)"; else echo "FAIL fault $1: not found"; tail -3 "$W/$1.steps"; fi
}
faults() {
  steps faults '[alice,bob,carol]'; steps phones_faults & steps twice_faults & wait
  plant act faults 's/^\(changes(digital_acquaintance_1(Bob, Alice), M_, \[add(\)knows/\1friend/' > "$W/f1" &
  plant condition faults 's/^\(conds(digital_acquaintance_1(_, _), _, \[person, \)/\1has(friend, [v(alice)]), /' > "$W/f2" &
  plant order phones_faults 's/^in_order_1(sides(_, Vs, _), Us?) :- .*/in_order_1(sides(_, Vs, _), Vs?)./' > "$W/f3" &
  plant vote faults '/^acts(votes_yes(/,/^acts(/s/sends_on(P?, Me?, yes(/sends_on(P?, Me?, no(/' > "$W/f4" &
  wait
  plant silent phones_faults 's/^up_vote_1(yes, Me, e(P, K, A), G, Os, \[own(c_vote(.*/up_vote_1(yes, Me, e(P, _, _), _, Os, Os?) :- P? =?\\= Me? | true./' > "$W/f5" &
  plant will twice_faults 's/^may_change_2(yes, _, _, later)\./may_change_2(yes, _, _, now)./' > "$W/f6" &
  plant late twice_faults 's/^same_count(_, _, no) :- .*/same_count(_, _, yes) :- otherwise | true./' > "$W/f7" &
  wait
  cat "$W/f1" "$W/f2" "$W/f3" "$W/f4" "$W/f5" "$W/f6" "$W/f7"
}
[ $# -gt 0 ] || set -- friendship coins bonds hosts no_guard withdrawn stays derived ward requests counts phones twice starts guardians offline directory children_acts faults
k=0
for n in "$@"; do
  case $n in friendship|hosts|children|faults) q='[alice,bob,carol]' ;; *) q='[alice,bob]' ;; esac
  if [ $n = faults ]; then faults; else steps $n "$q"; fi > "$W/$n.all" &
  k=$((k + 1)); [ $((k % 4)) -ne 0 ] || wait
done
wait
cat "$W"/*.all | cut -c1-1500
[ -z "$K" ] || { for n in "$@"; do cp "$W/$n".* "$K/"; cp "$W/$n/self.glp" "$K/$n.self.glp"; done; }
! grep -q '^FAIL' "$W"/*.all
