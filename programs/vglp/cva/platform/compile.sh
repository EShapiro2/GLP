#!/bin/sh
# compile.sh TERM OUT [FILE ...] --- the program of the contracts of TERM, by Section 8 of the IVMAT paper.
# TERM is what term.sh prints, seven lines: the set of the contracts, [] or for a test their recipients, as cvgi.glp reads them, what the pragmas say, the contracts that they inherit from, their acts, their pragmas, and their texts.
# The app shows the texts before the person undertakes the contract.  A term with no seventh line, for a test, has none.
# The third line is empty: pragmas.glp.txt reads the sixth, and prints it.  A line of a pragma, or an act, of which Appendix B of the paper does not hold is named, and there is no program.
# So is an act of which the type of a value is not as W6 and W8 of the Calculus have it, which types.sh finds.
# A term with no fifth and sixth line has it for a test: says(MOTIONS, FACTS, CONSENTS), and says([],[],[]) where it is empty.  MOTIONS are the computable predicates that
# make a motion, FACTS the predicates that a machine finds, and CONSENTS the acts to which a person consented at an earlier act.
# The fourth line is a list with heir(M, MS) for each contract of the set and each that one of them inherits from: M is the name of
# the module of its algorithms, and MS those of the contracts that it inherits from.
# The program is the directory OUT, which is made.  Its self.glp has decides/5 and finds/5, which algorithms.glp.txt prints, the
# tables that tables.glp.txt prints from the acts of the mapping, the agent goal of agent.glp.txt, and the files that are named, as
# test.glp.txt, approves.test.txt and minutes.test.txt.  Beside it are the modules of ../algorithms that it calls, and those that these call.
# With OFFERS=1 it has also the table of offers of offers.glp.txt, which the test persons of persons.glp.txt need.
# With APP=1 it has also the table of the buttons, of buttons.glp.txt, the app of app.glp.txt, the answers to the questions, of answers.glp.txt, and the
# phone of phone.glp.txt.  Then the goal of an agent, goal.glp.txt, is in the module agents.vglp beside it, with the three volitional procedures of
# questions.vglp.txt.  With no APP the goal is in self.glp, and the files that are named have request/2, approve/3 and machine/2.
# A computable phrase with no algorithm is named, and there is no program.  With ANY=1, for a test, such a phrase is true, and a
# functional one has the value 1.  With DAY=4, for a test, a day has 4 minutes.
set -e
D=$(cd "$(dirname "$0")" && pwd); R=$(cd "$D/../../../.." && pwd); A="$D/../algorithms"; T=$1; O=$2; shift 2
W=$(mktemp -d "$D/tmp.XXXXXX"); trap 'rm -r "$W"' EXIT
cat "$D/../compiler/cvgi.glp" "$D/tables.glp.txt" "$D/offers.glp.txt" "$D/algorithms.glp.txt" > "$W/tables.glp"
HEIRS=$(sed -n 4p "$T"); [ -n "$HEIRS" ] || HEIRS="[]"
# print GOAL ARGUMENTS FROM LAST: what GOAL prints for the set of the contracts and ARGUMENTS, from the line FROM; LAST starts a line that it must have
print() {
  { echo "load ../${W#"$R/"}/tables.glp"; echo ":limit 2000000000"
    printf '%s(%s,%s).\n' "$1" "$(sed -n 1p "$T")" "$2"; echo ":quit"; } |
    (cd "$R/glp_runtime" && ${GLPC:-bin/glpc}) > "$W/$1.out"
  sed 's/^GLP> //' "$W/$1.out" | sed -n "/^%% $3/,\$p" | { grep -v '^→\|^GLP\|^$\|^red\|Goodbye' || true; } > "$W/$1"
  if ! grep -q "^$4(" "$W/$1"; then cat "$W/$1.out" >&2; exit 1; fi
}
EXPORTS=$(sh "$D/exports.sh")
SAYS=$(sed -n 3p "$T"); [ -n "$SAYS" ] || SAYS='says([],[],[])'
if [ -n "$(sed -n 6p "$T")" ]; then
  if ! sh "$D/pragmas.sh" "$T" > "$W/pragmas"; then grep '^%% Wrong' "$W/pragmas" >&2; exit 1; fi
  SAYS=$(sed -n '/^says(/p' "$W/pragmas")
  # The motion phrases that no act has go into the set of the contracts, with what the pragmas say of each.
  DECLS=$(sed -n 's/^declares(\(.*\))$/\1/p' "$W/pragmas")
  if [ -n "$DECLS" ]; then
    FIELDS="[$(echo "$DECLS" | sed 's/^computable(\([^,]*\),.*/\1/' | while read -r p; do grep "^motion($p," "$W/pragmas"; done | paste -sd, -)]"
    { printf 'set([%s,' "$(echo "$DECLS" | paste -sd, -)"; sed '1s/^set(\[//' "$T"; } > "$W/term"; T="$W/term"
  fi
  # The procedures that the pragmas give fields, and the types of their arguments.
  FROM=$(sed -n 's/^give(.*, by(\([a-z][A-Za-z0-9_]*\), \[[^]].*/\1/p' "$W/pragmas" | sort -u)
  if [ -n "$FROM" ]; then sh "$D/exports.sh" --takes $FROM >> "$W/pragmas"; TYPES="[$(sed -n '$s/takes([^[]*\[\([^]]*\)\])/\1/gp' "$W/pragmas")]"; fi
fi
KINDS='kinds([],[])'
if [ -n "$(sed -n 5p "$T")" ]; then
  if ! sh "$D/types.sh" "$T" "$(echo "$SAYS" | sed 's/^says(\(\[[^]]*\]\).*/\1/')" "$TYPES" "$FIELDS" > "$W/types"; then grep '^%% Wrong' "$W/types" >&2; exit 1; fi
  KINDS=$(sed -n '/^kinds(/p' "$W/types"); grep -v '^kinds(' "$W/types" > "$W/t"; mv "$W/t" "$W/types"
fi
# What the modules of the contracts read of the agent state.
CODES=$(sh "$D/reads.sh" $(echo "$HEIRS" | tr -c 'a-z_0-9\n' ' '))
print algorithms "$SAYS,[$EXPORTS],$HEIRS,[$CODES],$([ -n "$ANY" ] && echo yes || echo no)" 'The algorithms' finds
if grep '^%% No algorithm' "$W/algorithms" >&2; then exit 1; fi
# The table of the buttons needs neither the recipients nor the other tables, and is made at the same time.
if [ -n "$APP" ]; then sh "$D/buttons.sh" "$T" "$W/pragmas" > "$W/buttons" & B=$!; fi
# The recipients are those that the check of Section 6 finds, with the predicates that each algorithm reads, unless the second line of TERM names some, for a test.
RECS=$(sed -n 2p "$T")
if [ -z "$RECS" ] || [ "$RECS" = "[]" ]; then
  # A motion phrase has only the values of the motion.
  READS="[$({ sed -n 's/^reads_of(\([a-z][A-Za-z0-9_]*\), \(\[.*\]\))\..*/of(\1,\2)/p' "$W/algorithms"; echo "$SAYS" | sed 's/^says(\[\([^]]*\)\].*/\1/' | tr ',' '\n' | sed -n "s/^ *\('*[a-z].*\)\$/of(\1,[])/p"; } | paste -sd, -)]"
  { echo "load ../programs/vglp/cva/compiler/cvgi.glp"; echo ":limit 2000000000"; printf 'voters_by(%s,%s).\n' "$(sed -n 1p "$T")" "$READS"; echo ":quit"; } | (cd "$R/glp_runtime" && ${GLPC:-bin/glpc}) > "$W/voters.out"
  if ! grep -q '→ succeeds' "$W/voters.out"; then cat "$W/voters.out" >&2; exit 1; fi
  RECS="[$(sed -n "s/^\(GLP> \)*recipient(\([^,]*\), \([^)]*\))\$/recipient('\2','\3')/p" "$W/voters.out" | paste -sd, -)]"
fi
print tables "$RECS,$SAYS,$KINDS" 'The values' as_shown &
P=$!
# The atoms of the proposers that may break the assumption of Section 3, "The proposer", are named, and the program is made: whether an algorithm keeps the assumption is for the person who writes it.
sh "$D/proposer.sh" "$T" "$W/algorithms" "$RECS" > "$W/warnings" & N=$!
if [ -n "$OFFERS" ]; then print offers "$RECS,$SAYS" 'What a person' offers; else : > "$W/offers"; fi
wait $P
wait $N; cat "$W/warnings" >&2
PICKED=
if [ -n "$APP" ]; then wait $B
  # The value of a field that a person picks on the screen, as a move on a board: a module names the type of the value and the procedure that gives it, in a line "%% Picked: TYPE, by PROCEDURE."
  # The screen gives picked(V, move(F, T, K)), with a value V that it shows, and the procedure takes V, F, T and K, and has the type Bound.
  grep -o 'fld([^(),]*, value, [^()]*)' "$W/buttons" | sed "s/.*, value, \(.*\))\$/\1/; s/'//g" | sort -u | while IFS= read -r t; do for f in "$A"/*.glp; do sed -n "s/^%% Picked: $t, by \([a-z][A-Za-z0-9_]*\)\..*/$(basename "$f" .glp) \1 $t/p" "$f"; done; done > "$W/picks"
  { echo '%% The value of a field: that of a pick, with [] if it has none, or the value itself.'
    if [ -s "$W/picks" ]; then PICKED='picked(Value, Picked_move)'; echo 'Picked_move ::= move(Integer, Integer, Integer).'; while read -r m p t; do echo "imported procedure $m#$p(Value?, Integer?, Integer?, Integer?, Bound)."; done < "$W/picks"; fi
    echo 'procedure picked_value(Constant?, Value?, Values).'
    while read -r m p t; do echo "picked_value('$t', picked(V, move(F, T, K)), Vs?) :- $m # $p(V?, F?, T?, K?, B), of_pick(B?, Vs)."; done < "$W/picks"
    if [ -s "$W/picks" ]; then printf 'picked_value(_, V, [V?]) :- otherwise | true.\nprocedure of_pick(Bound?, Values).\nof_pick(bound(V), [V?]).\nof_pick(unbound, []).\n'; else echo 'picked_value(_, V, [V?]).'; fi; } > "$W/picked"
  TEXTS=$(sed -n '7s/^texts(\(.*\))$/\1/p' "$T"); printf '%%%% The texts of the contracts.\nprocedure texts(Texts).\ntexts(%s).\n' "${TEXTS:-[]}" > "$W/texts"; cat "$W/types" "$W/texts" "$W/picked" "$D/app.glp.txt" "$D/answers.glp.txt" "$D/phone.glp.txt" >> "$W/buttons"; if grep '^%% No algorithm' "$W/buttons" >&2; then exit 1; fi; else
  sed '/^%% The types of the answers/,$d' "$W/tables" > "$W/t"; mv "$W/t" "$W/tables"; cat "$D/quiet.glp.txt" "$D/goal.glp.txt" > "$W/buttons"
fi
# The values of the contracts, with the terms of the types of ../algorithms/self.glp, and these types.
sh "$D/types.sh" --value "$(grep '^Value ::=' "$W/tables" | sed "s/\. *\$/${PICKED:+ ; $PICKED}./")" "$TYPES" > "$W/values"
{ grep -v '^Value ::=' "$W/tables"; cat "$W/values"; } > "$W/t"; mv "$W/t" "$W/tables"
# The names of the acts that several acts have, each with its contract before it, by which the steps of a test name them.
: > "$W/named"
if grep -q 'act_named(' "$@" /dev/null; then
  { echo '%% act_named(N, I, A): the act of the implication I has the name N, which has its contract before it.'; echo 'procedure act_named(Constant?, Constant?, YesNo).'
    if [ -f "$W/pragmas" ]; then sed -n 's/^named(\(.*\))\.*$/act_named(\1, yes)./p' "$W/pragmas"; fi; echo 'act_named(_, _, no) :- otherwise | true.'; } > "$W/named"
fi
mkdir "$O"
printf '%%%% The recipients of the acts: %s.\n' "$RECS" > "$W/recipients"
cat "$W/recipients" "$W/algorithms" "$W/tables" "$W/offers" "$W/buttons" "$D/agent.glp.txt" "$D/conflicts.glp.txt" "$W/named" "$@" > "$O/self.glp"
TWO=$(sed -n 's/^\([A-Z][A-Za-z_0-9]*\) *::=.*/\1/p' "$O/self.glp" | sort | uniq -d | paste -sd' ' -)
if [ -n "$TWO" ]; then echo "%% Wrong: two types of one name: $TWO." >&2; exit 1; fi
if [ -n "$APP" ]; then sed 's/^procedure starts_up(/exported procedure starts_up(/' "$D/goal.glp.txt" | cat - "$D/questions.vglp.txt" > "$O/agents.vglp"; fi
# The modules that the files of OUT import, until each is there.
while M=$(sed -n 's/^imported procedure \([a-z_0-9]*\)#.*/\1/p' "$O"/*.glp | sort -u | while read -r m; do [ -f "$O/$m.glp" ] || [ -f "$O/$m.vglp" ] || echo "$m"; done); [ -n "$M" ]; do
  for m in $M; do sed "s|// 1440|// ${DAY:-1440}|" "$A/$m.glp" > "$O/$m.glp"; done
done
