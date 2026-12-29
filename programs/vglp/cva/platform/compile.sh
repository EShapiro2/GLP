#!/bin/sh
# compile.sh TERM OUT [FILE ...] --- the program of the contracts of TERM, by Section 8 of the IVMAT paper.
# TERM has two or three lines: the set of the contracts, their recipients, as cvgi.glp reads them, and what the pragmas say,
# says(MOTIONS, FACTS, CONSENTS), which is says([],[],[]) where TERM has no third line.  MOTIONS are the computable predicates that
# make a motion, FACTS the predicates that a machine finds, and CONSENTS the acts to which a person consented at an earlier act.
# The program is the tables that tables.glp.txt prints from the acts of the mapping, the agent goal of agent.glp.txt, and the files
# that are named, as test.glp.txt and algorithms.test.txt.  With OFFERS=1 it has also the table of offers of offers.glp.txt, which
# the test persons of persons.glp.txt need.  It is written to OUT.
set -e
D=$(cd "$(dirname "$0")" && pwd); R=$(cd "$D/../../../.." && pwd); T=$1; O=$2; shift 2
W=$(mktemp -d "$D/tmp.XXXXXX"); trap 'rm -r "$W"' EXIT
cat "$D/../compiler/cvgi.glp" "$D/tables.glp.txt" "$D/offers.glp.txt" > "$W/tables.glp"
SAYS=$(sed -n 3p "$T"); [ -n "$SAYS" ] || SAYS='says([],[],[])'
# print GOAL FROM LAST: the table that GOAL prints, from the line FROM; LAST starts a line that it must have
print() {
  { echo "load ../${W#"$R/"}/tables.glp"; echo ":limit 2000000000"
    printf '%s(%s,%s,%s).\n' "$1" "$(sed -n 1p "$T")" "$(sed -n 2p "$T")" "$SAYS"; echo ":quit"; } |
    (cd "$R/glp_runtime" && bin/glpc) > "$W/out"
  sed 's/^GLP> //' "$W/out" | sed -n "/^%% $2/,\$p" | grep -v '^→\|^GLP\|^$\|^red\|Goodbye' > "$W/$1"
  if ! grep -q "^$3(" "$W/$1"; then cat "$W/out" >&2; exit 1; fi
}
print tables 'The values' consent_of
if [ -n "$OFFERS" ]; then print offers 'What a person' offers; else : > "$W/offers"; fi
cat "$W/tables" "$W/offers" "$D/agent.glp.txt" "$@" > "$O"
