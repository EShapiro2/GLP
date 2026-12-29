#!/bin/sh
# compile.sh TERM OUT [FILE ...] --- the program of the contracts of TERM, by Section 8 of the IVMAT paper.
# TERM has two lines, the set of the contracts and their recipients, as cvgi.glp reads them.  The program is the tables that
# tables.glp.txt prints from the acts of the mapping, the agent goal of agent.glp.txt, and the files that are named, as test.glp.txt
# and a test of the contract.  It is written to OUT.
set -e
D=$(cd "$(dirname "$0")" && pwd); R=$(cd "$D/../../../.." && pwd); T=$1; O=$2; shift 2
W=$(mktemp -d "$D/tmp.XXXXXX"); trap 'rm -r "$W"' EXIT
cat "$D/../compiler/cvgi.glp" "$D/tables.glp.txt" > "$W/tables.glp"
{ echo "load ../${W#"$R/"}/tables.glp"; echo ":limit 2000000000"; printf 'tables(%s,%s).\n' "$(sed -n 1p "$T")" "$(sed -n 2p "$T")"; echo ":quit"; } |
  (cd "$R/glp_runtime" && bin/glpc) > "$W/out"
sed 's/^GLP> //' "$W/out" | sed -n '/^%% The values/,/^frees(/p' > "$W/tables"
if ! grep -q '^frees(' "$W/tables"; then cat "$W/out" >&2; exit 1; fi
cat "$W/tables" "$D/agent.glp.txt" "$@" > "$O"
