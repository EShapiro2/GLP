#!/bin/sh
# proposer.sh TERM ALGORITHMS RECIPIENTS --- the warnings on the assumption of IVMAT, Section 3, "The proposer", which proposer.glp.txt prints of TERM, one a line.
# ALGORITHMS is what algorithms.glp.txt printed of it, whose reads_of/2 has what each computable phrase reads, and RECIPIENTS the list of the recipients.
set -e
D=$(cd "$(dirname "$0")" && pwd); R=$(cd "$D/../../../.." && pwd); T=$1
W=$(mktemp -d "$D/tmp.XXXXXX"); trap 'rm -r "$W"' EXIT
cat "$D/../compiler/cvgi.glp" "$D/proposer.glp.txt" > "$W/proposer.glp"
READS=$(sed -n 's/^reads_of(\([^_][^,]*\), \(\[[^]]*\]\)).*/of(\1,\2)/p' "$2" | paste -sd, -)
ACTS=$(sed -n 5p "$T"); [ -n "$ACTS" ] || ACTS='acts([])'
{ echo "load ../${W#"$R/"}/proposer.glp"; echo ":limit 2000000000"; printf 'proposer(%s,%s,[%s],%s).\n' "$(sed -n 1p "$T")" "$3" "$READS" "$ACTS"; echo ":quit"; } |
  (cd "$R/glp_runtime" && ${GLPC:-bin/glpc}) > "$W/out"
grep -q '→ succeeds' "$W/out" || { cat "$W/out" >&2; exit 1; }
sed 's/^\(GLP> \)*//' "$W/out" | grep '^%% Warning' || true
