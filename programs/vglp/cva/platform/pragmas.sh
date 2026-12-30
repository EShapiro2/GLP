#!/bin/sh
# pragmas.sh TERM > OUT --- what the reader of the pragmas, pragmas.glp.txt, prints of TERM, which term.sh prints: a line "%% Wrong" for each line of a pragma, and each act, of which Appendix B of the IVMAT paper does not hold.
# Exit 1 if there is such a line.  compile.sh reads the pragmas so too.
set -e
D=$(cd "$(dirname "$0")" && pwd); R=$(cd "$D/../../../.." && pwd); T=$1
W=$(mktemp -d "$D/tmp.XXXXXX"); trap 'rm -r "$W"' EXIT
cat "$D/../compiler/cvgi.glp" "$D/tables.glp.txt" "$D/algorithms.glp.txt" "$D/pragmas.glp.txt" > "$W/pragmas.glp"
EXPORTS=$(sh "$D/exports.sh")
{ echo "load ../${W#"$R/"}/pragmas.glp"; echo ":limit 2000000000"
  printf 'pragmas(%s,%s,%s,[%s],%s).\n' "$(sed -n 1p "$T")" "$(sed -n 5p "$T")" "$(sed -n 6p "$T")" "$EXPORTS" "$(sed -n 4p "$T")"; echo ":quit"; } |
  (cd "$R/glp_runtime" && ${GLPC:-bin/glpc}) > "$W/out"
sed 's/^GLP> //' "$W/out" | sed -n '/^%% What the pragmas/,/^says(/p' > "$W/said"
grep -q '^says(' "$W/said" || { cat "$W/out" >&2; exit 2; }
cat "$W/said"; ! grep -q '^%% Wrong' "$W/said"
