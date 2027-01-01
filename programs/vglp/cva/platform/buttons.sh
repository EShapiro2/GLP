#!/bin/sh
# buttons.sh TERM SAID > OUT --- the table of the buttons of the app, which buttons.glp.txt prints of TERM and of SAID, what pragmas.sh printed of it.
set -e
D=$(cd "$(dirname "$0")" && pwd); R=$(cd "$D/../../../.." && pwd); T=$1
W=$(mktemp -d "$D/tmp.XXXXXX"); trap 'rm -r "$W"' EXIT
cat "$D/../compiler/cvgi.glp" "$D/tables.glp.txt" "$D/offers.glp.txt" "$D/algorithms.glp.txt" "$D/pragmas.glp.txt" "$D/buttons.glp.txt" > "$W/buttons.glp"
OUTS=$(grep '^button(\|^motion(\|^found_by(\|^stand(\|^sent_in(\|^sounding(\|^web_page(\|^give(\|^takes(\|^looks(\|^paged(\|^phrase_of(\|^list_of(' "$2" | paste -sd, - || true)
{ echo "load ../${W#"$R/"}/buttons.glp"; echo ":limit 2000000000"
  printf 'buttons(%s,%s,%s,%s,[%s],[%s],%s).\n' "$(sed -n 1p "$T")" "$(sed -n 2p "$T")" "$(sed -n '/^says(/p' "$2")" "$(sed -n 5p "$T")" "$OUTS" "$(sh "$D/exports.sh")" "$(sed -n 4p "$T")"; echo ":quit"; } |
  (cd "$R/glp_runtime" && ${GLPC:-bin/glpc}) > "$W/out"
sed 's/^GLP> //' "$W/out" | sed -n '/^%% The buttons/,$p' | { grep -v '^→\|^GLP\|^$\|^red\|Goodbye' || true; } > "$W/buttons"
grep -q '^implied_acts(' "$W/buttons" || { cat "$W/out" >&2; exit 1; }
cat "$W/buttons"
