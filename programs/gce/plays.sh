#!/bin/sh
# plays.sh [NAME ...] --- runs the plays of GCE's contracts, those named, as Stays or Funded-DAO, or all sixteen, each in the app of its digital contract (IVMAT, Appendix B).
# DIR/NAME.scene has a play on each line, persons who press the buttons of the app by the steps of programs/vglp/cva/platform/app.test.txt, and DIR/NAME.seen has the lines that it is to print, as app_test.sh there reads them.
# The implications of each contract are printed from calculus/abstract and calculus/digital of this clone, so that no copy of them is kept beside the play.
# Four run at the same time.  A line for each contract, and exit 1 if one fails.
R=$(cd "$(dirname "$0")/../.." && pwd); G="$R/programs/gce"
W=$(mktemp -d "${TMPDIR:-/tmp}/plays.XXXXXX"); trap 'rm -r "$W"' EXIT
python3 "$R/calculus/tools/spheres.py" --tree "$W/tree" > "$W/tree.log" 2>&1 || { cat "$W/tree.log"; exit 1; }
[ $# -gt 0 ] || set -- $(cd "$G" && ls */*.scene | sed 's|.*/||; s/\.scene$//')
# The REPL is built once, before four apps ask for it at the same time.
(cd "$R/glp_runtime" && echo ":quit" | bin/glpc) > "$W/repl.log" 2>&1 || { cat "$W/repl.log"; exit 1; }
mkdir "$W/plays"; BAD=0
play() {
  C="Digital $(echo "$1" | tr '-' ' ')"
  cp "$G"/*/"$1.scene" "$G"/*/"$1.seen" "$W/plays/" || return 1
  # A tree of its own, since gcsas.py writes the contracts that this one inherits from too.
  cp -R "$W/tree/digital" "$W/$1"
  (cd "$W/$1" && python3 tools/gcsas.py "$C") > "$W/$1.log" 2>&1 && sh "$R/programs/vglp/cva/platform/term.sh" "$W/$1" "$R/calculus/digital" "$C" > "$W/plays/$1.term" 2>> "$W/$1.log" || { echo "FAIL $1: no implications"; tail -5 "$W/$1.log"; return 1; }
  SCENES="$W/plays" sh "$R/programs/vglp/cva/platform/app_test.sh" "$1"
}
while [ $# -gt 0 ]; do
  P=""
  for i in 1 2 3 4; do [ $# -gt 0 ] || break; play "$1" & P="$P $!"; shift; done
  for p in $P; do wait "$p" || BAD=1; done
done
exit $BAD
