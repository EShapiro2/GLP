#!/bin/bash
# cascade-drafts.sh --- the cascade on the draft contracts of this directory whose names are in no table
# (NAMES-drafts.txt: Mesh Feeds and its five parts, Yuval Lande's drafts for GFF, Section 4 of the GFF paper,
# whose names Udi has not yet ruled).
#
#   bash programs/gff/cascade-drafts.sh <outdir> [<contract> ...]      default: the six of NAMES-drafts.txt
#
# The tools read a contract's name from calculus/NAMES.txt; these drafts are in it nowhere, so the Calculus's
# tools get NAMES-drafts.txt by CALCULUS_NAMES (calculus/tools/names.py) and vGLP's pragmas.sh the whole table with
# them by CONTRACT_NAMES, a temporary file.  cascade.sh writes its record into cascade/<File>/; this script moves
# each record to <outdir>/<File>/, so that nothing is left under cascade/, which is Code's.  Writes nothing else in
# the tree; prints cascade.sh's lines.  Yuval Lande, 2026-12-07; for Mesh Feeds since 2026-12-21.
set -u
HERE="$(cd "$(dirname "$0")" && pwd)"
GLP_DIR="$(cd "$HERE/../.." && pwd)"
[ $# -ge 1 ] || { echo "usage: cascade-drafts.sh <outdir> [<contract> ...]" >&2; exit 2; }
OUTDIR="$1"; shift
[ $# -ge 1 ] || set -- mesh_following mesh_links mesh_settling mesh_leaving mesh_delivery mesh_feeds
mkdir -p "$OUTDIR" || exit 2
OUTDIR="$(cd "$OUTDIR" && pwd)"
NAMES=$(mktemp)
trap 'rm -f "$NAMES"' EXIT
cat "$GLP_DIR/calculus/NAMES.txt" "$HERE/NAMES-drafts.txt" > "$NAMES"
export CALCULUS_NAMES="$HERE/NAMES-drafts.txt" CONTRACT_NAMES="$NAMES"
st=0
for n in "$@"; do
    f=$(awk -F' [|] ' -v k="$n" '$4 == k { print $3 }' "$HERE/NAMES-drafts.txt")
    [ -n "$f" ] || { echo "cascade-drafts.sh: $n is not in NAMES-drafts.txt" >&2; st=2; continue; }
    [ -e "$GLP_DIR/cascade/$f" ] && { echo "cascade-drafts.sh: cascade/$f is there already; left as it is" >&2; st=2; continue; }
    bash "$GLP_DIR/cascade.sh" "$n" || st=1
    if [ -d "$GLP_DIR/cascade/$f" ]; then
        rm -rf "${OUTDIR:?}/${f:?}"
        mv "$GLP_DIR/cascade/$f" "$OUTDIR/$f"
        echo "$n: record moved to $OUTDIR/$f"
    fi
done
exit $st
