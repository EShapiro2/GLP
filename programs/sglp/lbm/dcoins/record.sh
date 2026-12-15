#!/bin/bash
# A record of the Denominated Coins market (programs/sglp/lbm/DCoins_sglp.glp) with a census
# of its own: the source with the run line's census in place, recorded whole by
# programs/sglp/cva/record.sh over the platform of cascade/Denominated-Coins, and beside it
# the measures (replay.py --measures).
#
#   bash programs/sglp/lbm/dcoins/record.sh <persons> <dest> [<until>] [<cascade tag|dir>]
#
#   <persons>  3, 6 or 10: the census mk_town<persons> the run line names;
#   <dest>     the record's directory, simulation/DCoins/<date>/persons_<persons>,
#              which must not exist;
#   <until>    the horizon, "30 minutes" where none is given;
#   <cascade>  the cascade record of Denominated Coins whose platform is run: a tag
#              cascade/Denominated-Coins/<date>, or a directory holding platform.glp and
#              interface.glp; cascade/Denominated-Coins where none is given.
#
# The record holds what cva/record.sh writes --- DCoins_sglp.glp as run, the
# printed profiles.glp and population.glp, 1.log, 1.draw and manifest.md, on
# which cva/record.sh --check passes --- and measures.json.  summary.md, what we
# see in the run, is the owner's to write.
set -u
HERE="$(cd "$(dirname "$0")" && pwd)"
GLP_DIR="$(cd "$HERE/../../../.." && pwd)"
[ $# -ge 2 ] && [ $# -le 4 ] || { echo "usage: record.sh <persons> <dest> [<until>] [<cascade tag|dir>]" >&2; exit 2; }
P=$1; DEST=$2; UNTIL=${3:-30 minutes}; CAS=${4:-cascade/Denominated-Coins}
case "$P" in 3|6|10) ;; *) echo "record.sh: <persons> is 3, 6 or 10" >&2; exit 2 ;; esac
[ ! -e "$DEST" ] || { echo "record.sh: $DEST exists" >&2; exit 2; }
N=${UNTIL%% *}; U=${UNTIL##* }; U1=${U%s}
WORK=$(mktemp -d); trap 'rm -rf "$WORK"' EXIT
sed -e "s/^   run(mk_town[0-9]*, \(.*\), [0-9]*, [a-z]*, 1)$/   run(mk_town$P, \1, $N, $U1, 1)/" "$HERE/../DCoins_sglp.glp" > "$WORK/DCoins_sglp.glp"
grep -q "^   run(mk_town$P, .*, $N, $U1, 1)$" "$WORK/DCoins_sglp.glp" || { echo "record.sh: the run line was not put in place" >&2; exit 2; }
cd "$GLP_DIR" || exit 2
bash programs/sglp/cva/record.sh DCoins "$WORK/DCoins_sglp.glp" --cascade "$CAS" --root "$WORK/root" > "$WORK/rec.out" 2>&1 ||
    { cat "$WORK/rec.out" >&2; echo "record.sh: cva/record.sh failed" >&2; exit 1; }
REC=$(ls -d "$WORK"/root/DCoins/* | head -1)
mkdir -p "$(dirname "$DEST")" && mv "$REC" "$DEST" || exit 1
python3 -I "$HERE/replay.py" --measures "$DEST" > "$DEST/measures.json" || { echo "record.sh: the measures failed" >&2; exit 1; }
echo "record $DEST: $(ls "$DEST" | tr '\n' ' ')"
