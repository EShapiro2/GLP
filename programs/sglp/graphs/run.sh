#!/bin/bash
# programs/sglp/graphs/run.sh: a run of an sGLP source that uses the library of
# programs/sglp/graphs, over a canonical CVA platform, and the social graph its
# persons built (programs/sglp/graphs/README.md):
#
#   bash programs/sglp/graphs/run.sh <platform> <source> <until> <seed> <log>
#
# <platform>  a record under cascade/, as Friendship, or a directory holding
#             platform.glp and interface.glp;
# <source>    an sGLP source in the term form whose items include uses(graphs)
#             and whose run declaration names a census;
# <until>     "<count> <unit>", as "3 days";
# <seed>      the run's seed, an integer;
# <log>       the log, written; the population's draw is written beside it.
#
# It transforms the source against the platform's interface
# (programs/sglp/transform.sh --interface), runs it (programs/sglp/cva/run.sh,
# its agents the census's), and prints friendships.awk's summary of the log.
# Exits as cva/run.sh does, or 2 for a fault of its arguments or of the
# transformation, whose output it then prints.
set -u
HERE="$(cd "$(dirname "$0")" && pwd)"
GLP_DIR="$(cd "$HERE/../../.." && pwd)"
if [ $# -ne 5 ]; then
    echo "usage: run.sh <platform> <source> <until> <seed> <log>" >&2
    exit 2
fi
P="$1"
[ -d "$P" ] || P="$GLP_DIR/cascade/$1"
if [ ! -f "$P/platform.glp" ] || [ ! -f "$P/interface.glp" ]; then
    echo "run.sh: no platform.glp and interface.glp in $1 or cascade/$1" >&2
    exit 2
fi
P="$(cd "$P" && pwd)"
[ -f "$2" ] || { echo "run.sh: no source $2" >&2; exit 2; }
OUT=$(mktemp -d)
trap 'rm -rf "$OUT"' EXIT
if ! bash "$GLP_DIR/programs/sglp/transform.sh" --interface "$P/interface.glp" --source "$2" --out "$OUT" > "$OUT/transform.txt" 2>&1; then
    cat "$OUT/transform.txt" >&2
    exit 2
fi
bash "$GLP_DIR/programs/sglp/cva/run.sh" "$P/platform.glp" "$OUT" census "$3" "$4" "$5"
st=$?
[ -f "$5" ] && awk -f "$HERE/friendships.awk" "$5"
exit $st
