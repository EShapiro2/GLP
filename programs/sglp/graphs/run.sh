#!/bin/bash
# programs/sglp/graphs/run.sh: a run of an sGLP source that uses the library of
# programs/sglp/graphs, over a canonical CVA platform, and the social graph its
# persons built (programs/sglp/graphs/README.md):
#
#   bash programs/sglp/graphs/run.sh <platform> <source> <until> <seed> <log> [<agents>]
#
# <platform>  a record under cascade/, as Friendship, or a directory holding
#             platform.glp and interface.glp;
# <source>    an sGLP source in the term form whose items include uses(graphs)
#             and whose run declaration names a census;
# <until>     "<count> <unit>", as "3 days";
# <seed>      the run's seed, an integer;
# <log>       the log, written; the population's draw is written beside it;
# <agents>    optional, the number of agents: N, or RxC, R rows and C columns.
#
# With <agents>, the source is run with the size of its census's family set:
# in each clause of the census its run declaration names, a call of a family
# whose size is written as a number gets the size given.  graph_ws, graph_ba
# and graph_expander get N, or R * C; graph_grid and graph_kleinberg get R and
# C, or, for N, R = C = the square root of N, and an N that is no square is
# refused.  The source itself is not changed: the run is of a copy, written
# beside the log as <log>.source.glp and kept, so that the run can be made
# again from what it leaves.  A census that calls no family with a size
# written as a number is refused, and no copy is written.
#
# It transforms the source against the platform's interface
# (programs/sglp/transform.sh --interface), runs it (programs/sglp/cva/run.sh,
# its agents the census's), and prints friendships.awk's summary of the log.
# Exits as cva/run.sh does, or 2 for a fault of its arguments or of the
# transformation, whose output it then prints.
set -u
HERE="$(cd "$(dirname "$0")" && pwd)"
GLP_DIR="$(cd "$HERE/../../.." && pwd)"
if [ $# -ne 5 ] && [ $# -ne 6 ]; then
    echo "usage: run.sh <platform> <source> <until> <seed> <log> [<agents>]" >&2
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
# The size: N, R and C; R and C empty for an N that is no square.
N= R= C=
if [ $# -eq 6 ]; then
    if [[ "$6" =~ ^([1-9][0-9]*)x([1-9][0-9]*)$ ]]; then
        R=${BASH_REMATCH[1]}; C=${BASH_REMATCH[2]}; N=$((R * C))
    elif [[ "$6" =~ ^[1-9][0-9]*$ ]]; then
        N=$6
        R=$(awk -v n="$N" 'BEGIN { r = int(sqrt(n) + 0.5); if (r * r == n) print r }')
        C=$R
    else
        echo "run.sh: <agents> is a number of agents N or rows and columns RxC, as 100 or 10x10, not $6" >&2
        exit 2
    fi
fi
OUT=$(mktemp -d)
trap 'rm -rf "$OUT"' EXIT
SRC="$2"
if [ -n "$N" ]; then
    # The copy: the source, its comments dropped and its whitespace one space,
    # quoted atoms and strings kept as written (transform.sh's term_of), each
    # clause of the census the run declaration names with its family's size
    # set, written beside the log as <log>.source.glp, a copy of an earlier
    # run removed first.  Prints the census and its size; exit 2, the fault
    # named, otherwise.
    SRC="$5.source.glp"
    rm -f "$SRC"
    SIZE_N="$N" SIZE_R="$R" SIZE_C="$C" SOURCE="$2" COPY="$SRC" perl -0777 -ne '
        my ($n, $r, $c, $f) = @ENV{qw(SIZE_N SIZE_R SIZE_C SOURCE)};
        my $q = qr/\x27(?:[^\x27\\]|\\.)*\x27|"(?:[^"\\]|\\.)*"/;
        s/($q)|%[^\n]*|(\s+)/defined $1 ? $1 : defined $2 ? " " : ""/ge;
        my $w;
        if (/\brun\(\s*([a-z]\w*)\s*,\s*\[/) { $w = $1 }
        else { print STDERR "run.sh: $f has no run declaration naming a census\n"; exit 2 }
        my ($k, $g, $sq) = (0, 0, 0);
        s{(\bclause(\((?:[^()\x27"]++|$q|(?2))*\)))}{
            my $t = $1;
            if ($t =~ /^clause\(\s*\Q$w\E\(/) {
                $k++;
                $g += ($t =~ s/\bgraph_(ws|ba|expander)\(\s*\d+\s*,/graph_$1($n,/g);
                if ($r ne "") { $g += ($t =~ s/\bgraph_(grid|kleinberg)\(\s*\d+\s*,\s*\d+\s*,/graph_$1($r, $c,/g) }
                elsif ($t =~ /\bgraph_(?:grid|kleinberg)\(\s*\d+\s*,\s*\d+\s*,/) { $sq = 1 }
            }
            $t
        }ge;
        if (!$k) { print STDERR "run.sh: $f has no clause of its census $w\n"; exit 2 }
        if ($sq) { print STDERR "run.sh: the census $w draws a grid, whose $n agents are no square: give RxC\n"; exit 2 }
        if (!$g) { print STDERR "run.sh: the census $w calls no family with its size written as a number\n"; exit 2 }
        open(my $o, ">", $ENV{COPY}) or exit 2;
        print $o $_;
        close($o) or exit 2;
        print "census $w: $n agents\n";
    ' "$2" || exit 2
fi
if ! bash "$GLP_DIR/programs/sglp/transform.sh" --interface "$P/interface.glp" --source "$SRC" --out "$OUT" > "$OUT/transform.txt" 2>&1; then
    cat "$OUT/transform.txt" >&2
    exit 2
fi
bash "$GLP_DIR/programs/sglp/cva/run.sh" "$P/platform.glp" "$OUT" census "$3" "$4" "$5"
st=$?
[ -f "$5" ] && awk -f "$HERE/friendships.awk" "$5"
exit $st
