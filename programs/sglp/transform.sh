#!/bin/bash
# The transformation of the sGLP sources of the two examples and of the eight
# run tests into GLP (programs/sglp/transform/transform.glp; sGLP's paper, the
# repository svGLP-Stochastic-Volitional-GLP, Section 4, "The transformation"),
# through the REPL.
#
#   bash programs/sglp/transform.sh            print into the programs' directories
#   bash programs/sglp/transform.sh <dir>      print into <dir>/examples/social_graph/, <dir>/examples/coins/,
#                                              <dir>/tests/reader/, <dir>/tests/delivery/,
#                                              <dir>/tests/receipt/, <dir>/tests/panel/,
#                                              <dir>/tests/numbers/, <dir>/tests/steps/,
#                                              <dir>/tests/screen/ and <dir>/tests/census/
#   bash programs/sglp/transform.sh --check    print into a scratch directory and compare
#   bash programs/sglp/transform.sh --source <src> [--check]
#                                              print <src>/profiles.glp and <src>/population.glp
#                                              from the sGLP source in <src>, a directory
#                                              of its own under programs/sglp, or with --check compare
#   bash programs/sglp/transform.sh --interface <iface> --source <file> --out <dir> [--check]
#                                              print <dir>/profiles.glp and <dir>/population.glp
#                                              from an owner's sGLP source <file> over a
#                                              canonical CVA platform and the platform's
#                                              interface <iface>, or with --check compare
#
# It reads the terms V and S of the clause source(V, S) of each program's
# *_sglp.glp, and in one REPL session it loads programs/sglp/transform, the
# transformation's directory, and calls transform(P, V, S, Part) for
# P social_graph, coins, reader, delivery, receipt, panel, numbers, steps, screen and census and Part profiles
# and population, and writes what each prints between its lines "%% transform
# begin" and "%% transform end" to its directory's Part.glp:
# examples/social_graph/profiles.glp and examples/social_graph/population.glp, from
# examples/social_graph/graph_sglp.glp; examples/coins/profiles.glp and examples/coins/population.glp,
# from examples/coins/coins_sglp.glp; and the run tests' (xi) to (xiv), tests/reader/
# from rating_sglp.glp, tests/delivery/ from chat_sglp.glp, tests/receipt/ from
# receipt_sglp.glp, tests/panel/ from show_sglp.glp, tests/numbers/ from
# total_sglp.glp (sGLP's task of 2026-10-14 09:46 UTC, item 3), tests/steps/ from
# steps_sglp.glp (sGLP's task of 2026-10-18 20:52 UTC, item 1), and tests/screen/ from
# notes_sglp.glp and tests/census/ from village_sglp.glp (sGLP's task of 2026-10-20
# 08:00 UTC, item 7), the run tests' programs
# holding no call of the transformation (sGLP's tasks 6 and 8 of 2026-10-10
# 07:59 and 09:33 UTC).  The sources are read here and not by the
# transformation, since a qualifier names a child of the caller's directory
# (TGLP, modules.tex, Compilation) and the programs' directories are siblings
# of programs/sglp/transform (sGLP #12, Code_inbox 2026-11-11 20:14 UTC, item
# 5).  --check says whether the files in place are what it prints.
#
# Prints one line per file.  Exits 0 if all twenty were printed, with no fault
# of the checks (a line "%% not transformed: ..."), and, with --check, each is
# byte for byte the file in place; 1 otherwise, the faults or the differing
# files named; 2 on a bad argument.
#
# With --source <src> it transforms a program whose directory is one of its
# own, not one of the examples' (Integration's ruling of 2026-10-16 10:52 UTC,
# item 1, with sGLP's agreement of 2026-10-15 21:28 UTC), under programs/sglp,
# where a simulation of another project's platform lives (sGLP, Udi approving,
# Code_inbox 2026-11-07 21:21 UTC), as programs/sglp/tests/outside: the sGLP source
# is <src>'s one file *_sglp.glp, in the term form (README.md, "The term
# form"), holding the declaration exported procedure source(SglpTerms,
# SglpTerms) and the unit clause source(V, S) and nothing else but comments; in
# the same REPL session it calls transform_terms(V, S, Part) for Part profiles
# and population, V and S the clause's arguments as written, and writes the two
# parts to <src>, or with --check compares them with those in <src>.  The
# printed modules call the monitor and name sglp.glp's Span and Slot, which
# programs/sglp/self.glp exposes to its subtree, <src> among it, as it exposes
# sglp.glp's span/2 to the harness (TGLP modules.tex, "The -expose directive").
#
# With --interface <iface> --source <file> --out <dir> it transforms an owner's
# sGLP source over a canonical CVA platform (sGLP's task of 2026-10-18 20:50
# UTC, item 1; claude.md, "Code", the simulation of a platform under sGLP):
# <file>, the owner's <NAME>_sglp.glp, holds the declaration exported procedure
# source(SglpTerms) and the unit clause source(S), S the sGLP program in the
# term form and nothing of the platform's interface, which is <iface>, the
# interface the cascade prints beside the platform's .vglp
# (programs/sglp/cva/interface.sh), holding the declaration exported procedure
# interface(SglpTerms) and the unit clause interface(V); in one REPL session it
# calls transform_terms(V, S, Part) for Part cva_profiles and cva_population,
# the profiles and the population of a canonical platform, whose keys are its
# Key, the population with the run's entries of one arity that the harness of
# every canonical platform calls (programs/sglp/cva/), and writes the two parts to
# <dir> as profiles.glp and population.glp, or with --check compares them with
# those in <dir>.
# The parts are written to <dir> and not beside the source, since a .glp in an
# owner's directory is a module of the owner's program.
# An item uses(Name) of such an S, at the list's top level (a term uses(Name)
# inside an item, or inside a quoted atom, is no item), is replaced, before
# the session, by the items
# of the library programs/sglp/<Name>/library.glp, which holds the declaration
# exported procedure library(SglpTerms) and the unit clause library(L), L a
# non-empty list of items in the term form; a library may itself use another,
# and a source names each library once (programs/sglp/graphs/README.md).

set -u
HERE="$(cd "$(dirname "$0")" && pwd)"
GLP_DIR="$(cd "$HERE/../.." && pwd)"
RT="$GLP_DIR/glp_runtime"

usage() {
    echo "usage: transform.sh [<dir> | --check | --source <src> [--check] | --interface <iface> --source <file> --out <dir> [--check]]" >&2
    exit 2
}
CHECK=0
SRC=
IFACE=
# term_of <file> <name> <arity>: the arguments of the one unit clause
# <name>(...) of <file>, its comments dropped and its whitespace one space,
# quoted atoms and strings kept as written, where what is left is its
# declaration exported procedure <name>(SglpTerms, ...) and the clause.
term_of() {
    TERM_NAME="$2" TERM_ARITY="$3" perl -0777 -ne '
        my ($name, $n) = ($ENV{TERM_NAME}, $ENV{TERM_ARITY});
        my $q = qr/\x27(?:[^\x27\\]|\\.)*\x27|"(?:[^"\\]|\\.)*"/;
        s/($q)|%[^\n]*|(\s+)/defined $1 ? $1 : defined $2 ? " " : ""/ge;
        my $ts = join("\\s*,\\s*", ("SglpTerms") x $n);
        s/^\s*(?:exported\s+)?procedure\s+$name\s*\(\s*$ts\s*\)\s*\.//;
        print $1 if /^\s*$name\s*\((.*)\)\s*\.\s*$/s;
    ' "$1"
}
# source_of <dir>: the arguments V, S of the unit clause source(V, S) of
# <dir>'s one *_sglp.glp, its comments dropped and its whitespace one space,
# quoted atoms and strings kept as written, where what is left is its
# declaration exported procedure source(SglpTerms, SglpTerms) and the clause;
# exit 2, the fault named, otherwise.
source_of() {
    local f
    set -- "$1"/*_sglp.glp
    if [ $# -ne 1 ] || [ ! -f "$1" ]; then
        echo "transform.sh: ${1%/\*_sglp.glp} holds no single *_sglp.glp" >&2
        return 2
    fi
    f=$(term_of "$1" source 2)
    if [ -z "$f" ]; then
        echo "transform.sh: $1 is not the declaration and the clause source(V, S)" >&2
        return 2
    fi
    printf '%s' "$f"
}
# first_use <S>: "<Name> <start> <length>" for the first item of the list S,
# at its top level, that is uses(Name), its place in S by characters; nothing
# if there is none, or S is not a list.  An item is what lies between the
# list's commas at depth 0, quoted atoms and strings taken whole, so a term
# uses(Name) inside an item, or inside a quoted atom, is no item.
first_use() {
    S="$1" perl -e '
        my $s = $ENV{S};
        my $q = qr/\x27(?:[^\x27\\]|\\.)*\x27|"(?:[^"\\]|\\.)*"/;
        $s =~ /^(\s*\[)/ or exit 0;
        pos($s) = length $1;
        my ($d, $b) = (0, pos($s));
        my $item = sub {
            my ($from, $to) = @_;
            my $t = substr($s, $from, $to - $from);
            my ($l) = $t =~ /^(\s*)/; $t =~ s/^\s+//; $t =~ s/\s+$//;
            if ($t =~ /^uses\(([a-z][a-z0-9_]*)\)$/) { print "$1 ", $from + length $l, " ", length $t; exit 0 }
        };
        while ($s =~ /\G($q|[^,()\[\]{}\x27"]+|[(\[{]|[)\]}]|,|.)/gcs) {
            my $t = $1;
            if ($t =~ /^[(\[{]$/) { $d++ }
            elsif ($t =~ /^[)\]}]$/) {
                if ($d == 0) { $item->($b, pos($s) - 1); exit 0 }
                $d--;
            }
            elsif ($t eq "," && $d == 0) { $item->($b, pos($s) - 1); $b = pos($s) }
        }'
}
# uses_of <S>: S, each item uses(Name) of the list S, at its top level,
# replaced by the items of the library $HERE/<Name>/library.glp, the first
# such item each time round, until none is left; exit 2, the fault named, for
# a library missing, not the declaration and a non-empty clause library(L), or
# uses nested more than 16 deep.  A library's items take the item's place in
# S, so an item uses(Name) of the library is an item of S's top level too.
uses_of() {
    local s="$1" name lib items at n=0
    while at=$(first_use "$s") && [ -n "$at" ]; do
        n=$((n + 1))
        if [ "$n" -gt 16 ]; then
            echo "transform.sh: uses(...) nested more than 16 deep" >&2
            return 2
        fi
        name="${at%% *}"
        lib="$HERE/$name/library.glp"
        if [ ! -f "$lib" ]; then
            echo "transform.sh: uses($name): no library $lib" >&2
            return 2
        fi
        items=$(term_of "$lib" library 1)
        s=$(S="$s" AT="${at#* }" ITEMS="$items" perl -e '
            my ($s, $at, $it) = @ENV{qw(S AT ITEMS)};
            my ($from, $len) = split / /, $at;
            $it =~ s/^\s*\[\s*//; $it =~ s/\s*\]\s*$// or exit 3;
            exit 3 if $it eq "";
            substr($s, $from, $len) = $it;
            print $s;') || {
            echo "transform.sh: $lib is not the declaration and a non-empty clause library(L)" >&2
            return 2
        }
    done
    printf '%s' "$s"
}
if [ $# -ge 1 ] && [ "$1" = "--interface" ]; then
    { { [ $# -eq 6 ] || { [ $# -eq 7 ] && [ "$7" = "--check" ]; }; } &&
      [ "$3" = "--source" ] && [ "$5" = "--out" ]; } || usage
    [ -f "$2" ] || { echo "transform.sh: no interface $2" >&2; exit 2; }
    [ -f "$4" ] || { echo "transform.sh: no sGLP source $4" >&2; exit 2; }
    [ -d "$6" ] || { echo "transform.sh: no directory $6" >&2; exit 2; }
    IFACE="$2"; SRCF="$4"; DEST="$(cd "$6" && pwd)"
    [ $# -eq 7 ] && CHECK=1
fi
if [ -n "$IFACE" ]; then
    V=$(term_of "$IFACE" interface 1)
    S=$(term_of "$SRCF" source 1)
    if [ -z "$V" ]; then
        echo "transform.sh: $IFACE is not the declaration and the clause interface(V)" >&2
        exit 2
    fi
    if [ -z "$S" ]; then
        echo "transform.sh: $SRCF is not the declaration and the clause source(S)" >&2
        exit 2
    fi
    S=$(uses_of "$S") || exit 2
fi
if [ -n "$IFACE" ]; then
    :
elif [ $# -ge 1 ] && [ "$1" = "--source" ]; then
    { [ $# -eq 2 ] || { [ $# -eq 3 ] && [ "$3" = "--check" ]; }; } || usage
    [ -d "$2" ] || { echo "transform.sh: no directory $2" >&2; exit 2; }
    SRC="$(cd "$2" && pwd)"
    [ $# -eq 3 ] && CHECK=1
elif [ $# -gt 1 ]; then
    usage
fi
WORK=$(mktemp -d)
trap 'rm -rf "$WORK"' EXIT

if [ -n "$IFACE" ]; then
    if [ "$CHECK" = 1 ]; then OUT="$WORK/out"; else OUT="$DEST"; fi
    BASE="$DEST"
    mkdir -p "$OUT" || exit 2
    PARTS="profiles population"
    {
        echo ':limit 1000000000000000'
        echo "$HERE/transform"
        echo "transform_terms($V, $S, cva_profiles)."
        echo "transform_terms($V, $S, cva_population)."
        echo ':quit'
    } > "$WORK/input"
elif [ -n "$SRC" ]; then
    # The source: <src>'s one *_sglp.glp, its comments dropped and its
    # whitespace one space, quoted atoms and strings kept as written; what is
    # left must be the declaration and the clause source(V, S), whose arguments
    # are the goal's.
    VS=$(source_of "$SRC") || exit 2
    if [ "$CHECK" = 1 ]; then OUT="$WORK/out"; else OUT="$SRC"; fi
    BASE="$SRC"
    mkdir -p "$OUT" || exit 2
    PARTS="profiles population"
    {
        echo ':limit 1000000000000000'
        echo "$HERE/transform"
        for p in $PARTS; do
            echo "transform_terms($VS, $p)."
        done
        echo ':quit'
    } > "$WORK/input"
else
    if [ $# -eq 0 ]; then
        OUT="$HERE"
    elif [ "$1" = "--check" ]; then
        CHECK=1
        OUT="$WORK/out"
    else
        OUT="$1"
    fi
    BASE="$HERE"
    mkdir -p "$OUT/examples/social_graph" "$OUT/examples/coins" "$OUT/tests/reader" "$OUT/tests/delivery" "$OUT/tests/receipt" "$OUT/tests/panel" "$OUT/tests/numbers" "$OUT/tests/steps" "$OUT/tests/screen" "$OUT/tests/census" || exit 2

    for prog in examples/social_graph examples/coins tests/reader tests/delivery tests/receipt tests/panel tests/numbers tests/steps tests/screen tests/census; do
        v=$(source_of "$HERE/$prog") || exit 2
        printf -v "VS_${prog##*/}" '%s' "$v"
    done
    PARTS="examples/social_graph/profiles examples/social_graph/population examples/coins/profiles examples/coins/population tests/reader/profiles tests/reader/population tests/delivery/profiles tests/delivery/population tests/receipt/profiles tests/receipt/population tests/panel/profiles tests/panel/population tests/numbers/profiles tests/numbers/population tests/steps/profiles tests/steps/population tests/screen/profiles tests/screen/population tests/census/profiles tests/census/population"
    {
        echo ':limit 1000000000000000'
        echo "$HERE/transform"
        for p in $PARTS; do
            prog=${p%/*}
            vn="VS_${prog##*/}"
            echo "transform(${prog##*/}, ${!vn}, ${p##*/})."
        done
        echo ':quit'
    } > "$WORK/input"
fi

(cd "$RT" && bin/glpc < "$WORK/input" > "$WORK/repl.out" 2>&1)

# The REPL's output: the lines between each "%% transform begin" and its
# "%% transform end", in the order of the goals, to the parts' files.  A line
# may carry the prompt "GLP> ".
awk -v out="$OUT" -v parts="$PARTS" '
    BEGIN { n = split(parts, p, " "); k = 0 }
    { sub(/^(GLP> )+/, "") }
    $0 == "%% transform begin" { k++; f = out "/" p[k] ".glp"; printf "" > f; on = 1; next }
    $0 == "%% transform end" && on { close(f); on = 0; done[k] = 1; next }
    on { print > f; if ($0 ~ /^%% not transformed/) print "fault " p[k] ": " $0 }
    END {
        for (i = 1; i <= n; i++) if (!(i in done)) print "missing " p[i]
    }
' "$WORK/repl.out" > "$WORK/status"

OK=1
if [ -s "$WORK/status" ]; then
    cat "$WORK/status"
    grep -q '^✓ Loaded program' "$WORK/repl.out" || grep -E '^(GLP> )*Error' "$WORK/repl.out" | head -20
    OK=0
fi
for p in $PARTS; do
    f="$OUT/$p.glp"
    if [ "$CHECK" = 1 ]; then
        if [ -f "$f" ] && cmp -s "$f" "$BASE/$p.glp"; then
            echo "$p.glp: as printed"
        else
            echo "$p.glp: NOT as printed"
            [ -f "$f" ] && diff "$BASE/$p.glp" "$f" | head -20
            OK=0
        fi
    elif [ -f "$f" ]; then
        echo "$f: $(wc -l < "$f" | tr -d ' ') lines"
    fi
done

[ "$OK" = 1 ] && exit 0 || exit 1
