#!/bin/bash
# A run of a canonical CVA platform under sGLP (sGLP's task of 2026-10-18
# 20:50 UTC, item 2, and of 2026-10-20 08:00 UTC, items 1, 4 and 5; sGLP's
# paper, Section 4, "The run", "The screen" and "The log"; Appendix B) through
# the REPL: the harness of every canonical platform,
# self.glp.in and harness.glp.in beside this script, with agent5.glp.in or
# agent6.glp.in appended as the platform's agent is agent/5 or agent/6, with the
# platform's canonical compilation and an owner's printed profiles and
# population.
#
#   bash programs/sglp/cva/run.sh <platform.glp> <printed> <agents> <until> <seed> <log>
#
#   <platform.glp>  the platform's canonical compilation, as its cascade record
#                   holds it (cascade/<NAME>/platform.glp);
#   <printed>       a directory holding profiles.glp and population.glp, printed by
#                   programs/sglp/transform.sh --interface from the owner's sGLP
#                   source over the platform's interface;
#   <agents>        the number of agents, N >= 1, keyed p1 ... pN, each number
#                   zero-padded to the width of N (harness.glp.in), the run
#                   declaration giving a number of agents; or census, where it
#                   names a census, whose persons are the agents, keyed by
#                   their keys;
#   <until>         "<count> <unit>", the horizon, the unit second, minute, hour,
#                   day, week or year, singular or plural (Appendix B), any
#                   other refused with exit 2;
#   <seed>          the run's seed;
#   <log>           the log, written as the run goes.
#
# The platform's agent is agent/5, or agent/6 where its contract has an
# "Environment:" line, the fifth argument the environment's atoms (vGLP,
# Section 5.4); over agent/6 the owner's source defines
# environment(Person?, List(Atom)), each person's environment, which
# profiles.glp exports.  A platform of another arity, or of agent/6 with no
# environment/2 in profiles.glp, is refused with exit 2.
#
# It assembles the run's directory, programs/sglp/runs/cva_<pid>/, a
# directory of its own under programs/sglp, since a simulation of another
# project's platform lives under programs/sglp (sGLP, Udi approving, Code_inbox
# 2026-11-07 21:21 UTC), so that its chain of self.glp files reaches
# programs/sglp/self.glp, which exposes the monitor and sglp.glp to its subtree
# (TGLP modules.tex, "The -expose directive"): self.glp and harness.glp from
# the .in files, platform.glp, profiles.glp and population.glp; and removes it
# at the end.  programs/sglp/runs/ is gitignored, and holds a run's directory
# only while the run lasts: a .glp under programs/sglp is a module of
# programs/sglp while it is there (TGLP modules.tex, Compilation, first step),
# so a directory a run left behind, its process gone, is removed before the
# run starts.
# The population's draw is computed first, in a REPL session of its own, so
# that the run's machine and its log are the same with it as without, by
# draw(Keys, Seed, D) (harness.glp.in), and written beside the log, to <log>
# with its .log replaced by .draw, or with .draw added where it has none: the
# line "draw <profile> <count> ...", each profile of each dimension in the
# order population.glp declares them, then one line "agent <a> <profile> ..."
# per agent, a of 1..N in order, its profile in each dimension of its role.
# The run is run(Keys, <count>, <unit>, <seed>), Keys empty for a census, and
# the log is, as the examples' run scripts write it, one line per answer,
# "<time>\t<agent>\t<type>\t<term>", one line per element of the program's
# output to its person that the agent's screen shows,
# "<time>\t<agent>\toutput\t<element>", and the monitor's last line, the
# clock alone.
#
# Prints the goal, the draw's counts, the wall-clock time, the REPL's status
# lines, with them "messages <n>", the number of the messages the network
# delivered to the agents (harness.glp.in, leaf/6), and "reductions <n> tries
# <m>", the run's reductions and the goals it tried (the REPL's :reductions),
# and the log's size.  Exits 0 if the draw listed agents 1..N in order,
# or with a census agents 1.. in order, at least one, and the run loaded, ran
# with no error, was not refused and its monitor stopped; 1 otherwise; 2 on a
# bad argument.

set -u
HERE="$(cd "$(dirname "$0")" && pwd)"
GLP_DIR="$(cd "$HERE/../../.." && pwd)"
RT="$GLP_DIR/glp_runtime"

if [ $# -ne 6 ]; then
    echo "usage: run.sh <platform.glp> <printed> <agents> <until> <seed> <log>" >&2
    exit 2
fi
PLATFORM=$1; PRINTED=$2; N=$3; UNTIL=$4; SEED=$5; LOG=$6
read -r COUNT UNIT EXTRA <<< "$UNTIL"
if ! { [ "$N" = census ] || { [[ "$N" =~ ^[0-9]+$ ]] && [ "$N" -ge 1 ]; }; } || ! [[ "$SEED" =~ ^[0-9]+$ ]] ||
   ! [[ "$COUNT" =~ ^[0-9]+(\.[0-9]+)?$ ]] || [ -z "${UNIT:-}" ] || [ -n "${EXTRA:-}" ]; then
    echo "run.sh: <agents> is a positive integer or census, <seed> an integer, <until> \"<count> <unit>\"" >&2
    exit 2
fi
# The unit of the horizon: one of the paper's six, singular or plural (sGLP's
# paper, Appendix B: second, minute, hour, day, week and year).
case "$UNIT" in
    second|seconds|minute|minutes|hour|hours|day|days|week|weeks|year|years) ;;
    *) echo "run.sh: the unit of <until> is second, minute, hour, day, week or year, singular or plural, not $UNIT" >&2
       exit 2 ;;
esac
for f in "$PLATFORM" "$PRINTED/profiles.glp" "$PRINTED/population.glp" "$HERE/self.glp.in" "$HERE/harness.glp.in"; do
    [ -f "$f" ] || { echo "run.sh: no file $f" >&2; exit 2; }
done

# The arity of the platform's agent, from its declaration: the arguments at
# depth one of "exported procedure agent(...)."
ARITY=$(awk '/^exported procedure agent\(/ {
    s = $0; sub(/^exported procedure agent\(/, "", s); sub(/\)\.[ \t]*$/, "", s)
    d = 0; n = 1
    for (i = 1; i <= length(s); i++) {
        c = substr(s, i, 1)
        if (c == "(") d++; else if (c == ")") d--; else if (c == "," && d == 0) n++
    }
    print n; exit }' "$PLATFORM")
case "${ARITY:-}" in
    5) ;;
    6) grep -q '^exported procedure environment(Person?, List(Atom))\.$' "$PRINTED/profiles.glp" || {
           echo "run.sh: the platform's agent is agent/6, of an environment, and $PRINTED/profiles.glp exports no environment(Person?, List(Atom))" >&2
           exit 2; } ;;
    *) echo "run.sh: the platform's agent is agent/5 or agent/6, not ${ARITY:-undeclared}" >&2
       exit 2 ;;
esac

# The keys: p and the agent's number, zero-padded to the width of N; none for
# a census, whose persons' keys are the agents'.
if [ "$N" = census ]; then
    KEYS="[]"
else
    W=${#N}
    KEYS=$(awk -v n="$N" -v w="$W" 'BEGIN { for (a = 1; a <= n; a++) printf "%sp%0*d", (a > 1 ? ", " : "["), w, a; print "]" }')
fi

WORK=$(mktemp -d)
RUNS="$GLP_DIR/programs/sglp/runs"
for d in "$RUNS"/cva_*; do
    [ -d "$d" ] || continue
    kill -0 "${d##*_}" 2>/dev/null || rm -rf "$d"
done
RUNDIR="$RUNS/cva_$$"
trap 'rm -rf "$WORK" "$RUNDIR"' EXIT
mkdir -p "$RUNDIR" || exit 2
cp "$HERE/self.glp.in" "$RUNDIR/self.glp" && cat "$HERE/harness.glp.in" "$HERE/agent$ARITY.glp.in" > "$RUNDIR/harness.glp" &&
    cp "$PLATFORM" "$RUNDIR/platform.glp" && cp "$PRINTED/profiles.glp" "$RUNDIR/profiles.glp" &&
    cp "$PRINTED/population.glp" "$RUNDIR/population.glp" || exit 2

# The dimensions' profiles, in the order population.glp declares them, the
# line of each type DimensionK ::= p1 ; p2 ; ... ., a dimension's profiles
# separated by spaces and the dimensions by |.
PROFS=$(awk '
    /^Dimension[0-9]+ ::= / { sub(/^[^ ]+ ::= /, ""); sub(/\.$/, ""); gsub(/ ; /, " "); printf "%s |", $0 }' "$RUNDIR/population.glp")

case "$LOG" in
    *.log) DRAWF="${LOG%.log}.draw" ;;
    *) DRAWF="$LOG.draw" ;;
esac
rm -f "$DRAWF"
printf ':limit 1000000000000000\n%s\ndraw(%s, %s, D).\n:quit\n' "$RUNDIR" "$KEYS" "$SEED" > "$WORK/draw"
DRAW=$( (cd "$RT" && bin/glpc < "$WORK/draw" 2>&1) | awk -v n="$N" -v drawf="$DRAWF" -v profs="$PROFS" '
    { sub(/^(GLP> )+/, "") }
    /^D = \[/ && !done {
        done = 1
        s = substr($0, 6)
        k = 0
        while (match(s, /^agent\([0-9]+, [a-z][a-z0-9_]*\([a-z0-9_, ]*\)\)/)) {
            t = substr(s, 7, RLENGTH - 8)
            i = index(t, ", "); a = substr(t, 1, i - 1); t = substr(t, i + 2)
            if (a + 0 != k + 1) next
            t = substr(t, index(t, "(") + 1)
            m = split(t, p, ", ")
            line[++k] = "agent " a
            for (j = 1; j <= m; j++) { line[k] = line[k] " " p[j]; cnt[p[j]]++ }
            s = substr(s, RLENGTH + 1)
            sub(/^, /, "", s)
        }
        if (s != "]" || (n == "census" ? k < 1 : k != n + 0)) next
        nd = split(profs, ds, "|"); counts = ""
        for (j = 1; j <= nd; j++) {
            np = split(ds[j], ps, " ")
            for (q = 1; q <= np; q++) counts = counts (counts == "" ? "" : " ") ps[q] " " (cnt[ps[q]] + 0)
        }
        print "draw " counts > drawf
        for (i = 1; i <= k; i++) print line[i] > drawf
        close(drawf)
        print counts
    }')

GOAL="run($KEYS, $COUNT, $UNIT, $SEED)"
printf ':limit 1000000000000000\n%s\n:reductions\n%s.\n:quit\n' "$RUNDIR" "$GOAL" > "$WORK/input"
: > "$LOG" || exit 2
START=$(date +%s)
(cd "$RT" && bin/glpc < "$WORK/input" 2>&1) | awk -v logf="$LOG" -v status="$WORK/status" '
    { sub(/^(GLP> )+/, "") }
    /^entry\(/ {
        # entry(T, A, Type, Term): T, A and Type hold no comma.
        s = substr($0, 7, length($0) - 7)
        i = index(s, ", "); t = substr(s, 1, i - 1); s = substr(s, i + 2)
        i = index(s, ", "); a = substr(s, 1, i - 1); s = substr(s, i + 2)
        i = index(s, ", "); ty = substr(s, 1, i - 1); s = substr(s, i + 2)
        printf "%s\t%s\t%s\t%s\n", t, a, ty, s > logf; fflush(logf)
        next
    }
    /^clock\(/ {
        printf "%s\n", substr($0, 7, length($0) - 7) > logf; fflush(logf)
        clocked = 1
        next
    }
    /^messages\([0-9]+\)/ {
        print "messages " substr($0, 10, length($0) - 10) > status
        next
    }
    /^(✓ Loaded|Error|→ |\[CERTIFICATE|refused|reductions [0-9]+ tries [0-9]+$)/ { print > status }
    END { if (!clocked) print "no clock: the monitor did not stop" > status }
'
END=$(date +%s)
touch "$LOG" "$WORK/status"

echo "program $PLATFORM with $PRINTED: run of $N agents until $UNTIL seed $SEED"
echo "draw ${DRAW:-none: draw/3 gave no answer listing agents 1..$N}"
[ -n "$DRAW" ] && echo "draw $DRAWF: the counts and $(($(wc -l < "$DRAWF") - 1)) agents' profiles"
echo "wall-clock $((END - START)) s"
cat "$WORK/status"
echo "log $LOG: $(wc -l < "$LOG" | tr -d ' ') lines, $(wc -c < "$LOG" | tr -d ' ') bytes"

OK=1
[ -n "$DRAW" ] || OK=0
grep -q '✓ Loaded program' "$WORK/status" || OK=0
grep -q '^Error' "$WORK/status" && OK=0
grep -q '^no clock' "$WORK/status" && OK=0
grep -q '^refused' "$WORK/status" && OK=0
[ "$OK" = 1 ] && exit 0 || exit 1
