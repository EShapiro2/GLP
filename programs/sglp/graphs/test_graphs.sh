#!/bin/bash
# Tests of programs/sglp/graphs (programs/sglp/graphs/README.md), each run of
# build_sglp.glp over the canonical platform of the cascade's record
# Friendship, 16 agents but where run.sh's <agents> sets another number, three
# simulated days:
#
# 1. the include, the transformation's transform_uses/4: build_sglp.glp, which
#    names the library by uses(graphs), transforms; a source whose item
#    uses(nosuch) names no library is a fault of the transformation, the item
#    named; a term uses(nosuch) that is no item of the source's list, inside a
#    quoted atom or inside an item, is not replaced and the source transforms;
# 2. the grid, 4 x 4: its 24 friendships are the grid's, each shown by both
#    sides, and each step is proposed once;
# 3. Kleinberg's grid, 4 x 4, a long-range contact each, X = 2: every friendship
#    of the grid and at most 16 more, the long-range ones;
# 4. Watts-Strogatz, K = 4, B = 0.2: 32 friendships, as many as the ring's; seed
#    1 again gives the same log, and seed 2 another graph;
# 5. Barabasi-Albert, M = 2: 28 friendships, M for each agent after the first
#    M + 1;
# 6. the random out-graph, D = 3: between 24 and 48 friendships, each agent
#    with at least 3 friends, the graph connected, and no agent proposing a
#    friendship to more than the 3 it chose; seed 2 another graph; D = 2
#    refused, the census drawing no one;
# 6a. who proposes: no agent proposes a friendship to more than its family's
#    parameters give, 2 in the grid, 2 + Q = 3 in Kleinberg's, K/2 = 2 in
#    Watts-Strogatz and M = 2 in Barabasi-Albert; Watts-Strogatz with B = 1.5,
#    outside 0 =< B =< 1, is refused, the census drawing no one;
# 7. the number of agents, run.sh's <agents>: Watts-Strogatz at 24, its 48
#    friendships; the grid at 3x5, the 3 x 5 grid's 22 friendships, and at 9
#    the 3 x 3 grid's 12; refused, before any run, are a grid at 10, which is
#    no square, an <agents> that is neither N nor RxC, and a census whose
#    family's size is not written as a number; the copy run is kept beside
#    the log, <log>.source.glp, with the size given, and none for a refusal;
# 8. the drawn graph, run.sh's <log>.graph: in every run of every family the
#    friendships built are the friendships drawn, and the befriends proposed
#    are the drawn graph's, each by the agent the census drew proposing it;
#    none for a census that draws no one;
# and in every run a step is proposed again only after a refusal of it.
#
# Prints one line per check and "=== P passed, F failed ==="; exits non-zero
# if any fails.  Takes about a minute, the runs side by side.
set -u
HERE="$(cd "$(dirname "$0")" && pwd)"
GLP_DIR="$(cd "$HERE/../../.." && pwd)"
SGLP="$GLP_DIR/programs/sglp"
PLAT="$GLP_DIR/cascade/Friendship"
PASS=0
FAIL=0
check() {
    if [ "$2" -eq 0 ]; then echo "  PASS  $1"; PASS=$((PASS + 1)); else echo "  FAIL  $1"; FAIL=$((FAIL + 1)); fi
}
WORK=$(mktemp -d)
trap 'rm -rf "$WORK"' EXIT

# The sources, one for each census, by the run declaration's census.
for c in grid kleinberg ws ba out; do
    sed "s/run(build_ws,/run(build_$c,/" "$HERE/build_sglp.glp" > "$WORK/build_$c.glp"
done
sed 's/uses(graphs)/uses(nosuch)/' "$HERE/build_sglp.glp" > "$WORK/nosuch.glp"
sed "s/ agent,/ 'uses(nosuch)',/g" "$HERE/build_sglp.glp" > "$WORK/quoted.glp"
sed "s/^\( *\)uses(graphs),/\1uses(graphs), type('Unused', [uses(nosuch)]),/" "$HERE/build_sglp.glp" > "$WORK/inner.glp"
sed 's/graph_out(16, 3,/graph_out(16, 2,/' "$WORK/build_out.glp" > "$WORK/build_d2.glp"
sed 's/graph_ws(16, 4, 0.2,/graph_ws(16, 4, 1.5,/' "$WORK/build_ws.glp" > "$WORK/build_b15.glp"
sed "s/graph_ws(16,/graph_ws(var('N?'),/" "$HERE/build_sglp.glp" > "$WORK/build_var.glp"

# 1. The include.
mkdir -p "$WORK/out_ws" "$WORK/out_no" "$WORK/out_qu" "$WORK/out_in"
bash "$SGLP/transform.sh" --interface "$PLAT/interface.glp" --source "$WORK/build_ws.glp" --out "$WORK/out_ws" > "$WORK/tr_ws.txt" 2>&1 &&
    [ -s "$WORK/out_ws/profiles.glp" ] && grep -q '^graph_ws(' "$WORK/out_ws/profiles.glp"
check "a source naming the library by uses(graphs) transforms, the library's procedures among the profiles" $?
bash "$SGLP/transform.sh" --interface "$PLAT/interface.glp" --source "$WORK/nosuch.glp" --out "$WORK/out_no" > "$WORK/tr_no.txt" 2>&1
[ $? -eq 1 ] && grep -q '^fault profiles: %% not transformed: no library for the item(uses(nosuch))$' "$WORK/tr_no.txt" &&
    grep -q '^fault population: %% not transformed: no library for the item(uses(nosuch))$' "$WORK/tr_no.txt"
check "a source whose item uses(nosuch) names no library is a fault of the transformation, the item named" $?
bash "$SGLP/transform.sh" --interface "$PLAT/interface.glp" --source "$WORK/quoted.glp" --out "$WORK/out_qu" > "$WORK/tr_qu.txt" 2>&1 &&
    grep -q '^graph_ws(' "$WORK/out_qu/profiles.glp" && grep -q "'uses(nosuch)'" "$WORK/out_qu/population.glp"
check "a term uses(nosuch) inside a quoted atom, no item of the source's list, is left as it is, and the source transforms" $?
bash "$SGLP/transform.sh" --interface "$PLAT/interface.glp" --source "$WORK/inner.glp" --out "$WORK/out_in" > "$WORK/tr_in.txt" 2>&1 &&
    grep -q '^graph_ws(' "$WORK/out_in/profiles.glp" && grep -q '^Unused ::= uses(nosuch)\.$' "$WORK/out_in/profiles.glp"
check "a term uses(nosuch) inside an item, type('Unused', [uses(nosuch)]), no item of the source's list, is left as it is, and the source transforms" $?

# The runs, side by side.
run() {  # run <census> <seed> <name> [<agents>]
    bash "$HERE/run.sh" "$PLAT" "$WORK/build_$1.glp" '3 days' "$2" "$WORK/$3.log" ${4:+"$4"} > "$WORK/$3.out" 2>&1
    echo $? > "$WORK/$3.st"
}
run grid 1 grid & run kleinberg 1 kl & run ws 1 ws1 & run ws 1 ws1b & run ws 2 ws2 & run ba 1 ba &
run out 1 ex1 & run out 2 ex2 & run d2 1 d2 & run b15 1 b15 &
run ws 1 ws24 24 & run grid 1 g3x5 3x5 & run grid 1 g9 9 &
run grid 1 g10 10 & run ws 1 bad abc & run var 1 var 20 &
wait
ok() { [ "$(cat "$WORK/$1.st")" = 0 ] && grep -q '^friendships [0-9]*, shown by one side alone 0$' "$WORK/$1.out"; }
count() { sed -n 's/^friendships \([0-9]*\),.*/\1/p' "$WORK/$1.out"; }
edges() { awk -v edges=1 -f "$HERE/friendships.awk" "$WORK/$1.log" | grep '^friend ' | sort; }
again() { awk '/^proposals/ { exit !($5 == $8 ",") }' FS='[ ]+' "$WORK/$1.out"; }

# 2. The grid.
awk 'BEGIN { for (i = 1; i <= 16; i++) { if (i % 4) print "friend", i, i + 1; if (i + 4 <= 16) print "friend", i, i + 4 } }' | sort > "$WORK/grid.want"
ok grid && edges grid | cmp -s - "$WORK/grid.want" && grep -q '^proposals 64, proposed again 0, own refused 0$' "$WORK/grid.out"
check "the 4 x 4 grid: its 24 friendships built, each shown by both sides, 64 steps each proposed once" $?

# 3. Kleinberg's grid.
edges kl > "$WORK/kl.have"
ok kl && [ -z "$(comm -23 "$WORK/grid.want" "$WORK/kl.have")" ] && [ "$(count kl)" -gt 24 ] && [ "$(count kl)" -le 40 ]
check "Kleinberg's 4 x 4 grid: every friendship of the grid and at most 16 long-range ones ($(count kl))" $?

# 4. Watts-Strogatz.
ok ws1 && [ "$(count ws1)" = 32 ] && ok ws2 && [ "$(count ws2)" = 32 ]
check "Watts-Strogatz, K = 4: 32 friendships, as many as the ring's, for seeds 1 and 2" $?
cmp -s "$WORK/ws1.log" "$WORK/ws1b.log" && ! cmp -s <(edges ws1) <(edges ws2) && ! cmp -s <(edges ws1) <(awk 'BEGIN { for (i = 1; i <= 16; i++) for (j = 1; j <= 2; j++) { k = (i - 1 + j) % 16 + 1; print "friend", (i < k ? i : k), (i < k ? k : i) } }' | sort)
check "Watts-Strogatz: seed 1 again gives the same log, seed 2 another graph, and neither is the ring" $?

# 5. Barabasi-Albert.
ok ba && [ "$(count ba)" = 28 ]
check "Barabasi-Albert, M = 2: 28 friendships, M for each agent after the first 3, and the star's 2" $?

# 6. The random out-graph.
lo() { sed -n 's/^friends per agent \([0-9]*\) to .*/\1/p' "$WORK/$1.out"; }
components() { edges "$1" | awk 'function f(x) { while (par[x] != x) x = par[x]; return x }
    { for (i = 2; i <= 3; i++) if (!($i in par)) par[$i] = $i; a = f($2); b = f($3); if (a != b) par[a] = b }
    END { c = 0; m = 0; for (x in par) { m++; if (f(x) == x) c++ } print (m == 16 ? c : 0) }'; }
chosen() { awk -F'\t' '$3 ~ /^Request/ && $4 ~ /befriend/ && !(($2, $4) in s) { s[$2, $4]; n[$2]++ } END { m = 0; for (a in n) if (n[a] > m) m = n[a]; print m }' "$WORK/$1.log"; }
r=0
for x in ex1 ex2; do
    ok "$x" && [ "$(count "$x")" -ge 24 ] && [ "$(count "$x")" -le 48 ] && [ "$(lo "$x")" -ge 3 ] &&
        [ "$(components "$x")" = 1 ] && [ "$(chosen "$x")" -le 3 ] || r=1
done
check "the random out-graph, D = 3: 24 to 48 friendships ($(count ex1), $(count ex2)), each agent at least 3 friends, connected, each proposing to at most the 3 it chose, seeds 1 and 2" $r
! cmp -s <(edges ex1) <(edges ex2) && [ "$(cat "$WORK/d2.st")" != 0 ] && grep -q '^draw none' "$WORK/d2.out"
check "the random out-graph: seed 2 another graph; D = 2 refused, the census drawing no one" $?

# 6a. Who proposes, and the bounds of B.
[ "$(chosen grid)" -le 2 ] && [ "$(chosen kl)" -le 3 ] && [ "$(chosen ws1)" -le 2 ] && [ "$(chosen ws2)" -le 2 ] && [ "$(chosen ba)" -le 2 ]
check "who proposes: no agent proposes to more than 2 in the grid ($(chosen grid)), 3 in Kleinberg's ($(chosen kl)), 2 in Watts-Strogatz ($(chosen ws1), $(chosen ws2)) and 2 in Barabasi-Albert ($(chosen ba))" $?
[ "$(cat "$WORK/b15.st")" != 0 ] && grep -q '^draw none' "$WORK/b15.out"
check "Watts-Strogatz with B = 1.5 refused, the census drawing no one" $?

# 7. The number of agents.
awk 'BEGIN { for (i = 1; i <= 15; i++) { if (i % 5) print "friend", i, i + 1; if (i + 5 <= 15) print "friend", i, i + 5 } }' | sort > "$WORK/g3x5.want"
ok ws24 && grep -q '^agents 24$' "$WORK/ws24.out" && [ "$(count ws24)" = 48 ] &&
    ok g3x5 && grep -q '^agents 15$' "$WORK/g3x5.out" && edges g3x5 | cmp -s - "$WORK/g3x5.want" &&
    ok g9 && grep -q '^agents 9$' "$WORK/g9.out" && [ "$(count g9)" = 12 ]
check "the number of agents: Watts-Strogatz at 24, 48 friendships; the grid at 3x5, the 3 x 5 grid's 22; at 9, the 3 x 3 grid's 12" $?
grep -q 'run(build_ws,' "$WORK/ws24.log.source.glp" && grep -q 'graph_ws(24,' "$WORK/ws24.log.source.glp" &&
    grep -q 'graph_grid(3, 5,' "$WORK/g3x5.log.source.glp" && grep -q 'graph_grid(3, 3,' "$WORK/g9.log.source.glp" &&
    [ ! -f "$WORK/ws1.log.source.glp" ] && [ ! -f "$WORK/g10.log.source.glp" ] && [ ! -f "$WORK/var.log.source.glp" ]
check "the copy run at a number of agents is kept beside the log, <log>.source.glp, its size given; none without <agents> or for a refusal" $?
[ "$(cat "$WORK/g10.st")" = 2 ] && grep -q 'no square: give RxC' "$WORK/g10.out" &&
    [ "$(cat "$WORK/bad.st")" = 2 ] && grep -q '<agents> is a number of agents N or rows and columns RxC' "$WORK/bad.out" &&
    [ "$(cat "$WORK/var.st")" = 2 ] && grep -q 'calls no family with its size written as a number' "$WORK/var.out" &&
    [ ! -f "$WORK/g10.log" ] && [ ! -f "$WORK/bad.log" ] && [ ! -f "$WORK/var.log" ]
check "the number of agents refused before any run: a grid at 10, no square; abc; a census whose size is not a number" $?

# 8. The drawn graph: the friendships built, each a pair a < b, against the
# drawn graph's, ordered so; the befriends proposed, the proposer's number and
# the number of the key it proposed to (a key p<I> being agent I's), against
# the drawn graph's lines as they are.
drawn() { awk '{ print "friend", ($2 < $3 ? $2 : $3), ($2 < $3 ? $3 : $2) }' "$WORK/$1.log.graph" | sort; }
proposed() { awk -F'\t' '$3 ~ /^Request/ && $4 ~ /^propose\(befriend\(/ { t = $4; sub(/^propose\(befriend\(/, "", t); sub(/\).*/, "", t)
    gsub(/[" ]/, "", t); split(t, k, ","); print "friend", $2 + 0, substr(k[2], 2) + 0 }' "$WORK/$1.log" | sort -u; }
r=0; nd=""
for x in grid kl ws1 ws2 ba ex1 ex2 ws24 g3x5 g9; do
    [ -s "$WORK/$x.log.graph" ] && cmp -s <(drawn "$x") <(edges "$x") && cmp -s <(sort "$WORK/$x.log.graph") <(proposed "$x") &&
        grep -q "^drawn $(count "$x") friendships, .*: built as drawn$" "$WORK/$x.out" || r=1
    nd="$nd $(wc -l < "$WORK/$x.log.graph" 2>/dev/null | tr -d ' ')"
done
[ ! -f "$WORK/d2.log.graph" ] && [ ! -f "$WORK/b15.log.graph" ] || r=1
check "the drawn graph, <log>.graph: in each of the 10 runs the friendships built are those drawn ($nd ) and each was proposed by the agent drawn proposing it; none where the census draws no one" $r

# In every run a step is proposed again only after a refusal.
r=0; for x in grid kl ws1 ws2 ba ex1 ex2 ws24 g3x5 g9; do again "$x" || r=1; done
check "in every run a step is proposed again only after a refusal of it" $r

for x in grid kl ws1 ws2 ba ex1 ex2 ws24 g3x5 g9; do echo "        $x: $(grep -E '^(friendships|built at|proposals)' "$WORK/$x.out" | paste -sd ';' -)"; done
echo "=== $PASS passed, $FAIL failed ==="
[ "$FAIL" -eq 0 ]
