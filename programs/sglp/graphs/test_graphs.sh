#!/bin/bash
# Tests of programs/sglp/graphs (programs/sglp/graphs/README.md), each run of
# build_sglp.glp over the canonical platform of the cascade's record
# Friendship, 16 agents, three simulated days:
#
# 1. the include: build_sglp.glp, which names the library by uses(graphs),
#    transforms; a source naming a library there is not is refused, the
#    library named;
# 2. the grid, 4 x 4: its 24 friendships are the grid's, each shown by both
#    sides, and each step is proposed once;
# 3. Kleinberg's grid, 4 x 4, a long-range contact each, X = 2: every friendship
#    of the grid and at most 16 more, the long-range ones;
# 4. Watts-Strogatz, K = 4, B = 0.2: 32 friendships, as many as the ring's; seed
#    1 again gives the same log, and seed 2 another graph;
# 5. Barabasi-Albert, M = 2: 28 friendships, M for each agent after the first
#    M + 1;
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
for c in grid kleinberg ws ba; do
    sed "s/run(build_ws,/run(build_$c,/" "$HERE/build_sglp.glp" > "$WORK/build_$c.glp"
done
sed 's/uses(graphs)/uses(nosuch)/' "$HERE/build_sglp.glp" > "$WORK/nosuch.glp"

# 1. The include.
mkdir -p "$WORK/out_ws" "$WORK/out_no"
bash "$SGLP/transform.sh" --interface "$PLAT/interface.glp" --source "$WORK/build_ws.glp" --out "$WORK/out_ws" > "$WORK/tr_ws.txt" 2>&1 &&
    [ -s "$WORK/out_ws/profiles.glp" ] && grep -q '^graph_ws(' "$WORK/out_ws/profiles.glp"
check "a source naming the library by uses(graphs) transforms, the library's procedures among the profiles" $?
bash "$SGLP/transform.sh" --interface "$PLAT/interface.glp" --source "$WORK/nosuch.glp" --out "$WORK/out_no" > "$WORK/tr_no.txt" 2>&1
[ $? -eq 2 ] && grep -q 'uses(nosuch): no library .*programs/sglp/nosuch/library.glp' "$WORK/tr_no.txt"
check "a source naming a library there is not, uses(nosuch), is refused, the library named" $?

# The runs, side by side.
run() {  # run <census> <seed> <name>
    bash "$HERE/run.sh" "$PLAT" "$WORK/build_$1.glp" '3 days' "$2" "$WORK/$3.log" > "$WORK/$3.out" 2>&1
    echo $? > "$WORK/$3.st"
}
run grid 1 grid & run kleinberg 1 kl & run ws 1 ws1 & run ws 1 ws1b & run ws 2 ws2 & run ba 1 ba &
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

# In every run a step is proposed again only after a refusal.
r=0; for x in grid kl ws1 ws2 ba; do again "$x" || r=1; done
check "in every run a step is proposed again only after a refusal of it" $r

for x in grid kl ws1 ws2 ba; do echo "        $x: $(grep -E '^(friendships|built at|proposals)' "$WORK/$x.out" | paste -sd ';' -)"; done
echo "=== $PASS passed, $FAIL failed ==="
[ "$FAIL" -eq 0 ]
