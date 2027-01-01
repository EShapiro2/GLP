#!/bin/bash
# The package architecture end to end, on one machine:
#  1. a developer packs and signs three packages (sinsq and vectors, type
#     packages in WebAssembly; chess, a logic package in GLP) and a view
#     (chess-board, WebAssembly);
#  2. a person's device receives them into its store;
#  3. a program requiring sinsq, vectors and chess is mapped: names,
#     versions and hashes, and the package map's hash;
#  4. the host calls sin(x^2) and the vectors' functions, pinned by the package map;
#  5. the person's view draws the first chess position and two taps pick
#     e2-e4; GLP's chess package computes the position after it and confirms
#     the move legal.
# Run from packages/; needs dart (and bin/glpc in ../glp_runtime for step 5).
set -e
cd "$(dirname "$0")/.."
DART=${DART:-dart}
W=$(mktemp -d)
gpm() { $DART run bin/gpm.dart "$@"; }
echo "== 1. pack and sign"
gpm keygen "$W/dev.seed"
for p in sinsq vectors chess-board; do
  gpm pack test/fixtures/packages/$p.json test/fixtures/packages/$p.wasm "$W/$p.gpkg" > "$W/$p.hash"
  gpm sign "$W/$p.gpkg" "$W/dev.seed" > "$W/$p.release.json"
  echo "$p $(cat "$W/$p.hash")"
done
gpm pack examples/chess/manifest.json ../programs/gce/chess/Chess-functions.glp "$W/chess.gpkg" > "$W/chess.hash"
gpm sign "$W/chess.gpkg" "$W/dev.seed" > "$W/chess.release.json"
echo "chess $(cat "$W/chess.hash")"
echo "== 2. receive into the store"
for p in sinsq vectors chess chess-board; do
  gpm add "$W/store" "$W/$p.gpkg" "$W/$p.release.json" > /dev/null
done
gpm verify "$W/chess-board.gpkg" "$W/chess-board.release.json"
echo "== 3. the package map of the program"
cat > "$W/requires.json" <<'J'
[{"name": "sinsq", "min": "1.0.0"}, {"name": "vectors", "min": "1.0.0"}, {"name": "chess", "min": "1.0.0"}]
J
gpm map "$W/store" "$W/requires.json" > "$W/map.json"
cat "$W/map.json"; echo
echo "== 4. call"
echo "sinsq(1.5) = $(gpm call "$W/store" "$W/map.json" sinsq sinsq 1.5 2>/dev/null)"
echo "norm(3,4) = $(gpm call "$W/store" "$W/map.json" vectors norm 3,4 2>/dev/null)"
echo "add(1,2 ; 10,20) = $(gpm call "$W/store" "$W/map.json" vectors add 1,2 10,20 2>/dev/null)"
echo "== 5. view and GLP"
FIRST='pos([14, 12, 13, 15, 16, 13, 12, 14, 11, 11, 11, 11, 11, 11, 11, 11, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 21, 21, 21, 21, 21, 21, 21, 21, 24, 22, 23, 25, 26, 23, 22, 24], 1, cas(1, 1, 1, 1), -1, 0, [], 0)'
gpm draw "$W/chess-board.gpkg" "$FIRST" "" 400 400 "$W/board.svg"
T1=$(gpm tap "$W/chess-board.gpkg" "$FIRST" "" 400 400 225 325)
T2=$(gpm tap "$W/chess-board.gpkg" "$FIRST" "${T1#sel:}" 400 400 225 225)
echo "tap e2: $T1; tap e4: $T2"
MOVE=${T2#pick:}
if [ -x ../glp_runtime/bin/glpc ]; then
  (cd ../glp_runtime && printf ":limit 50000000\nload ../programs/gce/chess/Chess-functions.glp\nfirst_s(B), after_s('%s', B?, C), follows_s(C?, B?, V).\n:quit\n" "$MOVE" \
    | bin/glpc 2>&1 | grep -E '^(GLP> )?(C|V) =')
fi
echo "board drawn: $W/board.svg"
