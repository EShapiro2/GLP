#!/bin/bash
# The packages of the GCE contracts.  For the contracts whose functions logic
# packages give, prints, beside each
# contract's NAME.txt, what its functions need from its logic package:
#   NAME-functions.glp           the GLP procedures that call the package, by name and hash
#   NAME.packages.json           the program's package map: core, name, version, hash
#   store/packages/<hash>.gpkg   the package the map pins
# from packages/examples/<package> (its module built into test/fixtures/packages/
# by tool/build_examples.sh).  With --check, prints into a scratch directory and
# fails if what is committed differs.
set -e
cd "$(dirname "$0")/.."
DART=${DART:-dart}
status=0
# package  owner directory           contract file
while read -r PKG OWNER NAME; do
  OWNER=../programs/$OWNER
  OUT=$OWNER
  [ "${1:-}" = "--check" ] && OUT=$(mktemp -d)
  mkdir -p "$OUT/store"
  P=$(mktemp -d)
  $DART run bin/gpm.dart pack "test/fixtures/packages/$PKG.json" "test/fixtures/packages/$PKG.wasm" "$P/$PKG.gpkg" > /dev/null
  $DART run bin/gpm.dart add "$OUT/store" "$P/$PKG.gpkg" > /dev/null
  echo "[{\"name\": \"$PKG\", \"min\": \"1.0.0\"}]" > "$P/requires.json"
  $DART run bin/gpm.dart map "$OUT/store" "$P/requires.json" > "$OUT/$NAME.packages.json"
  $DART run bin/gpm.dart functions "$P/$PKG.gpkg" "$OUT/$NAME-functions.glp"
  if [ "${1:-}" = "--check" ]; then
    for f in "$NAME-functions.glp" "$NAME.packages.json"; do
      cmp -s "$OUT/$f" "$OWNER/$f" || { echo "differs: $OWNER/$f"; status=1; }
    done
    for f in "$OUT"/store/packages/*.gpkg; do
      cmp -s "$f" "$OWNER/store/packages/$(basename "$f")" || { echo "differs: $OWNER/store/packages/$(basename "$f")"; status=1; }
    done
  fi
done <<'ROWS'
tictactoe gce/tictactoe Tic-Tac-Toe
chess gce/chess Chess
ROWS
# The UI packages the UI styles name (programs/gce/ui/*.style: "Board IS DRAWN BY
# chess-board"), in the store beside them, programs/gce/ui/store, which the UI
# style's checker reads (tools/ui_packages.js) and the app's bundle carries; and the
# layouts: standard-ui and grid-ui, the standard UI package in another layout; the colours are the UI style's.
UI=../programs/gce/ui
OUT=$UI
[ "${1:-}" = "--check" ] && OUT=$(mktemp -d)
mkdir -p "$OUT/store/packages"
# The store holds these packages and no other: a package built again replaces its earlier build.
[ "${1:-}" = "--check" ] || rm -f "$OUT"/store/packages/*.gpkg
for PKG in chess-board tictactoe-board tens standard-ui grid-ui; do
  P=$(mktemp -d)
  $DART run bin/gpm.dart pack "test/fixtures/packages/$PKG.json" "test/fixtures/packages/$PKG.wasm" "$P/$PKG.gpkg" > /dev/null
  $DART run bin/gpm.dart add "$OUT/store" "$P/$PKG.gpkg" > /dev/null
done
if [ "${1:-}" = "--check" ]; then
  for f in "$OUT"/store/packages/*.gpkg; do
    cmp -s "$f" "$UI/store/packages/$(basename "$f")" || { echo "differs: $UI/store/packages/$(basename "$f")"; status=1; }
  done
  n=$(ls "$UI"/store/packages/*.gpkg | wc -l | tr -d ' ')
  [ "$n" = 5 ] || { echo "differs: $UI/store holds $n packages, not 5"; status=1; }
fi
exit $status
