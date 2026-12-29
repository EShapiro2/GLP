#!/usr/bin/env bash
# Print the committed UI descriptions (App, Friendship, Groups, Chess .ui.json) again from the current contracts.
#
#     bash programs/gce/ui/tools/reprint.sh           write each NAME.ui.json
#     bash programs/gce/ui/tools/reprint.sh --check   write nothing; print "NAME same" or "NAME differs" for each
#
# A scratch copy of calculus/ is made as calculus/tools/SAS-WRITING.txt says (gr/ from each contract's
# logic-pragmas.txt, rev/ from its contract.txt, then gcsas.py and toglp.py), build.py reads the contract from
# it, and uic.js compiles NAME.ui and NAME.style with cascade/NAME/platform.vglp.  Needs Python 3 and Node.
set -u
GLP="$(cd "$(dirname "$0")/../../../.." && pwd)"
UI="$GLP/programs/gce/ui"
CHECK=0; [ "${1:-}" = "--check" ] && CHECK=1
command -v node >/dev/null || { echo "reprint.sh: node not found"; exit 2; }
TMP=$(mktemp -d); trap 'rm -rf "$TMP"' EXIT
cp -r "$GLP/calculus" "$TMP/calc"; mkdir -p "$TMP/calc/gr" "$TMP/calc/rev" "$TMP/out"
for d in "$TMP"/calc/contracts/*/; do
  n=$(basename "$d")
  [ -f "$d/logic-pragmas.txt" ] && cp "$d/logic-pragmas.txt" "$TMP/calc/gr/$n.txt"
  [ -f "$d/contract.txt" ] && cp "$d/contract.txt" "$TMP/calc/rev/$n.txt"
done
# GCE's own contracts are read from their files under programs/gce (NAME.txt: the contract, then its Logic pragmas,
# then its Interface pragmas), which the app's platforms were printed from, not from the Calculus's copies.
for f in "$GLP"/programs/gce/*/*.txt; do
  n=$(basename "$f" .txt)
  grep -q '^% Owner: GCE' "$f" && grep -qx 'Logic pragmas' "$f" || continue
  awk '!/^%/ && /^Logic pragmas$/ {exit} !/^%/' "$f" > "$TMP/calc/rev/$n.txt"
  { echo "$n"; awk 'f && /^Interface pragmas$/ {exit} f {print} /^Logic pragmas$/ {f=1}' "$f"; } > "$TMP/calc/gr/$n.txt"
  grep -q "| $n |" "$TMP/calc/NAMES.txt" || echo "GCE | $n | $n | $(echo "$n" | tr 'A-Z' 'a-z') | $(echo "$n" | tr 'A-Z' 'a-z')" >> "$TMP/calc/NAMES.txt"
done
rc=0
for n in App Friendship Groups Chess; do
  # the schemas of the contract and of each of its supercontracts, whose acts the app has too
  ( cd "$TMP/calc" && { python3 "$UI/tools/build.py" --supercontracts "$TMP/calc" "$n"; echo "$n"; } | while read -r c; do
      [ -n "$c" ] && python3 tools/gcsas.py "$c" && python3 tools/toglp.py "$c"; done ) >/dev/null 2>&1
  if ! python3 "$UI/tools/build.py" "$TMP/calc" "$n" "$TMP/out/$n.json" "$GLP" >/dev/null 2>"$TMP/out/$n.err" \
     || ! ( cd "$GLP" && node "$UI/tools/uic.js" "$TMP/out/$n.json" "$UI/$n.ui" "cascade/$n/platform.vglp" \
            --style "$UI/$n.style" > "$TMP/out/$n.ui.json" 2>>"$TMP/out/$n.err" ); then
    echo "$n not printed: $(head -c 300 "$TMP/out/$n.err")"; rc=1; continue
  fi
  sed -n "s/^warning: /$n, warning: /p" "$TMP/out/$n.err"
  if [ $CHECK -eq 1 ]; then
    if cmp -s "$TMP/out/$n.ui.json" "$UI/$n.ui.json"; then echo "$n same"; else echo "$n differs"; rc=1; fi
  else
    cp "$TMP/out/$n.ui.json" "$UI/$n.ui.json"; echo "$n written"
  fi
done
exit $rc
