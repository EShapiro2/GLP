#!/bin/sh
# pragmas_test.sh --- the reader of the pragmas on the contracts of programs/tests/vglp/cvgi.  For each NAME.pragmas there it prints of NAME.term what that file has.
# NAME.faults has a line for each planted fault: a script of sed that plants it in NAME.term, a sign |, and what the reader is to print of it after "%% Wrong: ".  A line for each, and exit 1 if one is not so.  Four run at the same time.
D=$(cd "$(dirname "$0")" && pwd); R=$(cd "$D/../../../.." && pwd); C="$R/programs/tests/vglp/cvgi"
W=$(mktemp -d "$D/../tmp.XXXXXX"); trap 'rm -r "$W"' EXIT
reads() {
  if sh "$D/pragmas.sh" "$C/$1.term" 2>&1 | diff "$C/$1.pragmas" - > "$W/$1.diff"; then echo "ok $1"; else echo "FAIL $1"; cat "$W/$1.diff"; fi
}
finds() {
  sed "$3" "$C/$1.term" > "$W/$1.$2.term"
  sh "$D/pragmas.sh" "$W/$1.$2.term" > "$W/$1.$2.out" 2>&1
  if grep -qxF "%% Wrong: $4" "$W/$1.$2.out"; then echo "ok $4"; else echo "FAIL not found: $4"; grep '^%% Wrong' "$W/$1.$2.out"; fi
}
k=0
turn() { k=$((k + 1)); [ $((k % 4)) -ne 0 ] || wait; }
for f in "$C"/*.pragmas; do n=$(basename "$f" .pragmas); reads "$n" > "$W/$k.all" & turn; done
for f in "$C"/*.faults; do n=$(basename "$f" .faults)
  while IFS='|' read -r e w; do finds "$n" "$k" "$e" "$w" > "$W/$k.all" & turn; done < "$f"
done
wait
cat "$W"/*.all; ! grep -q '^FAIL' "$W"/*.all
