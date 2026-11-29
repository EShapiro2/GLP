#!/bin/bash
# derive-controls.sh --- the controls of Grassroots-Audit Finding 18 (#95) on calculus/tools/derive.py, from the repository root.
#
# Copies Knowledge and Library from calculus/contracts into a temporary directory four times: unchanged; with the
# conclusion shelf(Alice,Tome) dropped from Library's Return; with a vote "Vote of Alice for Lend" added whose
# conclusion no act of Library has; with Knowledge's Introduce dropped from Library.  It runs derive.py --root on each
# and prints one line for each: "base derived", "noshelf not derived", "vote not derived", "nointroduce not derived",
# or the same with "WRONG" where derive.py prints otherwise.  Then derive.py on all of calculus/contracts, "baseline N
# of N derived" or "baseline WRONG".  POSIX tools only, so that it runs on macOS and Linux.
cd "$(dirname "$0")/../.." || exit 1
T=$(mktemp -d "${TMPDIR:-/tmp}/derive-controls.XXXXXX") || exit 1
trap 'rm -rf "$T"' EXIT
for v in base noshelf vote nointroduce; do
    mkdir -p "$T/$v"
    cp -R calculus/contracts/Knowledge calculus/contracts/Library "$T/$v/"
done
f="$T/noshelf/Library/full-schemas.txt"
sed 's/^\(Library:3 ■ Return: ~borrowed(Bob,Tome,Alice,Day)\), shelf(Alice,Tome) </\1 </' "$f" > "$f.t" && mv "$f.t" "$f"
f="$T/vote/Library/full-schemas.txt"
echo 'Library:2 ■ Vote of Alice for Lend: unrelated(Alice,Tome) <- knows(Alice,Bob) guarded by Alice.' >> "$f"
f="$T/nointroduce/Library/full-schemas.txt"
grep -v ' Introduce: ' "$f" > "$f.t" && mv "$f.t" "$f"
for v in base noshelf vote nointroduce; do
    out=$(python3 -I calculus/tools/derive.py --root "$T/$v" 2>&1)
    if [ "$v" = base ]; then
        echo "$out" | grep -q '^Library: derived$' && echo "base derived" || echo "base WRONG"
    else
        echo "$out" | grep -q '^not derived: Library, ' && echo "$v not derived" || echo "$v WRONG"
    fi
done
out=$(python3 -I calculus/tools/derive.py --root calculus/contracts 2>&1 | tail -1)
n=$(echo "$out" | sed -n 's/^\([0-9][0-9]*\) contracts, \([0-9][0-9]*\) derived$/\1 \2/p')
set -- $n
if [ -n "$1" ] && [ "$1" = "$2" ]; then echo "baseline $1 of $2 derived"; else echo "baseline WRONG: $out"; fi
