#!/bin/sh
# test.sh [NAME ...] --- tests the modules of this directory, or those that are named: each goal of NAME.test.txt, a line "goal(..., V). %% value", gives the value.
# It copies the directory, with a self.glp that has for each exported procedure p of a module M a procedure M__p that calls it, so that a goal of a module may be asked.  Exit 1 if a goal fails.
D=$(cd "$(dirname "$0")" && pwd); R=$(cd "$D/../../../.." && pwd)
W=$(mktemp -d "$D/../tmp.XXXXXX"); trap 'rm -r "$W"' EXIT; mkdir "$W/m"; cp "$D"/*.glp "$W/m/"
[ $# -gt 0 ] || set -- $(cd "$D" && ls *.test.txt | sed 's/\.test\.txt$//')
for f in "$D"/*.glp; do
  m=$(basename "$f" .glp); [ "$m" = self ] || sed -n 's/^exported procedure \([a-z][A-Za-z0-9_]*(.*)\)\..*/\1/p' "$f" | awk -v m="$m" '{
    p = substr($0, 1, index($0, "(") - 1); t = substr($0, index($0, "(") + 1); sub(/\)$/, "", t); k = split(t, a, /, */); h = b = ""
    for (i = 1; i <= k; i++) { c = i < k ? ", " : ""; if (a[i] ~ /\?$/) { h = h "X" i c; b = b "X" i "?" c } else { h = h "X" i "?" c; b = b "X" i c } }
    print "imported procedure " m "#" $0 "."; print "exported procedure " m "__" $0 "."; print m "__" p "(" h ") :- " m " # " p "(" b ")." }'
done >> "$W/m/self.glp"
{ echo ":limit 100000000"; echo "../${W#"$R/"}/m/"
  for n; do sed -n "s/^\([a-z].*)\.\) %% .*/${n}__\1/p" "$D/$n.test.txt"; done; echo ':quit'; } | (cd "$R/glp_runtime" && ${REPL_RUN:-bin/glpc}) > "$W/out" 2>&1
grep -q 'Loaded program' "$W/out" || { cat "$W/out"; exit 1; }
sed 's/^GLP> //' "$W/out" | grep '^[A-Z][A-Za-z0-9_]* = \|failed$\|suspended' > "$W/got"
for n; do sed -n "s/^[a-z].*[(, ]\([A-Z][A-Za-z0-9_]*\))\. %% \(.*\)/$n:\1 = \2/p" "$D/$n.test.txt"; done > "$W/want"
paste -d '|' "$W/got" "$W/want" | awk -F '|' '{ split($2, a, ":"); w = substr($2, length(a[1]) + 2); n++; if ($1 != w) { bad++; print "FAIL " a[1] ": " w ", not " $1 } }
  END { print n - bad " of " n " goals"; exit (bad > 0 || n == 0) }'
