#!/bin/sh
# reads.sh MODULE ... --- what the text of each procedure of these modules of ../algorithms has, and of those that they import, on one line, each code(M, P, Ps, Qs, Cs, A): the procedure P of the module M reads the atoms of the predicates Ps by atoms # rows, and calls the procedures Qs, each one(N, Q).
# A is yes if it reads the atoms of a predicate that a variable has, and Cs are then its constants.  algorithms.glp.txt finds from this which atoms each algorithm reads.
A=$(cd "$(dirname "$0")/../algorithms" && pwd)
MS=" "
while [ $# -gt 0 ]; do
  m=$1; shift; case "$MS" in *" $m "*) continue ;; esac
  if [ -f "$A/$m.glp" ]; then MS="$MS$m "; set -- "$@" $(sed -n 's/^imported procedure \([a-z_0-9]*\)#.*/\1/p' "$A/$m.glp" | sort -u); fi
done
for m in $MS; do sed 's/^%%.*//' "$A/$m.glp" | awk -v m="$m" '
  function add(l, x) { return index("," l ",", "," x ",") ? l : (l == "" ? x : l "," x) }
  function clause(t,   p, u, w, q, n) {
    if (t !~ /^[a-z][A-Za-z0-9_]*\(/) return
    p = substr(t, 1, index(t, "(") - 1); if (!(p in seen)) { seen[p] = 1; order[++k] = p; any[p] = "no" }
    u = substr(t, index(t, "("))
    while (match(u, /[A-Za-z_][A-Za-z0-9_]*( # [a-z][A-Za-z0-9_]*)?\(?/)) {
      w = substr(u, RSTART, RLENGTH); u = substr(u, RSTART + RLENGTH)
      if (w == "atoms # rows(") {
        match(u, /^[A-Za-z_0-9]*/); q = substr(u, 1, RLENGTH); if (q ~ /^[a-z]/) reads[p] = add(reads[p], "\047" q "\047"); else any[p] = "yes"
      } else if (w ~ / # .*\($/) { n = index(w, " # "); calls[p] = add(calls[p], "one(\047" substr(w, 1, n - 1) "\047,\047" substr(w, n + 3, length(w) - n - 3) "\047)")
      } else if (w ~ /^[a-z].*\($/) own[p] = add(own[p], substr(w, 1, length(w) - 1))
      else if (w ~ /^[a-z]/ && w !~ / / && w !~ /^(true|otherwise|yes|no|unbound)$/) cons[p] = add(cons[p], "\047" w "\047")
    }
  }
  /^(exported |imported )?procedure|::=/ { next }
  /^[a-z]/ { clause(t); t = "" }
  { t = t " " $0; sub(/^ /, "", t) }
  END { clause(t); for (i = 1; i <= k; i++) { p = order[i]; n = split(own[p], c, ","); for (j = 1; j <= n; j++) if (c[j] in seen && c[j] != p) calls[p] = add(calls[p], "one(\047" m "\047,\047" c[j] "\047)"); printf "code(\047%s\047,\047%s\047,[%s],[%s],[%s],%s)\n", m, p, reads[p], calls[p], cons[p], any[p] } }'
done | paste -sd, -
