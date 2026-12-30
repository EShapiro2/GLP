#!/bin/sh
# exports.sh --- the procedures that each module of ../algorithms exports, on one line, each export(M, P, K): the procedure P of the module M has K arguments.
A=$(cd "$(dirname "$0")/../algorithms" && pwd)
for f in "$A"/*.glp; do m=$(basename "$f" .glp)
  sed -n 's/^exported procedure \([a-z][A-Za-z0-9_]*\)(\(.*\))\..*/\1 \2/p' "$f" | awk -v m="$m" '{ p = $1; print "export(\047" m "\047,\047" p "\047," gsub(/,/, "") + 1 ")" }'; done | paste -sd, -
