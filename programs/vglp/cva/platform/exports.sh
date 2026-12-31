#!/bin/sh
# exports.sh --- the procedures that each module of ../algorithms exports, on one line, each export(M, P, K): the procedure P of the module M has K arguments.
A=$(cd "$(dirname "$0")/../algorithms" && pwd)
if [ "$1" = --takes ]; then shift
  # --takes P ...: the types of the arguments of each procedure P that is named, on one line, each takes(M, P, TYPES).
  for p; do for f in "$A"/*.glp; do m=$(basename "$f" .glp); sed -n "s/^exported procedure \($p\)(\(.*\))\..*/\2/p" "$f" | tr -d ' ?' | sed "s/[^,][^,]*/'&'/g; s/^/takes('$m','$p',[/; s/\$/])/"; done; done | paste -sd, -
  exit
fi
for f in "$A"/*.glp; do m=$(basename "$f" .glp)
  sed -n 's/^exported procedure \([a-z][A-Za-z0-9_]*\)(\(.*\))\..*/\1 \2/p' "$f" | awk -v m="$m" '{ p = $1; print "export(\047" m "\047,\047" p "\047," gsub(/,/, "") + 1 ")" }'; done | paste -sd, -
