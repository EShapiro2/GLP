#!/bin/sh
# sphere.sh FILE OUT --- the program of a sphere on a phone, the directory OUT: all the contracts of the sphere compiled as one set, with the app, the phone and its join to the network, sphere.glp.txt.
# FILE is the sphere.txt of a directory of programs/spheres.  Its lines with ": ", as "Name: " and "Icon: ", are for the app (glp_multiagent/lib/sphere_host.dart); each other line is the name of a contract.
# The set of its contracts is in sphere.term beside it, as term.sh prints it, since the contracts of a sphere may be in a repo that the build of the app does not read.
# sphere.sh --term TREE SPHERE FILE prints that file again, by term.sh from the contracts in the directory SPHERE of TREE.  Do it when a contract, or FILE, changes.
set -e
D=$(cd "$(dirname "$0")" && pwd)
# names FILE: the contracts of FILE.
names() { sed -e '/: /d' -e '/^#/d' -e '/^[[:space:]]*$/d' "$1"; }
if [ "$1" = --term ]; then
  T=$2; S=$3; F=$4; O="$(dirname "$F")/sphere.term"
  names "$F" | { set --; while IFS= read -r n; do set -- "$@" "$n"; done; sh "$D/term.sh" "$T" "$S" "$@"; } > "$O.new"
  mv "$O.new" "$O"; exit
fi
F="$(dirname "$1")/sphere.term"
[ -s "$F" ] || { echo "sphere.sh: no $F; print it with sphere.sh --term" >&2; exit 1; }
APP=1 sh "$D/compile.sh" "$F" "$2" "$D/sphere.glp.txt"
# STOPGAP, for tests on phones only, until Digital Time:1 lets the time pass to any later one: its next time is the minute after, so a phone would take one act for each minute since 1970.  Here the first minute is that of the build, the same for all phones with one build.  FIRST_MINUTE=N names another, and FIRST_MINUTE=0 leaves the algorithm of Time as it is.
if [ -f "$2/time.glp" ]; then
  sed "s/^first_minute(bound(0))\./first_minute(bound(${FIRST_MINUTE:-$(($(date +%s) / 60))}))./" "$2/time.glp" > "$2/time.new"; mv "$2/time.new" "$2/time.glp"
fi
