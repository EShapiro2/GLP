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
# The hash of FILE's set is that of the contract that the agent undertakes, which the phones send each other (sphere.glp.txt, "The signed undertaking").
sum256() { if command -v sha256sum >/dev/null; then sha256sum; else shasum -a 256; fi | cut -d ' ' -f 1; }
W=$(mktemp -d "$D/tmp.XXXXXX"); trap 'rm -r "$W"' EXIT
{ cat "$D/sphere.glp.txt"; printf '%%%% The hash of the text of the contracts.\nprocedure contract_texts(Hashes).\ncontract_texts(['\''%s'\'']).\n' "$(sum256 < "$F")"; } > "$W/sphere"
APP=1 sh "$D/compile.sh" "$F" "$2" "$W/sphere"
# A phone is no service, so its app has no button that makes it a server, as Open server.  SERVICE=yes is for the app of a rendezvous server, a directory or a store (Services; the comment of developer.glp).
if [ "${SERVICE:-no}" = no ] && [ -f "$2/developer.glp" ]; then
  sed 's/^service(yes)\./service(no)./' "$2/developer.glp" > "$2/developer.new"; mv "$2/developer.new" "$2/developer.glp"
fi
