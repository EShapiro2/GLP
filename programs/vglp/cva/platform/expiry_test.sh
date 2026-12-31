#!/bin/sh
# expiry_test.sh --- a link has expired once the clock is after its expiry (Digital Rendezvous, "Use link"), also between two minutes: the program of a sphere with the contract of rendezvous.term, by expiry.test.txt.
# One link expires after a second, and one had expired when it was registered.  Exit 1 if one is not found so.
D=$(cd "$(dirname "$0")" && pwd); R=$(cd "$D/../../../.." && pwd)
W=$(mktemp -d "$D/../tmp.XXXXXX"); trap 'rm -r "$W"' EXIT
APP=1 sh "$D/compile.sh" "$R/programs/tests/vglp/cvgi/rendezvous.term" "$W/out" "$D/sphere.glp.txt" "$D/texts.test.txt" "$D/expiry.test.txt" > "$W/log" 2>&1 || { tail -5 "$W/log"; exit 1; }
{ echo "../${W#"$R/"}/out/"; echo 'expires(1000, R1).'; echo 'expires(-500, R2).'; echo ':quit'; } | (cd "$R/glp_runtime" && ${GLPC:-bin/glpc}) > "$W/got" 2>&1
if [ "$(sed 's/^GLP> //' "$W/got" | grep -c '^R[12] = \[yes, yes\]$')" = 2 ]; then echo 'ok expiry: 2 links'; else echo 'FAIL expiry'; tail -20 "$W/got"; exit 1; fi
