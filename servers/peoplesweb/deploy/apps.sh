#!/bin/sh
# The live apps of the digital sphere, printed as the user glp by tools/print_apps.py; where any was printed or refused, the main site and /next are built again, so that they show it.
set -e
cd "${GLP_ROOT:-/srv/glp}"
out=$(sudo -u glp env HOME=/var/lib/glp python3 -I servers/peoplesweb/tools/print_apps.py)
printf '%s\n' "$out"
if printf '%s\n' "$out" | grep -q ': printed$\|: refused'; then
	sh servers/peoplesweb/deploy/publish.sh
	sh servers/peoplesweb/deploy/test.sh
fi
