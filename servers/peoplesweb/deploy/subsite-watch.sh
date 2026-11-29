#!/bin/sh
# peoplesweb.org/<name> on each push to EShapiro2/<Name>, as deploy/villagers-watch.sh does for /villagers.
# Usage: sh subsite-watch.sh <Name> [<path> [<old path>]], as deploy/subsite.sh.  Run each minute by peoplesweb-<name>.timer: it asks GitHub for the repository's
# head, with the sweep's read-only token, and runs deploy/subsite.sh <Name> only when that head is not the one the site
# was last built from.  The hourly sweep builds the site too.
set -e
NAME=$1
low=${2:-$(printf '%s' "$NAME" | tr 'A-Z' 'a-z')}
GLP=${GLP_ROOT:-/srv/glp}
WORK=${SUBSITE_WORK:-/var/lib/glp/$low}
TOKEN=${PAPERS_TOKEN:-/etc/glp/github-token}
basic=$(printf 'x-access-token:%s' "$(cat "$TOKEN")" | base64 | tr -d '\n')
if ! out=$(git -c "http.https://github.com/.extraheader=AUTHORIZATION: basic $basic" ls-remote "https://github.com/EShapiro2/$NAME.git" HEAD); then
	echo "$low: asking GitHub for EShapiro2/$NAME failed" >&2
	exit 0
fi
head=$(printf '%s\n' "$out" | cut -f1)
[ -n "$head" ] || exit 0
[ "$head" = "$(cat "$WORK/built" 2>/dev/null)" ] && exit 0
sh "$GLP/servers/peoplesweb/deploy/subsite.sh" "$@"
