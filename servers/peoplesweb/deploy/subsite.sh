#!/bin/sh
# A site of one repository's contracts and paper, under peoplesweb.org/<path>, built as deploy/villagers.sh builds /villagers.
# Usage: sh subsite.sh <Name>, Name a key of tools/build.py's SUBSITES and of tools/papers.py's ONLY_SOURCES; the
# repository is EShapiro2/<Name>, the site peoplesweb.org/<name> (Children: Udi, 2026-11-29 01:16 UTC, "I want to see a
# complete website in the morning /children").  The repository is pulled with the sweep's read-only token and its paper
# built (tools/papers_sync.py, PAPERS_ONLY=<Name>) into $WORK; the site is built by the live clone's tools/build.py with
# <NAME>_DIR naming the repository's contracts/, and copied to $WWW.  Where the repository cannot be fetched or the site
# does not build, the site stays as it was.
set -e
NAME=$1
[ -n "$NAME" ] || { echo "usage: subsite.sh <Name>" >&2; exit 2; }
low=$(printf '%s' "$NAME" | tr 'A-Z' 'a-z')
up=$(printf '%s' "$NAME" | tr 'a-z' 'A-Z')
GLP=${GLP_ROOT:-/srv/glp}
WORK=${SUBSITE_WORK:-/var/lib/glp/$low}
WWW=${SUBSITE_WWW:-/var/www/peoplesweb.org/$low}
AS=${SUBSITE_AS-sudo -u glp}
mkdir -p "$WORK"
PAPERS_ONLY=$NAME PAPERS_DIR="$WORK/papers" PAPERS_SRC="$WORK/src" \
	python3 -I "$GLP/servers/peoplesweb/tools/papers_sync.py"
REPO="$WORK/src/git/$NAME"
if [ ! -d "$REPO/contracts" ]; then
	echo "$low: the repository EShapiro2/$NAME was not fetched; the site stays as it was" >&2
	exit 1
fi
chown -R glp:glp "$WORK" 2>/dev/null || true
$AS env GLP_ROOT="$GLP" BUILD_DIR="$WORK/build" "${up}_DIR=$REPO/contracts" CERTIFY=0 \
	PAPERS_DIR="$WORK/papers" python3 -I "$GLP/servers/peoplesweb/tools/build.py"
mkdir -p "$WWW"
rsync -a --delete "$WORK/build/www/" "$WWW/"
# The commit the site is now built from, which deploy/subsite-watch.sh compares with the repository's head.
git -C "$REPO" rev-parse HEAD > "$WORK/built"
