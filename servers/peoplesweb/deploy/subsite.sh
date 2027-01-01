#!/bin/sh
# A site of one repository's contracts and paper, under peoplesweb.org/<path>, built as deploy/villagers.sh builds /villagers.
# Usage: sh subsite.sh <Name> [<path> [<old path>]], Name a key of tools/build.py's SUBSITES and of tools/papers.py's ONLY_SOURCES; the
# repository is EShapiro2/<Name>, the site peoplesweb.org/<name> (Children: Udi, 2026-11-29 01:16 UTC, "I want to see a
# complete website in the morning /children").  The repository is pulled with the sweep's read-only token and its paper
# built (tools/papers_sync.py, PAPERS_ONLY=<Name>) into $WORK; the site is built by the live clone's tools/build.py with
# <NAME>_DIR naming the repository's contracts/, and copied to $WWW.  Where the repository cannot be fetched or the site
# does not build, the site stays as it was.  <path>, where the site is served, is <name> unless given (Children's is
# childhood: Udi, 2026-11-29 09:03 UTC, "i would like the website name be Childhood Sphere and address changed to
# /childhood"); <old path>, where it was served, becomes a page that sends its visitor to <path>.
set -e
NAME=$1
[ -n "$NAME" ] || { echo "usage: subsite.sh <Name>" >&2; exit 2; }
# The Childhood Sphere stays as the server has it, whatever is pushed to EShapiro2/Children, while Udi reviews its paper in Overleaf, which has the main branch (Udi, 2026-12-31 15:16 UTC).  Delete this line to follow the repository again.
[ "$NAME" != Children ] || exit 0
low=${2:-$(printf '%s' "$NAME" | tr 'A-Z' 'a-z')}
OLD=$3
up=$(printf '%s' "$NAME" | tr 'a-z' 'A-Z')
GLP=${GLP_ROOT:-/srv/glp}
WORK=${SUBSITE_WORK:-/var/lib/glp/$low}
WWW=${SUBSITE_WWW:-/var/www/peoplesweb.org/$low}
AS=${SUBSITE_AS-sudo -u glp}
# While the main site is the copy kept before the switch, its Childhood is that of the copy (deploy/publish.sh).
if [ "$NAME" = Children ] && [ "$(cat "$GLP/servers/peoplesweb/deploy/home")" = before ]; then exit 0; fi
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
# The old address sends its visitor to the new, keeping what follows # (a contract's page).
if [ -n "$OLD" ] && [ "$OLD" != "$low" ]; then
	mkdir -p "$WORK/redirect"
	cat > "$WORK/redirect/index.html" <<EOR
<!DOCTYPE html><html><head><meta charset="utf-8"><title>Moved</title>
<meta http-equiv="refresh" content="0; url=/$low/"><link rel="canonical" href="https://peoplesweb.org/$low/">
<script>location.replace('/$low/' + location.hash)</script></head>
<body><p>This site is now at <a href="/$low/">peoplesweb.org/$low</a>.</p></body></html>
EOR
	mkdir -p "$(dirname "$WWW")/$OLD"
	rsync -a --delete "$WORK/redirect/" "$(dirname "$WWW")/$OLD/"
fi
