#!/bin/sh
# Builds the main site and copies it to Caddy's root, by the word of deploy/home:
#   now      the contracts of programs/, as until the switch;
#   spheres  the home of the spheres, as the test site shows it (Udi, 2026-12-31 13:34 UTC);
#   before   the copy of the main site as it was before the switch, the way back.
# The copy is taken once, into $KEEP, the first time that the word is spheres or before, from what Caddy serves then, with /childhood and /children.
# To go from one to the other, change the word on main: the sweep runs within a minute.  Nothing else is changed, and the programs of the old apps stay in web_worlds, where tools/build.py leaves them after the switch.
# Run by deploy/sweep.sh as root.  /next is deploy/test.sh's and /villagers deploy/villagers.sh's; /childhood is deploy/subsite.sh's, which follows the same word.
set -e
GLP=${GLP_ROOT:-/srv/glp}
WWW=${MAIN_WWW:-/var/www/peoplesweb.org}
KEEP=${MAIN_KEEP:-/var/lib/glp/before}
AS=${MAIN_AS-sudo -u glp}
PAPERS=${PAPERS_DIR:-/var/lib/glp/papers}
word=$(cat "$GLP/servers/peoplesweb/deploy/home")
case $word in now|spheres|before) ;; *) echo "publish: deploy/home has '$word', and not now, spheres or before; the site stays as it was" >&2; exit 1;; esac
if [ "$word" != now ] && [ ! -e "$KEEP/whole" ]; then
	mkdir -p "$KEEP/www"
	rsync -a --delete --exclude /next/ --exclude /villagers/ "$WWW/" "$KEEP/www/"
	date -u '+%Y-%m-%d %H:%M UTC' > "$KEEP/whole"
fi
if [ "$word" = before ]; then
	rsync -a --delete --exclude /next/ --exclude /villagers/ "$KEEP/www/" "$WWW/"
	exit 0
fi
$AS env GLP_ROOT="$GLP" PAPERS_DIR="$PAPERS" python3 -I "$GLP/servers/peoplesweb/tools/build.py"
rsync -a --delete --exclude /next/ --exclude /villagers/ --exclude /children/ --exclude /childhood/ "$GLP/servers/peoplesweb/build/www/" "$WWW/"
