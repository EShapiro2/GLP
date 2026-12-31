#!/bin/sh
# GAS, the Grassroots App Store, at peoplesweb.org: build the worlds and the site from
# cascade/ and programs/ (half a second), get the Dart packages, and serve.
# Run from any directory, in a clone of this repository, with Python 3 and
# Dart on the PATH; PORT, HOST and MAX_WORLDS as in README.md.  After a git
# pull, run it again (or restart the service, deploy/peoplesweb.service) and
# the new contracts are on the site; deploy/sweep.sh does that hourly.
set -e
cd "$(dirname "$0")"
# On the server deploy/publish.sh builds what Caddy serves; the old apps are written by this build only while deploy/home has the word now.
if [ "$(cat deploy/home)" = now ] || [ ! -d build/www ]; then python3 -I tools/build.py; fi
dart pub get
exec dart run bin/server.dart
