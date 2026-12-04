#!/usr/bin/env bash
# Puts sodium.js, libsodium compiled for the browser, at web/sodium.js, where
# the web build (lib/main_web.dart) loads it: SodiumSumoInit.init() adds a
# script `sodium.js` beside the page's index.html.  The file is git-ignored,
# not committed: it is fetched and checked by networking/core's script, the
# one that pins its version and SHA-256, and copied here.
#
# Usage, from glp_multiagent, before `flutter build web`:  bash tool/fetch_sodium_js.sh
set -euo pipefail

here="$(cd "$(dirname "$0")/.." && pwd)"
core="$here/../networking/core"
bash "$core/tool/fetch_sodium_js.sh"
cp "$core/test/browser/sodium.js" "$here/web/sodium.js"
echo "sodium.js at $here/web/sodium.js"
