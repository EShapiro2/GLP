#!/bin/bash
# Puts sodium.js, libsodium compiled for the browser, at web/sodium.js, where
# sodium_libs loads it from in the demo application's web build
# (lib/main_web.dart), beside the page's index.html.  The file is git-ignored.
#
# Usage, from networking/, before `flutter build web`:  bash tool/fetch_sodium_js.sh
set -euo pipefail

here="$(cd "$(dirname "$0")/.." && pwd)"
core="$here/core"
bash "$core/tool/fetch_sodium_js.sh"
cp "$core/test/browser/sodium.js" "$here/web/sodium.js"
echo "sodium.js at $here/web/sodium.js"
