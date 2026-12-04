#!/usr/bin/env bash
# Fetches sodium.js, libsodium compiled for the browser, into
# test/browser/sodium.js, where the browser tests' page loads it
# (test/browser/template.html.tpl).  The file is git-ignored, not committed:
# this script is how it is obtained.
#
# The version is the one sodium_libs pins for its web build
# (sodium_libs-3.4.6+4, libsodium_version.dart: js '0.7.14'), taken as its own
# download tool does (bin/update_web.dart: a shallow clone of
# jedisct1/libsodium.js at that tag, dist/browsers-sumo/sodium.js, the sumo
# variant, which SodiumSumoInit needs), and checked against the SHA-256 below.
#
# Usage, from networking/core:  bash tool/fetch_sodium_js.sh
set -euo pipefail

version='0.7.14'
sha256='3ce8b64a20652dd815f070c953160c97e3839cf2e21567c830e1d8286096fbc6'

here="$(cd "$(dirname "$0")/.." && pwd)"
target="$here/test/browser/sodium.js"

sum() {
  if command -v sha256sum >/dev/null 2>&1; then sha256sum "$1" | cut -d' ' -f1
  else shasum -a 256 "$1" | cut -d' ' -f1; fi
}

if [ -f "$target" ] && [ "$(sum "$target")" = "$sha256" ]; then
  echo "sodium.js $version already at $target"
  exit 0
fi

tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT
git clone -q -c advice.detachedHead=false -b "$version" --depth 1 \
  https://github.com/jedisct1/libsodium.js.git "$tmp/libsodium.js"
got="$(sum "$tmp/libsodium.js/dist/browsers-sumo/sodium.js")"
if [ "$got" != "$sha256" ]; then
  echo "sodium.js $version: SHA-256 $got, expected $sha256" >&2
  exit 1
fi
cp "$tmp/libsodium.js/dist/browsers-sumo/sodium.js" "$target"
echo "sodium.js $version at $target"
