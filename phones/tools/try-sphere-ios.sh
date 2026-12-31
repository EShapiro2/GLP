#!/bin/bash
# try-sphere-ios.sh <sphere> <out> [<simulator>]: a Sphere App on the iPhone
# simulator, by default the first iPhone there is.  It builds the app
# (build-sphere.sh, simulator) and runs glp_multiagent/integration_test/
# browser_test.dart, which opens the Browser; it installs and opens the app, with
# a picture of its first screen; then it runs sphere_test.dart, which undertakes
# the contract and opens the place, with a picture of each screen and the log in
# <out>.  GitHub runs it (.github/workflows/sphere-iphone.yml).
set -euo pipefail
sphere=${1:?usage: try-sphere-ios.sh <sphere> <out> [<simulator>]} out=${2:?no directory for the pictures}
H=$(cd "$(dirname "$0")" && pwd)
mkdir -p "$out"; out=$(cd "$out" && pwd)
udid=$(xcrun simctl list devices available | grep -E "^ +${3:-iPhone [^(]*} ?\(" | head -1 | grep -oE '[0-9A-F-]{36}')
export GLP_KEEP=yes
app=$(bash "$H/build-sphere.sh" "$sphere" 1 simulator | tee /dev/stderr | tail -1)
[ -d "$app" ] || { echo "try-sphere-ios: no app $app" >&2; exit 1; }
for k in CFBundleIdentifier CFBundleDisplayName; do /usr/libexec/PlistBuddy -c "Print $k" "$app/Info.plist"; done
xcrun simctl boot "$udid" 2>/dev/null || true
xcrun simctl bootstatus "$udid" -b > /dev/null
id=$(/usr/libexec/PlistBuddy -c "Print CFBundleIdentifier" "$app/Info.plist")
# The tests build in the same place.
kept=$(mktemp -d); cp -R "$app" "$kept/"; app=$kept/$(basename "$app")
cd "$H/../../glp_multiagent"
export FLUTTER_XCODE_GLP_BUNDLE_ID="$id"
failed=
run() {
local t=$1
echo "== $t"
flutter test --reporter expanded "integration_test/${t}_test.dart" -d "$udid" --dart-define="GLP_SPHERE=$sphere" 2>&1 | while IFS= read -r line; do
  printf '%s\n' "$line"
  case $line in *"PICTURE "*) xcrun simctl io "$udid" screenshot "$out/${line##*PICTURE }.png" > /dev/null 2>&1 || true ;; esac
done | tee -a "$out/log.txt" || failed="$failed $t"
}
# The Browser as it opens a page of the web, before the app asks for the leave to
# show notices, since that question stays on the screen.
run browser
xcrun simctl spawn "$udid" log show --last 3m --style compact --predicate 'process == "BrowserPage"' > "$out/browser-log.txt" 2>&1 || true
# The app as a person has it, and then with its test.
xcrun simctl install "$udid" "$app"
xcrun simctl launch "$udid" "$id"
sleep 45
xcrun simctl io "$udid" screenshot "$out/0-opened.png"
xcrun simctl terminate "$udid" "$id" || true
run sphere
[ -z "$failed" ] || { echo "try-sphere-ios: failed:$failed" >&2; exit 1; }
