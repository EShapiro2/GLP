#!/bin/bash
# simulator.sh: builds the test, runs it on a simulator of iOS 26 or later, and
# prints what it found.  The simulator does not hold an app to its sandbox, and
# has no attestation, so 8 to 10 count only on a phone.
set -euo pipefail
cd "$(dirname "$0")"
xcodegen generate --quiet
id=$(xcrun simctl list devices available --json | python3 -c '
import json, sys
d = json.load(sys.stdin)["devices"]
r = sorted((k for k in d if "iOS-" in k and d[k]), key=lambda k: [int(x) for x in k.split("iOS-")[1].split("-")])
print(next(x["udid"] for x in d[r[-1]] if "iPhone" in x["name"]))')
xcodebuild -project BrowserTest.xcodeproj -scheme BrowserTest -destination "id=$id" -derivedDataPath out/dd build > out-build.log 2>&1 || {
  grep -E "error:|BUILD FAILED" out-build.log | sort -u | head -20; exit 1; }
app=out/dd/Build/Products/Debug-iphonesimulator/BrowserTest.app
find "$app" -name "*.appex" -o -name "*.appext" | sed 's/^/built: /'
xcrun simctl boot "$id" 2>/dev/null || true
xcrun simctl bootstatus "$id" > /dev/null
xcrun simctl install "$id" "$app"
xcrun simctl launch "$id" com.eshapiro.browsertest
f=$(xcrun simctl get_app_container "$id" com.eshapiro.browsertest data)/Documents/results.txt
for i in $(seq 1 55); do
  sleep 2
  [ "$i" = 12 ] && xcrun simctl io "$id" screenshot out/screen.png > /dev/null 2>&1
  grep -q -- "-- end" "$f" 2>/dev/null && break
done
cat "$f"
