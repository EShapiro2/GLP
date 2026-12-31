#!/bin/bash
# try-sphere.sh <file.apk> <app id> <out> [<browser.apk> <test.apk>]: installs the Android file of a
# Sphere App on the emulator or phone that adb sees, opens it as a person,
# undertakes the contract and opens the place, with a picture of each screen
# and the app's log in <out>.  Then it ends the app twice: once in the
# background, after its save, where the family has to be there again; and once
# on the screen, where it prints whether it is.  It fails when a screen does
# not come.  Last it installs the app built with
# glp_multiagent/integration_test/browser_test.dart in the place of the app, and
# that test opens a page of the web in the Browser.  An emulator has no Bluetooth, so no phone meets another here.
# GitHub runs it on an emulator (.github/workflows/sphere-app.yml).
set -euo pipefail
apk=${1:?usage: try-sphere.sh <file.apk> <app id> <out>} id=$2 out=$3 browser=${4:-} test=${5:-}
mkdir -p "$out"
# The place on the screen of the words $1, of the button or tab that has them.
at() {
  adb exec-out uiautomator dump /dev/tty 2>/dev/null | python3 -I -c '
import re, sys
for n in re.findall(r"<node [^>]*>", sys.stdin.read()):
    a = dict(re.findall(r"([\w-]+)=\"([^\"]*)\"", n))
    words = [a.get("text", "")] + a.get("content-desc", "").split("&#10;")
    if sys.argv[1] in words:
        x, y, u, v = map(int, re.findall(r"\d+", a["bounds"]))
        print((x + u) // 2, (y + v) // 2)
        break' "$1"
}
picture() { adb exec-out screencap -p > "$out/$1.png"; }
# Waits up to $2 seconds for the words $1.
sees() {
  local from=$SECONDS p
  while p=$(at "$1"); [ -z "$p" ]; do
    if [ $((SECONDS - from)) -gt "$2" ]; then
      echo "try-sphere: no \"$1\" in $2 seconds" >&2
      picture failed; adb logcat -d > "$out/log.txt"
      grep 'sphere:' "$out/log.txt" | tail -30 >&2 || true
      exit 1
    fi
    sleep 1
  done
  echo "\"$1\" after $((SECONDS - from)) s"
}
tap() { sees "$1" "$2"; adb shell input tap $(at "$1"); }
[ -z "$browser" ] || adb install -r "$browser"
adb install -r -g "$apk"
adb logcat -c
open() { adb shell monkey -p "$id" -c android.intent.category.LAUNCHER 1 > /dev/null; }
open
sees person 120; picture 1-first
tap person 5
sees Undertake 300; picture 2-undertake
tap Undertake 5
tap Contacts 60; sees "Open place" 30; picture 3-contacts
tap "Open place" 5; sleep 5; picture 4-place
tap "Test log" 10; sleep 2; picture 5-log
adb shell input keyevent KEYCODE_BACK; sees "Test log" 10
# The form of an organisation.  No new phone is near, so the act waits.
tap "my homepage" 5; sleep 1; tap more 10; sleep 1; picture 8-menu
tap Found 10; sees "Any officer decides" 10; picture 8-found
tap cancel 5; sleep 1; tap back 5; tap Contacts 5
# Five saves, one at each Home.
for i in 1 2 3 4; do adb shell input keyevent KEYCODE_HOME; sleep 4; open; sees "Test log" 30; done
adb shell input keyevent KEYCODE_HOME; sleep 8
adb shell am kill "$id"; sleep 1; open
echo "ended in the background, after its save:"; sees Contacts 120; picture 6-again
sleep 3; tap "Open place" 30; adb shell am force-stop "$id"; sleep 1; open
from=$SECONDS
until [ -n "$(at Undertake)" ] || [ -n "$(at Contacts)" ] || [ $((SECONDS - from)) -gt 120 ]; do sleep 1; done
if [ -n "$(at Contacts)" ]; then echo "ended on the screen: the state is there"
else echo "ended on the screen: the state is lost"; fi
picture 7-after-end
adb logcat -d > "$out/log.txt"
grep 'sphere:' "$out/log.txt" || true
[ -n "$test" ] || exit 0
echo "The Browser:"
grep -q 'sphere: .*the Browser is there' "$out/log.txt" || { echo "try-sphere: the app does not see the Browser" >&2; exit 1; }
adb shell am force-stop "$id"; adb install -r -g "$test"; adb logcat -c; open
says() { adb logcat -d | grep "flutter.*$1" > /dev/null; }
for i in $(seq 90); do
  if [ ! -f "$out/9-browser.png" ] && says 'PICTURE browser'; then picture 9-browser; fi
  if says 'All tests passed\|Some tests failed'; then break; fi
  sleep 1
done
adb logcat -d > "$out/browser-log.txt"
grep 'flutter' "$out/browser-log.txt" | tail -30
grep -q 'flutter.*All tests passed' "$out/browser-log.txt"
