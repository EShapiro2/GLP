#!/bin/bash
# run.sh: sets two alarms on an Android emulator that is there, closes the app,
# and looks whether the phone sounds at each, the second after the phone started
# anew.  The last line is PASSED or FAILED.
set -uo pipefail
here=$(cd "$(dirname "$0")" && pwd); app=$(cd "$here/../.." && pwd); t=$(mktemp -d)
good=yes; say() { echo "$1 $2"; [ "$1" = yes ] || good=no; }

flutter create --platforms android --org com.eshapiro --project-name alarmtry "$t/a" > "$t/log" 2>&1 || { tail -20 "$t/log"; echo FAILED; exit 0; }
cd "$t/a"
cp "$here/main.dart.txt" lib/main.dart; cp "$app/lib/phone_clock.dart" lib/
rm -rf test
# The packages, the leaves and the receivers of the app itself.
python3 - "$app" <<'P'
import re, sys
app = sys.argv[1]
want = ["flutter_local_notifications", "timezone", "flutter_timezone", "flutter_alarmkit"]
lines = [l for l in open(app + "/pubspec.yaml") if re.match(r"  (%s):" % "|".join(want), l)]
s = open("pubspec.yaml").read()
s = s.replace("  cupertino_icons", "".join(lines) + "  cupertino_icons", 1)
open("pubspec.yaml", "w").write(s)
m = open(app + "/android/app/src/sphere/AndroidManifest.xml").read()
leaves = re.findall(r"<uses-permission[^>]*(?:EXACT_ALARM|BOOT_COMPLETED|POST_NOTIFICATIONS)[^>]*/>", m)
receivers = re.findall(r'<receiver\s+android:name="com\.dexterous[^>]*/>|<receiver\s+android:name="com\.dexterous[^>]*[^/]>.*?</receiver>', m, re.S)
assert len(leaves) == 4 and len(receivers) == 2, (leaves, receivers)
p = "android/app/src/main/AndroidManifest.xml"
s = open(p).read()
s = s.replace("<application", "\n".join(leaves) + "\n<application", 1).replace("</application>", "\n".join(receivers) + "\n</application>", 1)
open(p, "w").write(s)
p = "android/app/build.gradle.kts"
s = open(p).read()
s = s.replace("compileOptions {", "compileOptions {\n        isCoreLibraryDesugaringEnabled = true", 1)
s += '\ndependencies { coreLibraryDesugaring("com.android.tools:desugar_jdk_libs:2.1.4") }\n'
open(p, "w").write(s)
P
adb wait-for-device
at() { adb shell date -d "@$(( $(adb shell date +%s | tr -d '\r') + $1 * 60 ))" +%H:%M | tr -d '\r'; }
now=$(adb shell date +%H:%M | tr -d '\r'); echo "the phone: $now, $(adb shell getprop persist.sys.timezone)"
# The first build takes some minutes, so the times are set in the second.
flutter build apk --release > "$t/log" 2>&1 || { tail -40 "$t/log"; echo FAILED; exit 0; }
first=$(at 5); second=$(at 11)
flutter build apk --release --dart-define=TIMES="$first,$second" > "$t/log" 2>&1 || { tail -40 "$t/log"; echo FAILED; exit 0; }
id=com.eshapiro.alarmtry
adb install -r -g build/app/outputs/flutter-apk/app-release.apk > /dev/null
adb logcat -c
adb shell am start -n $id/.MainActivity > /dev/null
for i in $(seq 1 30); do adb logcat -d | grep -q "ALARMTRY" && break; sleep 1; done
line=$(adb logcat -d | grep -o "ALARMTRY.*" | head -1); echo "$line, for $first and $second"
case "$line" in *"⏰ $first"*"⏰ $second"*|*"⏰ $second"*"⏰ $first"*) say yes "the phone keeps the two alarms";; *) say NO "the phone keeps the two alarms";; esac
echo "$line" | grep -q "00:01" && say NO "an alarm that is taken off is gone" || say yes "an alarm that is taken off is gone"
[ $good = yes ] || { echo FAILED; exit 0; }
# The app is closed, and the phone is silent.
adb shell input keyevent HOME; sleep 2; adb shell am kill $id
adb shell cmd audio set-ringer-mode SILENT > /dev/null 2>&1; adb shell input keyevent SLEEP
sounds() { # by the time $1, and a minute more
  for i in $(seq 1 450); do
    if adb shell dumpsys notification --noredact | grep -q "pkg=$id .*channel=alarms"; then
      at=$(adb shell date +%H:%M | tr -d '\r'); sleep 3
      adb shell dumpsys notification --noredact | grep -A3 "pkg=$id .*channel=alarms" | head -3 | cut -c1-300
      adb shell dumpsys audio | grep -E "usage=USAGE_ALARM" | grep -E "state:started" | head -2 | cut -c1-300
      [ "$at" = "$1" ] || echo "it sounded at $at and not at $1"
      [ "$at" = "$1" ] && adb shell dumpsys audio | grep "usage=USAGE_ALARM" | grep -q "state:started"
      return
    fi
    sleep 1
  done
  return 1
}
sounds "$first" && say yes "the phone sounds at $first, with the app closed" || say NO "the phone sounds at $first, with the app closed"
adb reboot; sleep 5; adb wait-for-device
for i in $(seq 1 120); do [ "$(adb shell getprop sys.boot_completed 2>/dev/null | tr -d '\r')" = 1 ] && break; sleep 1; done
echo "the phone is there again at $(adb shell date +%H:%M | tr -d '\r')"
sounds "$second" && say yes "the phone sounds at $second, after it started anew" || say NO "the phone sounds at $second, after it started anew"
adb exec-out screencap -p > "$app/alarm.png" 2>/dev/null
[ $good = yes ] && echo PASSED || echo FAILED
