#!/bin/bash
# run.sh: the devices of a call (integration_test/call_devices_test.dart) on the
# Android emulator that adb sees, and whether the phone rings while the app says
# so.  The last line is PASSED or FAILED.
set -uo pipefail
cd "$(dirname "$0")/../.."
good=yes; say() { echo "$1 $2"; [ "$1" = yes ] || good=no; }
bash tool/sync_glp_assets.sh > sync.txt 2>&1 || { tail -5 sync.txt; }
id=com.eshapiro.sphere.calltry
export ORG_GRADLE_PROJECT_glpAppId=$id ORG_GRADLE_PROJECT_glpAppName=Call
# The app has its leaves before it starts: a question on one would wait for a person.
# The store of the packages refuses at times: "Too Many Requests".
for i in 1 2 3 4; do
  timeout 1200 flutter build apk --profile --target-platform android-x64 --target=integration_test/call_devices_test.dart > build.txt 2>&1 && built=yes && break
  grep -q "Too Many Requests" build.txt || break
  sleep $((i * 60))
done
[ -n "${built:-}" ] || { tail -40 build.txt; echo FAILED; exit 0; }
apk=build/app/outputs/flutter-apk/app-profile.apk
adb install -g -r -t $apk > leaves.txt 2>&1
adb shell dumpsys package $id | grep -E "(RECORD_AUDIO|CAMERA|POST_NOTIFICATIONS): granted" | sort -u >> leaves.txt
adb logcat -c
# Nothing that goes on after this script may hold its output, or the run never ends.
adb logcat -v raw > logcat.txt 2>/dev/null & said=$!
timeout 300 flutter drive --profile --use-application-binary=$apk --driver=tool/call_try/driver.dart --target=integration_test/call_devices_test.dart > test.txt 2>&1 & test=$!
rings() { adb shell dumpsys audio | grep "USAGE_NOTIFICATION_RINGTONE" | grep -q "state:started"; }
while kill -0 $test 2>/dev/null; do
  if [ -z "${rang:-}" ] && grep -q "CALLTRY rings" logcat.txt; then
    sleep 5; if rings; then rang=yes; else rang=NO; adb shell dumpsys audio | grep "state:started" | cut -c1-240; fi
  elif [ -n "${rang:-}" ] && [ -z "${quiet:-}" ] && grep -q "CALLTRY silent" logcat.txt; then
    sleep 2; if rings; then quiet=NO; else quiet=yes; fi
  fi
  sleep 0.5
done
wait $test && say yes "the test of the devices" || say NO "the test of the devices"
kill $said 2>/dev/null
say "${rang:-NO}" "the phone rings, and goes on for five seconds"
say "${quiet:-NO}" "the ring ends with the question"
cat leaves.txt; grep CALLTRY logcat.txt; [ $good = yes ] || tail -60 test.txt
[ $good = yes ] && echo PASSED || echo FAILED
