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
# The leaves are given as soon as the app is there.
(for i in $(seq 1 1200); do
   if adb shell pm list packages 2>/dev/null | grep -q "$id"; then
     for p in RECORD_AUDIO CAMERA POST_NOTIFICATIONS; do adb shell pm grant $id android.permission.$p; done
     adb shell dumpsys package $id | grep -E "(RECORD_AUDIO|CAMERA|POST_NOTIFICATIONS): granted" | sort -u
     break
   fi
   sleep 0.3
 done) > leaves.txt 2>&1 &
adb logcat -c
(adb logcat -v raw 2>/dev/null | grep --line-buffered CALLTRY > said.txt) & said=$!
# Half an hour, since a drive that hangs says nothing.
timeout -k 30 1800 flutter drive --verbose --profile --driver=tool/call_try/driver.dart --target=integration_test/call_devices_test.dart > test.txt 2>&1 & test=$!
rings() { adb shell dumpsys audio | grep "USAGE_NOTIFICATION_RINGTONE" | grep -q "state:started"; }
while kill -0 $test 2>/dev/null; do
  if [ -z "${rang:-}" ] && grep -q "CALLTRY rings" said.txt; then
    sleep 5; if rings; then rang=yes; else rang=NO; adb shell dumpsys audio | grep "state:started" | cut -c1-240; fi
  elif [ -n "${rang:-}" ] && [ -z "${quiet:-}" ] && grep -q "CALLTRY silent" said.txt; then
    sleep 2; if rings; then quiet=NO; else quiet=yes; fi
  fi
  sleep 0.5
done
wait $test && say yes "the test of the devices" || say NO "the test of the devices"
kill $said 2>/dev/null
say "${rang:-NO}" "the phone rings, and goes on for five seconds"
say "${quiet:-NO}" "the ring ends with the question"
cat leaves.txt said.txt; if [ $good = no ]; then
  tail -80 test.txt | cut -c1-300
  adb shell dumpsys activity activities | grep -E "ResumedActivity|mCurrentFocus"
  adb logcat -d -t 200 -v time flutter:V AndroidRuntime:E ActivityManager:I '*:S' | cut -c1-300
fi
[ $good = yes ] && echo PASSED || echo FAILED
