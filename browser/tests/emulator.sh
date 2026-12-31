#!/bin/sh
# emulator.sh: the tests of app/src/androidTest on the emulator that runs.
mkdir -p out
adb shell dumpsys webviewupdate | grep -i "current webview" | tee out/webview.txt
adb logcat -c
gradle --console=plain :app:connectedDebugAndroidTest > out/connected.log 2>&1; r=$?
find app/build/outputs -name '*.jpg' -exec cp {} out/ \;
adb logcat -d -s LeaveTest:I > out/tries.txt
adb logcat -d | grep -E "chromium|AndroidRuntime|cr_" | tail -200 > out/chromium.txt
tail -30 out/connected.log
exit $r
