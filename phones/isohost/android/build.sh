#!/bin/bash
# Builds IsoHost without Gradle: build/isohost.apk, and build/isohost-debuggable.apk, in which other processes of the app's UID may read its memory.
set -euo pipefail; cd "$(dirname "$0")"
SDK=${ANDROID_HOME:-$HOME/Library/Android/sdk}; T=$SDK/build-tools/36.0.0; J=$SDK/platforms/android-36/android.jar
export JAVA_HOME=${JAVA_HOME_ISO:-"/Applications/Android Studio.app/Contents/jbr/Contents/Home"}; export PATH="$JAVA_HOME/bin:$PATH"
mkdir -p build/classes; javac -nowarn --release 11 -cp "$J" -d build/classes src/app/grassroots/isohost/*.java
"$T/d8" --lib "$J" --min-api 33 --output build $(find build/classes -name '*.class')
for v in "" -debuggable; do
  "$T/aapt2" link -o build/raw.apk -I "$J" --manifest AndroidManifest.xml -A assets -A ../pages ${v:+--debug-mode}
  (cd build && zip -q raw.apk classes.dex); "$T/zipalign" -f 4 build/raw.apk "build/isohost$v.apk"
  "$T/apksigner" sign --ks ~/.android/debug.keystore --ks-pass pass:android --ks-key-alias androiddebugkey "build/isohost$v.apk"
done; rm build/raw.apk; ls -l build/*.apk
