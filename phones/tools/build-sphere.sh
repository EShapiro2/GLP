#!/bin/bash
# build-sphere.sh <sphere> [<build number> [android|iphone|simulator]]: a
# Grassroots Sphere App: the Android file, one .apk for every phone; or, on a
# Mac, the app for iPhones, signed with the Apple team of GLP_TEAM (common.sh),
# or for the simulator (try-sphere-ios.sh).  It prints the program of the sphere
# into programs/spheres/<sphere>/app (programs/vglp/cva/platform/sphere.sh),
# compiles it into app.program beside it (glp_runtime/bin/compile_program.dart),
# stages it (glp_multiagent/tool/sync_glp_assets.sh --sphere) and builds
# lib/main_sphere.dart in profile mode, the .apk signed with the debug key of
# the machine, and beside it the Browser, a separate app; the simulator takes debug mode alone.  The app has an id and a name of its own, so that it stands beside
# the Grassroots App.  The last line it prints is the path of the file.
# GitHub runs it (.github/workflows/sphere-app.yml); it installs nothing.
set -euo pipefail
sphere=${1:?usage: build-sphere.sh <sphere> [<build number> [android|iphone|simulator]]}
number=${2:-1} for=${3:-android}
case $for in android|iphone|simulator) ;; *) echo "build-sphere: $for is no android, iphone or simulator" >&2; exit 2 ;; esac
G=$(cd "$(dirname "$0")/../.." && pwd)
S="$G/programs/spheres/$sphere"
[ -f "$S/sphere.txt" ] || { echo "build-sphere: no $S/sphere.txt" >&2; exit 1; }
name=$(sed -n 's/^Name: *//p' "$S/sphere.txt" | head -1)
rm -rf "$S/app"
sh "$G/programs/vglp/cva/platform/sphere.sh" "$S/sphere.txt" "$S/app"
# The program compiled, so that a phone compiles nothing (IGLP, Implementation
# Notes, "Boot").  Its seed is of this build alone.
seed=$(mktemp -u)
(cd "$G/glp_runtime" && dart run bin/compile_program.dart --own "$S/app" "$S/app.program" "$seed")
rm -f "$seed"
cd "$G/glp_multiagent"
# The icon of the sphere, in the place of the app's own in this build alone.
R=android/app/src/profile/res
I=ios/Runner/Assets.xcassets/AppIcon.appiconset
K=$(mktemp -d)
cp "$I"/*.png "$K"
P=ios/Runner.xcodeproj/project.pbxproj
cp "$P" "$K/pbxproj"
# With GLP_KEEP the project keeps the Browser, for the tests that follow.
trap 'rm -rf "$R"; cp "$K"/*.png "$I"; [ -n "${GLP_KEEP:-}" ] || cp "$K/pbxproj" "$P"; rm -rf "$K"' EXIT
rm -rf "$R"
if [ -f "$S/icon.png" ] && [ "$for" != android ]; then
  python3 -I -c '
import glob, sys
from PIL import Image
i = Image.open(sys.argv[1]).convert("RGBA")
i = Image.alpha_composite(Image.new("RGBA", i.size, "white"), i).convert("RGB")
for f in glob.glob(sys.argv[2] + "/*.png"):
    i.resize(Image.open(f).size, Image.LANCZOS).save(f)' "$S/icon.png" "$I"
elif [ -f "$S/icon.png" ]; then
  python3 -I -c '
import os, sys
from PIL import Image
i = Image.open(sys.argv[1])
for d, n in (("m", 48), ("h", 72), ("xh", 96), ("xxh", 144), ("xxxh", 192)):
    o = f"{sys.argv[2]}/mipmap-{d}dpi"
    os.makedirs(o)
    i.resize((n, n), Image.LANCZOS).save(f"{o}/ic_launcher.png")' "$S/icon.png" "$R"
fi
bash tool/sync_glp_assets.sh --sphere "$sphere"
if [ "$for" != android ]; then
  export FLUTTER_XCODE_GLP_BUNDLE_ID="${GLP_BUNDLE_ID:-com.eshapiro.sphere.$sphere}" FLUTTER_XCODE_GLP_APP_NAME="$name"
  # The Browser, an extension of the app, with the library of CocoaPods.
  pods=$(brew --prefix cocoapods 2>/dev/null || true)
  if ruby -e 'require "xcodeproj"' 2>/dev/null; then ruby=ruby
  else ruby="$(brew --prefix ruby)/bin/ruby"; export GEM_HOME="$pods/libexec"; fi
  "$ruby" "$G/browser/iphone/add_to_app.rb" ios/Runner.xcodeproj "$FLUTTER_XCODE_GLP_BUNDLE_ID" "$number"
  unset GEM_HOME
  mode=--profile out=iphoneos
  [ "$for" = iphone ] || { mode="--simulator --debug"; out=iphonesimulator; }
  if [ -n "${GLP_TEAM:-}" ]; then export FLUTTER_XCODE_DEVELOPMENT_TEAM="$GLP_TEAM"; fi
  # shellcheck disable=SC2086
  flutter build ios $mode -t "${GLP_ENTRY:-lib/main_sphere.dart}" --dart-define="GLP_SPHERE=$sphere" --build-number="$number"
  echo "$G/glp_multiagent/build/ios/$out/Runner.app"
  exit 0
fi
ORG_GRADLE_PROJECT_glpAppId="com.eshapiro.sphere.$sphere" ORG_GRADLE_PROJECT_glpAppName="$name" \
  flutter build apk --profile -t lib/main_sphere.dart --dart-define="GLP_SPHERE=$sphere" --build-number="$number"
apk="$G/glp_multiagent/build/app/outputs/flutter-apk/app-profile.apk"
# The Browser, a separate app with the same key (browser/README.md):
# browser/app/build/outputs/apk/release/app-release.apk.
android/gradlew -p "$G/browser" --console=plain :app:assembleRelease -PbuildNumber="$number" >&2
# The permissions, held to src/sphere/AndroidManifest.xml.
if aapt=$(ls "${ANDROID_HOME:-/none}"/build-tools/*/aapt2 2>/dev/null | tail -1) && [ -n "$aapt" ]; then
  "$aapt" dump permissions "$apk" | tee "$S/app/permissions.txt" >&2
  if grep -E "ACCESS_(BACKGROUND|COARSE)_LOCATION" "$S/app/permissions.txt" >&2; then
    echo "build-sphere: the app asks for the place" >&2; exit 1
  fi
fi
echo "$apk"
