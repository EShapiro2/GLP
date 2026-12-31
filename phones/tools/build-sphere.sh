#!/bin/bash
# build-sphere.sh <sphere> [<build number>]: the Android file of a Grassroots
# Sphere App, one .apk for every phone.  It prints the program of the sphere
# into programs/spheres/<sphere>/app (programs/vglp/cva/platform/sphere.sh),
# stages it (glp_multiagent/tool/sync_glp_assets.sh --sphere) and builds
# lib/main_sphere.dart in profile mode, signed with the debug key of the
# machine.  The app has an id and a name of its own, so that it stands beside
# the Grassroots App.  The last line it prints is the path of the file.
# GitHub runs it (.github/workflows/sphere-app.yml); it installs nothing.
set -euo pipefail
sphere=${1:?usage: build-sphere.sh <sphere> [<build number>]}
number=${2:-1}
G=$(cd "$(dirname "$0")/../.." && pwd)
S="$G/programs/spheres/$sphere"
[ -f "$S/sphere.txt" ] || { echo "build-sphere: no $S/sphere.txt" >&2; exit 1; }
name=$(sed -n 's/^Name: *//p' "$S/sphere.txt" | head -1)
rm -rf "$S/app"
if [ -f "$G/programs/vglp/cva/platform/sphere.sh" ]; then
  sh "$G/programs/vglp/cva/platform/sphere.sh" "$S/sphere.txt" "$S/app"
else  # until sphere.sh is there: a program that only shows that the build works
  cp -r "$G/programs/phones/harness" "$S/app"
fi
cd "$G/glp_multiagent"
# The icon of the sphere, in the place of the app's own in this build alone.
R=android/app/src/profile/res
trap 'rm -rf "$R"' EXIT
rm -rf "$R"
if [ -f "$S/icon.png" ]; then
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
ORG_GRADLE_PROJECT_glpAppId="com.eshapiro.sphere.$sphere" ORG_GRADLE_PROJECT_glpAppName="$name" \
  flutter build apk --profile -t lib/main_sphere.dart --dart-define="GLP_SPHERE=$sphere" --build-number="$number"
echo "$G/glp_multiagent/build/app/outputs/flutter-apk/app-profile.apk"
