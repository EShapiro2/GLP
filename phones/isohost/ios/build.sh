#!/bin/bash
# Builds IsoHost for a device: ios/build/Debug-iphoneos/IsoHost.app.  GLP_TEAM names the development team; -allowProvisioningUpdates makes the two development profiles.
set -euo pipefail; cd "$(dirname "$0")"
xcodebuild -project IsoHost.xcodeproj -target IsoHost -configuration Debug -sdk iphoneos SYMROOT="$PWD/build" OBJROOT="$PWD/build/obj" DEVELOPMENT_TEAM="${GLP_TEAM:?}" -allowProvisioningUpdates build
