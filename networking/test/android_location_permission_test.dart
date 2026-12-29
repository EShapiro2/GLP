import 'dart:io';

import 'package:flutter_test/flutter_test.dart';

/// The platform takes a geofence only from an application that may read the
/// precise location, on every version of Android.  The manifest of
/// grassroots_bluetooth_layer caps that permission at API 30, and the manifest
/// merger carries the cap into the application unless its own manifest removes
/// it (phones/plays/p2-networking-acts.md, record of 2026-12-24, step 5).
void main() {
  test('the application keeps precise location on every version of Android',
      () {
    final manifest =
        File('android/app/src/main/AndroidManifest.xml').readAsStringSync();
    final permission = RegExp(
            r'<uses-permission[^>]*"android\.permission\.ACCESS_FINE_LOCATION"[^>]*>')
        .allMatches(manifest)
        .map((match) => match[0]!)
        .single;
    expect(permission, contains('tools:remove="android:maxSdkVersion"'));
    expect(manifest,
        contains('xmlns:tools="http://schemas.android.com/tools"'));
  });

  // Dan, 2026-12-24: crossings are reported in the background too, for which
  // Android needs the location "Allow all the time".  An application that does
  // not declare the permission cannot ask for it.
  test('the application declares location in the background', () {
    final manifest =
        File('android/app/src/main/AndroidManifest.xml').readAsStringSync();
    expect(
        RegExp(r'<uses-permission[^>]*"android\.permission\.ACCESS_BACKGROUND_LOCATION"[^>]*>')
            .allMatches(manifest),
        hasLength(1));
  });
}
