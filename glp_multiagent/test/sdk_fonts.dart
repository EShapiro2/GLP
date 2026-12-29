/// The fonts and the screenshot directory of the package's screen tests, on any machine.
///
/// The fonts are the Flutter SDK's own copies, Roboto and MaterialIcons, as `apps_screens_test.dart` loads them.  `flutter test` sets FLUTTER_ROOT.  Until 2026-12-29 three tests read Arial from macOS and the icons from Homebrew, so they failed on Linux, where the suite runs, before their first step (Currencies T29).
library;

import 'dart:io';

import 'package:flutter/services.dart';

/// Loads Roboto under the name [family], and MaterialIcons.
Future<void> loadSdkFonts({String family = 'AppFont'}) async {
  final roots = [
    if (Platform.environment['FLUTTER_ROOT'] case final String r) r,
    '/opt/homebrew/share/flutter',
  ];
  final dir = roots
      .map((r) => '$r/bin/cache/artifacts/material_fonts')
      .firstWhere((d) => Directory(d).existsSync(),
          orElse: () => throw StateError('no material_fonts under $roots'));
  Future<ByteData> bytes(String f) async =>
      ByteData.view(File('$dir/$f').readAsBytesSync().buffer);
  await (FontLoader(family)
        ..addFont(bytes('Roboto-Regular.ttf'))
        ..addFont(bytes('Roboto-Bold.ttf')))
      .load();
  await (FontLoader('MaterialIcons')
        ..addFont(bytes('MaterialIcons-Regular.otf')))
      .load();
}

/// Where the tests write their screenshots: `/private/tmp` on a Mac, as before, and elsewhere the system's temporary directory.
final String shotsDir = Directory('/private/tmp').existsSync()
    ? '/private/tmp'
    : Directory.systemTemp.path;
