import 'dart:io';

import 'package:flutter_test/flutter_test.dart';

/// Dan, 2026-12-24: crossings are reported in the background on iOS too, for
/// which the application needs the location "Always".  iOS ignores a request
/// for it from an application whose Info.plist lacks either text.
void main() {
  final plist = File('ios/Runner/Info.plist').readAsStringSync();

  String text(String key) =>
      RegExp('<key>$key</key>\\s*<string>([^<]*)</string>')
          .allMatches(plist)
          .map((match) => match[1]!)
          .single;

  for (final key in [
    'NSLocationWhenInUseUsageDescription',
    'NSLocationAlwaysAndWhenInUseUsageDescription',
  ]) {
    test('$key says that places are noticed in the background', () {
      expect(text(key), contains('in the background'));
      expect(text(key), isNot(contains('never in the background')));
    });
  }
}
