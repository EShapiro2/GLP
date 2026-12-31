/// The Browser of a Sphere App on an emulator or a simulator that has it: it
/// opens a page of the web over the app, and closes when the site is no longer
/// the person's (browser/README.md).  Run by phones/tools/try-sphere.sh and
/// try-sphere-ios.sh, which take a picture of the screen at the line `PICTURE`.
library;

import 'package:flutter/material.dart';
import 'package:flutter/services.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/sphere_browser.dart';
import 'package:integration_test/integration_test.dart';

void main() {
  IntegrationTestWidgetsFlutterBinding.ensureInitialized();
  testWidgets('the Browser opens a page and closes', (t) async {
    const channel = SphereBrowser.channel;
    final ended = <Object?>[];
    channel.setMethodCallHandler((call) async => ended.add(call.arguments));
    await t.pumpWidget(const MaterialApp(home: Text('The app')));
    Future<void> waits(int seconds) =>
        Future<void>.delayed(Duration(seconds: seconds));
    expect(await channel.invokeMethod<bool>('installed'), isTrue);
    await channel.invokeMethod<void>('sites', ['example.org']);
    Future<bool?> open(String address) => channel.invokeMethod<bool>('open', {
          'address': address,
          'name': 'Childhood',
          'help': '🆘',
          'ask': 'Allow',
          'strict': true,
        });
    expect(await open('https://example.com/'), isFalse,
        reason: 'the site is not allowed');
    expect(await open('https://example.org/'), isTrue);
    await waits(25);
    debugPrint('PICTURE browser');
    await waits(5);
    expect(ended, isEmpty);
    await channel.invokeMethod<void>('sites', <String>[]);
    await waits(5);
    expect(ended, [
      {'how': 'back'}
    ]);
  }, timeout: const Timeout(Duration(minutes: 3)));
}
