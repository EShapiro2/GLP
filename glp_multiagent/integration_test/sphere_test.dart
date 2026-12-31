/// A Sphere App opened on the iOS Simulator: the first screen, a person, the
/// contract undertaken, the place open.  Run by phones/tools/try-sphere-ios.sh,
/// which takes a picture of the simulator at each line `PICTURE`.  A simulator
/// has no Bluetooth, so no phone meets another here.
library;

import 'package:flutter/material.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/main_sphere.dart' as app;
import 'package:integration_test/integration_test.dart';

void main() {
  final binding = IntegrationTestWidgetsFlutterBinding.ensureInitialized();
  binding.framePolicy = LiveTestWidgetsFlutterBindingFramePolicy.fullyLive;
  testWidgets('a new phone is a person\'s, undertakes and opens its place',
      (t) async {
    final clock = Stopwatch();
    Future<void> sees(Finder what, int seconds) async {
      clock
        ..reset()
        ..start();
      while (what.evaluate().isEmpty) {
        if (clock.elapsed.inSeconds > seconds) {
          debugPrint('PICTURE failed');
          await t.pump(const Duration(seconds: 3));
          fail('no $what in $seconds seconds');
        }
        await t.pump(const Duration(milliseconds: 200));
      }
      debugPrint('$what after ${clock.elapsedMilliseconds} ms');
    }

    Future<void> picture(String name) async {
      await t.pump(const Duration(seconds: 1));
      debugPrint('PICTURE $name');
      await t.pump(const Duration(seconds: 3));
    }

    app.main();
    for (final (words, seconds, name) in [
      ('person', 120, '1-first'),
      ('Undertake', 300, '2-undertake'),
      ('Contacts', 60, '3-contacts'),
      ('Open place', 30, '4-place'),
    ]) {
      final it = find.text(words);
      await sees(it, seconds);
      if (words != 'Contacts') await picture(name);
      await t.tap(it.first);
      await t.pump(const Duration(seconds: 1));
    }
    await sees(find.text('Close place'), 30);
    await picture('5-open');
    // The form of an organisation.  No new phone is near, so the act waits.
    for (final it in [
      find.byKey(const Key('me')),
      find.byKey(const Key('ends')),
      find.text('Found an organisation'),
    ]) {
      await sees(it, 30);
      await t.ensureVisible(it.first);
      await t.tap(it.first);
      await t.pump(const Duration(seconds: 1));
    }
    await sees(find.text('Any officer decides'), 30);
    await picture('6-found');
  }, timeout: const Timeout(Duration(minutes: 10)));
}
