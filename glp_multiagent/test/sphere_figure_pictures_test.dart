/// Draws, with the app's own screens, what test/sphere_figure_test.dart printed
/// from four phones, for Figure 2 of the paper on CSSN:
///
///   FIGURE_OUT=<directory> SHOTS=<directory> \
///     flutter test --update-goldens test/sphere_figure_pictures_test.dart
///
/// Each picture has the size of the screen of a Pixel 6, 1080 x 2400.
library;

import 'dart:io';

import 'package:flutter/material.dart';
import 'package:flutter/services.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/sphere_host.dart';
import 'package:glp_multiagent/sphere_screen.dart';
import 'package:glp_multiagent/ui_runtime/look.dart';

import 'fixture_term.dart';

/// Each picture: whose phone, the moments whose terms it has in their order,
/// the act that its person took between them, and what is tapped then.
const _shots = {
  '1-alice-children': ('alice', ['4-before-befriend'], '', <String>[]),
  '2-alice-wendy': ('alice', ['4-before-befriend'], '', ['Wendy']),
  '3-bob-question': ('bob', ['5-befriend'], '', <String>[]),
  '4-wendy-question': ('wendy', ['5-befriend'], '', <String>[]),
  '5-wendy-friends': ('wendy', ['6-befriended'], '', ['#tab Friends']),
  '6-alice-site': ('alice', ['7-site'], '', <String>[]),
  '7-alice-meets-bob': ('alice', ['1-near'], '', ['#tab Contacts']),
  '8-bob-acquaint-question': ('bob', ['2-acquaint'], '', <String>[]),
  '9-alice-befriend-waits': (
    'alice',
    ['4-before-befriend', '5-befriend'],
    'Children befriend',
    <String>[]
  ),
  '10-wendy-of-age-question': ('wendy', ['8-of-age'], '', <String>[]),
};

void main() {
  final from = Platform.environment['FIGURE_OUT'];
  final out = Platform.environment['SHOTS'];
  final sphere = SphereFile.parse(
      File('../programs/spheres/childhood/sphere.txt').readAsStringSync());
  for (final MapEntry(key: name, value: (who, moments, act, taps))
      in _shots.entries) {
    testWidgets('the picture $name', (t) async {
      late ThemeData look;
      await t.runAsync(() async {
        final cache = '${File(Platform.resolvedExecutable).parent.path}/'
            '../../material_fonts';
        for (final (f, p) in [
          ('Roboto', '$cache/Roboto-Regular.ttf'),
          ('Roboto', '$cache/Roboto-Medium.ttf'),
          ('MaterialIcons', '$cache/MaterialIcons-Regular.otf'),
          ('Chess', '/usr/share/fonts/truetype/dejavu/DejaVuSans.ttf'),
          ('Emoji', '/usr/share/fonts/truetype/noto/NotoColorEmoji.ttf'),
        ]) {
          await (FontLoader(f)
                ..addFont(
                    File(p).readAsBytes().then((b) => ByteData.sublistView(b))))
              .load();
        }
        look = (await Looks.read(File('../programs/self.glp').absolute.path))
            .withLook('Childhood', '🧒', 'care')
            .theme();
      });
      List<String> told(String moment) =>
          File('$from/$moment-$who.txt').readAsLinesSync();
      final view = SphereView(
          me: told(moments.first).first, send: (_) async {}, sphere: sphere);
      for (final (i, m) in moments.indexed) {
        if (i > 0) {
          view.press(
              view.screen!.buttons.firstWhere((b) => b.title == act), const []);
        }
        for (final l in told(m).skip(1)) {
          // The text of the contract was read before.
          if (l.isEmpty || l.startsWith('asks_to_undertake')) continue;
          view.handle(fixtureTerm(l));
        }
      }
      t.view.physicalSize = const Size(1080, 2400);
      t.view.devicePixelRatio = 2.625;
      addTearDown(t.view.reset);
      debugDisableShadows = false;
      await t.pumpWidget(MaterialApp(
          debugShowCheckedModeBanner: false,
          theme: look.copyWith(
              textTheme: look.textTheme.apply(
                  fontFamily: 'Roboto',
                  fontFamilyFallback: const ['Chess', 'Emoji'])),
          home: SphereSurface(view: view, sphere: sphere)));
      for (final s in ['', ...taps]) {
        if (s.isNotEmpty) {
          await t.tap((s.startsWith('#')
                  ? find.byKey(Key(s.substring(1)))
                  : find.text(s))
              .first);
        }
        for (var i = 0; i < 5; i++) {
          await t.pump(const Duration(milliseconds: 200));
        }
      }
      debugPrint('$name: ${[
        for (final w in t.widgetList<Text>(find.byType(Text)))
          if (w.data ?? w.textSpan?.toPlainText() case final x?) x
      ].join(' | ')}');
      await expectLater(
          find.byType(MaterialApp), matchesGoldenFile('$out/$name.png'));
      debugDisableShadows = true;
    }, skip: from == null || out == null);
  }
}
