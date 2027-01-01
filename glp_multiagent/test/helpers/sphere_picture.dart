/// Draws, with the app's own screens, what a simulated phone told its person
/// (test/sphere_figure_test.dart and test/sphere_set_test.dart print it).
///
/// Each picture has the size of the screen of a Pixel 6, 1080 x 2400.  The bar
/// of the phone at its top, with the hour of the moment and the battery, is no
/// part of the app: it is drawn here.
library;

import 'dart:io';

import 'package:flutter/material.dart';
import 'package:flutter/services.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/sphere_host.dart';
import 'package:glp_multiagent/sphere_screen.dart';
import 'package:glp_multiagent/ui_runtime/look.dart';

import '../fixture_term.dart';

/// Whose phone, the moments whose terms it has in their order, the act that its
/// person took between them, and the [steps] then ([pictureOfPhone]).
typedef Shot = ({
  String who,
  List<String> moments,
  String act,
  List<String> steps
});

/// The file as the phone has it: the program tells the lines of the pages.
final SphereFile childhood = SphereFile.parse(
    File('../programs/spheres/childhood/sphere.txt').readAsStringSync());

Future<ThemeData> _look() async {
  final cache = '${File(Platform.resolvedExecutable).parent.path}/'
      '../../material_fonts';
  for (final (f, files) in [
    (
      'Roboto',
      [
        for (final w in ['Regular', 'Medium', 'Bold', 'Italic'])
          '$cache/Roboto-$w.ttf'
      ]
    ),
    ('MaterialIcons', ['$cache/MaterialIcons-Regular.otf']),
    ('Chess', ['/usr/share/fonts/truetype/dejavu/DejaVuSans.ttf']),
    ('monospace', ['/usr/share/fonts/truetype/dejavu/DejaVuSansMono.ttf']),
    ('Emoji', ['/usr/share/fonts/truetype/noto/NotoColorEmoji.ttf']),
  ]) {
    final l = FontLoader(f);
    for (final p in files) {
      l.addFont(File(p).readAsBytes().then((b) => ByteData.sublistView(b)));
    }
    await l.load();
  }
  return (await Looks.read(File('../programs/self.glp').absolute.path))
      .withLook('Childhood', '🧒', 'care')
      .theme();
}

/// The bar at the top of a phone.
class _Bar extends StatelessWidget {
  final String hour;
  final Color colour;
  final Widget child;
  const _Bar({required this.hour, required this.colour, required this.child});

  @override
  Widget build(BuildContext context) => Directionality(
      textDirection: TextDirection.ltr,
      child: Stack(children: [
        child,
        Positioned(
            left: 30,
            right: 26,
            top: 11,
            child: IgnorePointer(
              child: Row(children: [
                Text(hour,
                    style: TextStyle(
                        fontFamily: 'Roboto',
                        fontSize: 14,
                        fontWeight: FontWeight.w600,
                        decoration: TextDecoration.none,
                        color: colour)),
                const Spacer(),
                for (final i in const [
                  Icons.signal_cellular_alt,
                  Icons.wifi,
                  Icons.battery_full
                ])
                  Icon(i, size: 16, color: colour),
              ]),
            )),
      ]));
}

/// Writes the picture [to] of the page [home].  Each of [steps] is `#key`, the
/// key of a widget to tap; `type N text`, a text for the field N of the page;
/// `pick N`, the round sign N that is off; `down N`, a swipe; or a text to tap.
Future<void> pictureOfPage(WidgetTester t, String to, Widget home,
    {required String hour,
    required bool child,
    List<String> steps = const []}) async {
  late ThemeData look;
  await t.runAsync(() async => look = await _look());
  t.view.physicalSize = const Size(1080, 2400);
  t.view.devicePixelRatio = 2.625;
  t.view.padding = const FakeViewPadding(top: 92, bottom: 48);
  t.view.viewPadding = const FakeViewPadding(top: 92, bottom: 48);
  addTearDown(t.view.reset);
  debugDisableShadows = false;
  await t.pumpWidget(_Bar(
      hour: hour,
      colour: child ? Colors.white : const Color(0xFF231A38),
      child: MaterialApp(
          debugShowCheckedModeBanner: false,
          theme: look.copyWith(
              textTheme: look.textTheme.apply(
                  fontFamily: 'Roboto',
                  fontFamilyFallback: const ['Chess', 'Emoji'])),
          home: home)));
  Future<void> frames() async {
    // A volition that waits turns with no end, so nothing settles.
    for (var i = 0; i < 5; i++) {
      await t.pump(const Duration(milliseconds: 200));
    }
  }

  await frames();
  for (final s in steps) {
    if (RegExp(r'^type (\d+) (.*)$').firstMatch(s) case final m?) {
      await t.enterText(find.byType(TextField).at(int.parse(m[1]!)), m[2]!);
      FocusManager.instance.primaryFocus?.unfocus();
    } else if (RegExp(r'^pick (\d+)$').firstMatch(s) case final m?) {
      await t.tap(find.byIcon(Icons.radio_button_off).at(int.parse(m[1]!)));
    } else if (RegExp(r'^down (\d+)$').firstMatch(s) case final m?) {
      await t.drag(
          find.byType(Scrollable).last, Offset(0, -double.parse(m[1]!)));
    } else {
      final all =
          s.startsWith('#') ? find.byKey(Key(s.substring(1))) : find.text(s);
      for (var i = 0; i < 20 && all.evaluate().isEmpty; i++) {
        await t.drag(find.byType(Scrollable).last, const Offset(0, -250));
        await frames();
      }
      final f = all.first;
      await t.ensureVisible(f);
      await t.pump();
      await t.tap(f);
    }
    await frames();
  }
  debugPrint('${to.split('/').last}: ${[
    for (final w in t.widgetList<Text>(find.byType(Text)))
      if (w.data ?? w.textSpan?.toPlainText() case final x?) x
  ].join(' | ')}');
  await expectLater(find.byType(_Bar), matchesGoldenFile(to));
  debugDisableShadows = true;
}

/// The hour when a test wrote [f].
String hourOf(File f) {
  final at = f.lastModifiedSync();
  return '${at.hour}'.padLeft(2, '0') + ':' + '${at.minute}'.padLeft(2, '0');
}

/// Writes the picture [to] of [shot], from what the phones told in [from].
Future<void> pictureOfPhone(
    WidgetTester t, String from, String to, Shot shot) async {
  File file(String moment) => File('$from/$moment-${shot.who}.txt');
  final view = SphereView(
      me: file(shot.moments.first).readAsLinesSync().first,
      send: (_) async {},
      sphere: childhood);
  for (final (i, m) in shot.moments.indexed) {
    if (i > 0) {
      view.press(view.screen!.buttons.firstWhere((b) => b.title == shot.act),
          const []);
    }
    for (final l in file(m).readAsLinesSync().skip(1)) {
      if (l.isNotEmpty) view.handle(fixtureTerm(l));
    }
  }
  await pictureOfPage(t, to, SphereSurface(view: view, sphere: childhood),
      hour: hourOf(file(shot.moments.last)),
      child: view.child,
      steps: shot.steps);
}
