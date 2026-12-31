/// The Browser of a Sphere App (lib/sphere_browser.dart), its Kotlin half in
/// the place of this test: a press on a site opens it, and what the person
/// pressed in the Browser leads to the buttons of the sphere's file.
library;

import 'package:flutter/material.dart';
import 'package:flutter/services.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/sphere_browser.dart';
import 'package:glp_multiagent/sphere_host.dart';
import 'package:glp_multiagent/sphere_screen.dart';
import 'package:glp_multiagent/ui_runtime/term.dart';

GTerm _button(String title, String field) => GStruct('button', [
      const GAtom('c'),
      GAtom(title.toLowerCase()),
      GAtom(title),
      const GList([]),
      GList([
        GStruct('fld', [GAtom(field), const GAtom('value'), GAtom(field)])
      ]),
    ]);

GTerm _screen() => GStruct('screens', [
      GStruct('screen', [
        const GAtom('yes'),
        const GList([]),
        GList([_button('Allow', 'site'), _button('Report', 'text')]),
        for (var i = 3; i < 10; i++) const GList([]),
        GList([
          GStruct('listed', [
            const GAtom('c'),
            const GAtom('Sites'),
            GList([
              for (final s in ['kids.org', 'other.org'])
                GList([
                  GStruct('shown', [const GAtom('wendy')]),
                  GStruct('word', [const GAtom(' may open ')]),
                  GStruct('shown', [GAtom(s)]),
                ])
            ]),
          ]),
        ]),
      ])
    ]);

void main() {
  TestWidgetsFlutterBinding.ensureInitialized();
  final sphere = SphereFile.parse(
      'Name: Childhood\nPages: Sites 🌐\nHelp: Report\nAsk: Allow');
  final messenger =
      TestDefaultBinaryMessengerBinding.instance.defaultBinaryMessenger;
  late List<MethodCall> calls;

  /// The screen of Wendy, whose phone has the Browser if [installed].
  Future<(SphereView, List<String>)> wendy(WidgetTester t,
      {required bool installed}) async {
    calls = [];
    messenger.setMockMethodCallHandler(SphereBrowser.channel, (call) async {
      calls.add(call);
      return call.method == 'sites' ? null : installed;
    });
    addTearDown(
        () => messenger.setMockMethodCallHandler(SphereBrowser.channel, null));
    final sent = <String>[], navigator = GlobalKey<NavigatorState>();
    final v = SphereView(
        me: 'wendy', send: (act) async => sent.add(formatTerm(act)));
    v.handle(GStruct('web_pages', [
      GList([const GAtom('kids.org')])
    ]));
    v.handle(_screen());
    await SphereBrowser(v, sphere, () => navigator.currentContext).start();
    await t.pumpWidget(MaterialApp(
        navigatorKey: navigator, home: SphereSurface(view: v, sphere: sphere)));
    await t.pumpAndSettle();
    return (v, sent);
  }

  /// The Browser ends with [how].
  Future<void> ends(WidgetTester t, Map<String, Object> how) async {
    await messenger.handlePlatformMessage(
        SphereBrowser.channel.name,
        const StandardMethodCodec().encodeMethodCall(MethodCall('ended', how)),
        (_) {});
    await t.pumpAndSettle();
  }

  testWidgets('a press on a site opens its page', (t) async {
    final (v, _) = await wendy(t, installed: true);
    await t.tap(find.text('kids.org'));
    await t.pumpAndSettle();
    expect(calls.last.method, 'open');
    expect(calls.last.arguments['address'], 'https://kids.org/');
    expect(calls.last.arguments['help'], '🆘');
    expect(calls.last.arguments['ask'], 'Allow');
    expect(calls.last.arguments['strict'], isTrue);
    v.handle(GStruct('web_pages', [const GList([])]));
    expect(calls.last.method, 'sites');
    expect(calls.last.arguments, isEmpty);
    expect(v.isPage(const GAtom('kids.org')), isFalse);
  });

  testWidgets('a value that is no site of the person opens nothing',
      (t) async {
    await wendy(t, installed: true);
    await t.tap(find.text('other.org'));
    await t.pumpAndSettle();
    expect(calls.where((c) => c.method == 'open'), isEmpty);
  });

  testWidgets('with no Browser on the phone no page opens', (t) async {
    final (v, _) = await wendy(t, installed: false);
    expect(v.isPage(const GAtom('kids.org')), isFalse);
    await t.tap(find.text('kids.org'));
    await t.pumpAndSettle();
    expect(calls.where((c) => c.method == 'open'), isEmpty);
  });

  testWidgets('a request fills in the act, and the person presses it',
      (t) async {
    final (_, sent) = await wendy(t, installed: true);
    await ends(
        t, {'how': 'request', 'site': 'new.org', 'address': 'https://new.org/'});
    expect(find.widgetWithText(TextField, 'new.org'), findsOneWidget);
    expect(sent, isEmpty);
    await t.tap(find.byKey(const Key('send')));
    await t.pumpAndSettle();
    expect(sent, ["presses(allow, [], ['new.org'])"]);
  });

  testWidgets('the sign for help opens the act for it', (t) async {
    final (_, sent) = await wendy(t, installed: true);
    await ends(t, {'how': 'help'});
    expect(find.byKey(const Key('send')), findsOneWidget);
    expect(find.text('Report'), findsWidgets);
    expect(sent, isEmpty);
  });
}
