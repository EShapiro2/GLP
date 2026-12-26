// Since 2026-12-26: the browser's page in a wide window is a page of a browser, not a phone in the middle of it
// (Dan: "The browser UI shouldn't be smartphone based, it should look like a browser not a phone").
import 'package:flutter/material.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/manifests/superapp_ui.dart';
import 'package:glp_multiagent/pairing.dart';
import 'package:glp_multiagent/superapp_apps.dart';
import 'package:glp_multiagent/superapp_host.dart';
import 'package:glp_multiagent/web/web_layout.dart';
import 'package:glp_runtime/multiagent/simulation_network.dart' show generateKeyPair;

import 'helpers/air.dart';
import 'programs_dir.dart';

class _Kept implements GuardianKeeper {
  String? g;
  @override
  String? read() => g;
  @override
  bool write(String key) {
    g = key;
    return true;
  }
}

Future<void> _at(WidgetTester tester, double width, Widget w) async {
  tester.view.physicalSize = Size(width, 900);
  tester.view.devicePixelRatio = 1;
  addTearDown(tester.view.reset);
  await tester.pumpWidget(MaterialApp(home: Scaffold(body: w)));
  await tester.pump();
}

void main() {
  testWidgets('the top bar names the app and says whether the browser has a guardian\'s phone, and changes when '
      'it is paired', (tester) async {
    final side = BrowserSide(_Kept(), (_) async {});
    await _at(tester, 1400, WebTopBar(side: side));
    expect(find.text('Grassroots'), findsOneWidget);
    expect(find.text('Not paired with a phone yet'), findsOneWidget);
    side.adopt('a1b2c3d4e5f60718');
    await tester.pump();
    expect(find.text('Paired with your phone · a1b2c3d4…'), findsOneWidget);
    expect(find.text('Not paired with a phone yet'), findsNothing);
  });

  testWidgets('in a wide window My code\'s pairing and invitation stand side by side; in a narrow one, one under '
      'the other', (tester) async {
    const pairing = SizedBox(height: 300, child: Text('pairing'));
    const invitation = SizedBox(height: 300, child: Text('invitation'));
    await _at(tester, 1100, const WebCodePage(pairing: pairing, invitation: invitation));
    var p = tester.getTopLeft(find.text('pairing')), i = tester.getTopLeft(find.text('invitation'));
    expect(i.dx, greaterThan(p.dx + 300));
    expect(i.dy, p.dy);
    await _at(tester, 600, const WebCodePage(pairing: pairing, invitation: invitation));
    p = tester.getTopLeft(find.text('pairing'));
    i = tester.getTopLeft(find.text('invitation'));
    expect(i.dx, p.dx);
    expect(i.dy, greaterThan(p.dy + 300));
  });

  group('SuperAppScreens.desktop', () {
    late SuperAppHost host;
    setUpAll(() async {
      final programs = programsDir();
      final air = Air();
      host = SuperAppHost(
        agentId: 'web',
        program: '$programs/social/graph/core',
        rootSelfGlpPath: '$programs/self.glp',
        network: AirNetwork(generateKeyPair(), air),
        manifest: superappManifest,
        installedApp: air.application,
      );
      await host.start();
    });
    tearDownAll(() => host.dispose());

    Widget screens() => SuperAppScreens(
        host: host, desktop: true, codeLabel: 'Pair with your phone', home: const Text('home'), code: const Text('code'));

    testWidgets('a wide window has a side list of where to go, not the phone\'s row of chips, and the screen beside '
        'it', (tester) async {
      await _at(tester, 1400, screens());
      expect(find.byType(ChoiceChip), findsNothing);
      expect(find.byType(ListTile), findsNWidgets(2));
      final home = tester.getTopLeft(find.byKey(const ValueKey('superapp:tab:home')));
      final code = tester.getTopLeft(find.byKey(const ValueKey('superapp:tab:code')));
      expect(code.dx, home.dx);
      expect(code.dy, greaterThan(home.dy));
      expect(tester.getTopLeft(find.text('home')).dx, greaterThan(232));
      await tester.tap(find.text('Pair with your phone'));
      await tester.pump();
      expect(find.text('code'), findsOneWidget);
      expect(find.text('home'), findsNothing);
      await tester.tap(find.byKey(const ValueKey('superapp:tab:home')));
      await tester.pump();
      expect(find.text('home'), findsOneWidget);
    });

    testWidgets('the screen is no wider than a page in a very wide window', (tester) async {
      await _at(tester, 2400, screens());
      final box = tester.getRect(find.text('home').first);
      expect(box.left, greaterThan(232 + (2400 - 232 - SuperAppScreens.maxContentWidth) / 2 - 1));
    });

    testWidgets('a narrow window keeps the phone\'s row of chips', (tester) async {
      await _at(tester, 500, screens());
      expect(find.byType(ChoiceChip), findsNWidgets(2));
      expect(find.byType(ListTile), findsNothing);
      expect(find.text('Pair with your phone'), findsOneWidget);
    });

    testWidgets('a phone, not desktop, keeps its row of chips in a wide window too', (tester) async {
      await _at(tester, 1400, SuperAppScreens(host: host, home: const Text('home')));
      expect(find.byType(ChoiceChip), findsNWidgets(2));
      expect(find.text('My code'), findsOneWidget);
    });
  });
}
