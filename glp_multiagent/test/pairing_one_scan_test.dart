// The one-scan pairing of a browser and its guardian's phone (Dan's design of
// 2026-12-25; programs/social/graph/core/links.glp, pairing/8 and
// open_pair/7; lib/pairing.dart).  The browser shows a one-time pairing code,
// an invitation link its operating system registered for pairing, told the
// person as its pairing address, https://peoplesweb.org/w# and the code's
// text; the phone scans it, its person says yes to "Make this browser my
// ward", and home's request pair_link(L) is granted; the server swaps the two
// cards, the phone's operating system commits the ward and the browser's takes
// the phone as its guardian, told paired(G), which the browser keeps.
import 'dart:io';

import 'package:flutter/material.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/invitation_code.dart';
import 'package:glp_multiagent/pairing.dart';
import 'package:glp_multiagent/ui_runtime/bridge.dart';
import 'package:glp_multiagent/ui_runtime/term.dart';
import 'package:grassroots_networking/connect_codes.dart' as gna;

import 'fixture_term.dart';
import 'programs_dir.dart';

const _code = '20abcdef0123';
const _phone = 'p1p1';

/// Home's request widget, as home.glp draws it.
String _requestWidget() {
  final src = File('${programsDir()}/social/graph/core/home.glp').readAsStringSync();
  const head = 'run_stream_request_r(Id?, ';
  final i = src.indexOf(head);
  final j = src.indexOf(', [input([])], Done?', i);
  return src.substring(i + head.length, j);
}

/// A bridge with home's request form open as construct 1, and the output thread, construct 0, with the
/// notices [told], each a NoticeContent's text.
(Bridge, List<String>) _bridge({List<String> told = const []}) {
  final grants = <String>[];
  final bridge = Bridge(onGrant: (g) => grants.add(formatTerm(g)));
  expect(bridge.read(fixtureTerm('draw(1, ${_requestWidget()}, stream_request_r(input([])))')), isTrue);
  _tell(bridge, told);
  return (bridge, grants);
}

void _tell(Bridge bridge, List<String> told) {
  final items = ['msg(agent, person, known(bob))', for (final n in told) 'msg(agent, person, $n)'].join(', ');
  expect(
      bridge.read(fixtureTerm(
          "draw(0, thread(form(msg, [field('Constant', shown), field('Constant', shown), field('NoticeContent', shown)])), "
          'output([$items]))')),
      isTrue);
}

void main() {
  group('reading', () {
    test('a pairing address is a pairing code, and an invitation address is not', () {
      expect(pairingLinkOfText('$pairingAddressPrefix$_code'), _code);
      expect(pairingLinkOfText('  $pairingAddressPrefix$_code\n'), _code);
      expect(pairingLinkOfText('https://peoplesweb.org/i#$_code'), isNull);
      expect(pairingLinkOfText(_code), isNull);
      expect(pairingLinkOfText(pairingAddressPrefix), isNull);
      // And an invitation's reading does not take a pairing address for an invitation.
      expect(linkOfText('$pairingAddressPrefix$_code'), isNull);
    });

    test('the pairing address last told, and the guardian paired, off the output thread', () {
      expect(toldPairingAddress(_bridge().$1), isNull);
      final (b, _) = _bridge(told: ['pairing_code("$pairingAddressPrefix$_code")', 'paired($_phone)']);
      expect(toldPairingAddress(b), '$pairingAddressPrefix$_code');
      expect(toldPaired(b), _phone);
    });

    test('Show a pairing code and the use of one are home\'s requests', () {
      final (b, _) = _bridge();
      expect(formatTerm(pairingCodeGrant(b)!.$3), 'pairing_code');
      expect(formatTerm(pairLinkGrant(b, _code)!.$3), formatTerm(const GStruct('pair_link', [GString(_code)])));
      expect(pairingCodeGrant(Bridge(onGrant: (_) {})), isNull);
    });
  });

  group('the phone', () {
    Future<void> show(WidgetTester tester, Bridge bridge, String scanned, List<String> warded) =>
        tester.pumpWidget(MaterialApp(
            home: Scaffold(
                body: SingleChildScrollView(
                    child: PhoneCode(
          me: _phone,
          bridge: bridge,
          scan: (_) async => scanned,
          onWard: (w) async => warded.add(w),
        )))));

    testWidgets('one scan of a pairing code: on yes, pair_link granted, no ward made by hand and no code shown',
        (tester) async {
      final (bridge, grants) = _bridge();
      final warded = <String>[];
      await show(tester, bridge, '$pairingAddressPrefix$_code', warded);
      await tester.tap(find.byKey(pairingScanKey));
      await tester.pumpAndSettle();
      expect(find.text('Make this browser my ward'), findsOneWidget);
      await tester.tap(find.byKey(pairingWardYesKey));
      await tester.pumpAndSettle();
      expect(grants, [formatTerm(const GStruct('input', [GInt(1), GList([]), GStruct('pair_link', [GString(_code)])]))]);
      expect(warded, isEmpty, reason: 'the ward is committed by the operating system, once the server answers');
      expect(find.byType(gna.QrView), findsNothing, reason: 'no second code to show');
      expect(find.byKey(pairingSaidKey), findsOneWidget);
    });

    testWidgets('a pairing code declined: nothing granted', (tester) async {
      final (bridge, grants) = _bridge();
      await show(tester, bridge, '$pairingAddressPrefix$_code', []);
      await tester.tap(find.byKey(pairingScanKey));
      await tester.pumpAndSettle();
      await tester.tap(find.text('Cancel'));
      await tester.pumpAndSettle();
      expect(grants, isEmpty);
    });

    testWidgets('a code used first by another phone: the person is told, in words', (tester) async {
      final (bridge, _) = _bridge();
      await show(tester, bridge, '$pairingAddressPrefix$_code', []);
      await tester.tap(find.byKey(pairingScanKey));
      await tester.pumpAndSettle();
      await tester.tap(find.byKey(pairingWardYesKey));
      await tester.pumpAndSettle();
      _tell(bridge, ['rejected(pair_link)']);
      await tester.pumpWidget(MaterialApp(
          home: Scaffold(
              body: SingleChildScrollView(
                  child: PhoneCode(me: _phone, bridge: bridge, scan: (_) async => null, onWard: (_) async {})))));
      await tester.pumpAndSettle();
      expect(find.textContaining('already used or has expired'), findsOneWidget);
    });

    testWidgets('the ward committed: a success animation plays on the phone', (tester) async {
      final (bridge, _) = _bridge();
      await show(tester, bridge, '$pairingAddressPrefix$_code', []);
      await tester.tap(find.byKey(pairingScanKey));
      await tester.pumpAndSettle();
      await tester.tap(find.byKey(pairingWardYesKey));
      await tester.pumpAndSettle();
      expect(find.byType(PairedTick), findsNothing);
      _tell(bridge, ['ward(w1w1)']);
      await tester.pumpWidget(MaterialApp(
          home: Scaffold(
              body: SingleChildScrollView(
                  child: PhoneCode(me: _phone, bridge: bridge, scan: (_) async => null, onWard: (_) async {})))));
      await tester.pumpAndSettle();
      expect(find.byType(PairedTick), findsOneWidget);
      expect(find.text('Paired: the browser is now your ward.'), findsOneWidget);
    });
  });

  group('the browser', () {
    Future<void> show(WidgetTester tester, Bridge bridge, BrowserSide side) => tester.pumpWidget(MaterialApp(
        home: Scaffold(body: SingleChildScrollView(child: BrowserCode(me: 'w1w1', side: side, bridge: bridge)))));

    testWidgets('Show a pairing code grants pairing_code; the code told is shown as a QR code', (tester) async {
      final acts = <String>[];
      final side = BrowserSide(MemoryGuardianKeeper(), (t) async => acts.add(formatTerm(t)));
      var (bridge, grants) = _bridge();
      await show(tester, bridge, side);
      await tester.tap(find.byKey(pairingShowCodeKey));
      await tester.pump();
      expect(grants, ['input(1, [], pairing_code)']);
      _tell(bridge, ['pairing_code("$pairingAddressPrefix$_code")']);
      await show(tester, bridge, side);
      await tester.pumpAndSettle();
      final qrs = tester.widgetList<gna.QrView>(find.byType(gna.QrView)).map((q) => q.data);
      expect(qrs, contains('$pairingAddressPrefix$_code'));
    });

    testWidgets('paired(G) told: G kept as the guardian, and no act sent, the operating system having sent it',
        (tester) async {
      final acts = <String>[];
      final keeper = MemoryGuardianKeeper();
      final side = BrowserSide(keeper, (t) async => acts.add(formatTerm(t)));
      final (bridge, _) = _bridge(told: ['pairing_code("$pairingAddressPrefix$_code")', 'paired($_phone)']);
      await show(tester, bridge, side);
      await tester.pumpAndSettle();
      expect(side.guardian, _phone);
      expect(keeper.read(), _phone);
      expect(acts, isEmpty);
      expect(find.text('Guardian: $_phone'), findsOneWidget);
      // Since 2026-12-26 (Dan): once scanned, the code is gone and a success animation plays.
      expect(find.byType(gna.QrView), findsNothing);
      expect(find.byType(PairedTick), findsOneWidget);
      expect(find.text('Paired with your phone'), findsOneWidget);
    });

    testWidgets('a new code made after pairing is shown again, the tick gone', (tester) async {
      final side = BrowserSide(MemoryGuardianKeeper(), (_) async {});
      final (bridge, _) = _bridge(told: [
        'pairing_code("$pairingAddressPrefix$_code")',
        'paired($_phone)',
        'pairing_code("${pairingAddressPrefix}20fedcba")'
      ]);
      await show(tester, bridge, side);
      await tester.pumpAndSettle();
      final qrs = tester.widgetList<gna.QrView>(find.byType(gna.QrView)).map((q) => q.data);
      expect(qrs, contains('${pairingAddressPrefix}20fedcba'));
      expect(find.byType(PairedTick), findsNothing);
    });
  });
}
