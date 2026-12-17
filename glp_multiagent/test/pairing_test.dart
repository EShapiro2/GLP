// The pairing of a browser and its guardian's phone in the apps.  The browser
// design, docs/superpowers/specs/2026-12-11-vouched-browser-design.md,
// "Pairing (Enter)", verbatim:
//
//   1. The browser shows its key as a QR code and as text.
//   2. Alice's phone scans it and shows her own code, which the browser
//      scans.  This is the same exchange as GNA's demo.
//   3. Alice confirms "make this browser my ward".
//   4. GnW Enter commits: Alice's agent writes `ward(W)` and `known(W)`.
//   5. The browser stores Alice as its guardian, in local storage.
//   6. The channel is made by the smaller key, as for any person known.
//
// My reading, not the spec's text: the browser tells its agent guardian(G),
// and its agent writes guardian(G) and then known(G) to the operating system,
// for 6 (lib/pairing.dart; the REPL checks "SG side" in
// test/run_all_tests.sh).
//
// The tests: the browser shows its key as a QR code and as text; the guardian
// it is given, by the phone's code, is kept, and told the agent again after a
// reload, with browser before it; the phone shows its own key as a QR code
// and as text, and a browser's code it scans is, once the person confirms,
// home's request Make this browser my ward (lib/pairing.dart).
import 'package:flutter/material.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/pairing.dart';
import 'package:glp_multiagent/ui_runtime/bridge.dart';
import 'package:glp_multiagent/ui_runtime/term.dart';
import 'package:grassroots_networking/connect_codes.dart' as gna;

/// The browser's key and the phone's, 64 lowercase hex digits each.
final String _browser = 'c3' * 32;
final String _phone = 'b2' * 32;

/// Home's request form, as programs/social/graph/core/home.glp draws it.
const _requestForm = "input_box(menu([form(trust, [field('CompilerKey', peer)]), "
    "form(install, [field('AppName', text), field('Artefact', text)]), "
    "form(install_any, [field('AppName', text), field('Artefact', text)]), "
    "form(invite, [field('AppName', text), field('Friend', peer)]), "
    "button(open_place), button(close_place), button(invite_link), "
    "form(open_link, [field('Link', text)]), "
    "form(list, [field('Email', text), field('Name', text)]), "
    "form(list_unlisted, [field('Email', text), field('Name', text)]), "
    "button(unlist), form(acquaint, [field('Person', peer)]), "
    "form(make_this_browser_my_ward, [field('Browser', peer)])]))";

/// The text of the [SelectableText] keyed [k].
String _selectable(WidgetTester tester, Key k) => tester.widget<SelectableText>(find.byKey(k)).data ?? '';

Future<void> _show(WidgetTester tester, Widget w) async {
  await tester.pumpWidget(MaterialApp(home: Scaffold(body: SingleChildScrollView(child: w))));
  await tester.pumpAndSettle();
}

void main() {
  testWidgets('the browser shows its code, its key as a QR code and as text', (tester) async {
    final side = BrowserSide(MemoryGuardianKeeper(), (_) async {});
    await _show(tester, BrowserCode(me: _browser, side: side));
    expect(find.byType(gna.QrView), findsOneWidget);
    expect(tester.widget<gna.QrView>(find.byType(gna.QrView)).data, _browser);
    expect(_selectable(tester, pairingCodeKey), _browser);
    expect(tester.widget<Text>(find.byKey(pairingGuardianKey)).data, 'No guardian yet');
  });

  testWidgets('the guardian, given by the phone\'s code, is restored after a reload', (tester) async {
    final kept = MemoryGuardianKeeper();
    final acts = <String>[];
    final side = BrowserSide(kept, (t) async => acts.add(formatTerm(t)));
    await side.start();
    expect(acts, ['browser'], reason: 'the browser tells its agent its side at start, no guardian yet');
    await _show(tester, BrowserCode(me: _browser, side: side));

    // Not a key: nothing is kept, nothing told.
    await tester.tap(find.byKey(pairingPasteKey));
    await tester.pumpAndSettle();
    await tester.enterText(find.byType(TextField), 'not a key');
    await tester.tap(find.text('Use'));
    await tester.pumpAndSettle();
    expect(acts, ['browser']);
    expect(kept.read(), isNull);

    // The phone's code, pasted: its key the guardian, kept and told.
    await tester.tap(find.byKey(pairingPasteKey));
    await tester.pumpAndSettle();
    await tester.enterText(find.byType(TextField), ' $_phone\n');
    await tester.tap(find.text('Use'));
    await tester.pumpAndSettle();
    expect(acts, ['browser', 'guardian($_phone)']);
    expect(kept.read(), _phone);
    expect(tester.widget<Text>(find.byKey(pairingGuardianKey)).data, 'Guardian: $_phone');

    // The page reloaded: a new side over what the browser kept.
    final again = <String>[];
    final reloaded = BrowserSide(kept, (t) async => again.add(formatTerm(t)));
    expect(reloaded.guardian, _phone);
    await reloaded.start();
    expect(again, ['browser', 'guardian($_phone)'],
        reason: 'at each start the browser tells its side, then the guardian it keeps');
    await tester.pumpWidget(MaterialApp(
        home: Scaffold(body: SingleChildScrollView(child: BrowserCode(key: UniqueKey(), me: _browser, side: reloaded)))));
    await tester.pumpAndSettle();
    expect(tester.widget<Text>(find.byKey(pairingGuardianKey)).data, 'Guardian: $_phone');
  });

  testWidgets('the phone shows its own code, and a browser\'s code scanned and confirmed is its ward', (tester) async {
    final warded = <String>[];
    await _show(
        tester,
        PhoneCode(
          me: _phone,
          scan: (_) async => _browser,
          onWard: (b) async => warded.add(b),
        ));
    expect(tester.widget<gna.QrView>(find.byType(gna.QrView)).data, _phone);
    expect(_selectable(tester, pairingCodeKey), _phone);
    await tester.tap(find.byKey(pairingScanKey));
    await tester.pumpAndSettle();
    expect(find.text('Make this browser my ward'), findsOneWidget);
    expect(find.text(_browser), findsOneWidget);
    await tester.tap(find.byKey(pairingWardYesKey));
    await tester.pumpAndSettle();
    expect(warded, [_browser]);
  });

  testWidgets('a phone\'s scan of what is not a key, or a ward not confirmed, is no act', (tester) async {
    final warded = <String>[];
    var scanned = 'not a key';
    await _show(
        tester,
        PhoneCode(
          me: _phone,
          scan: (_) async => scanned,
          onWard: (b) async => warded.add(b),
        ));
    await tester.tap(find.byKey(pairingScanKey));
    await tester.pumpAndSettle();
    expect(find.text('Make this browser my ward'), findsNothing);
    scanned = _browser;
    await tester.tap(find.byKey(pairingScanKey));
    await tester.pumpAndSettle();
    await tester.tap(find.text('Cancel'));
    await tester.pumpAndSettle();
    expect(warded, isEmpty);
  });

  test('the ward act is home\'s request Make this browser my ward, the browser\'s key in its field', () {
    final grants = <String>[];
    final bridge = Bridge(onGrant: (g) => grants.add(formatTerm(g)));
    expect(bridge.read(tryParseTerm('draw(4, $_requestForm, stream_request_r(input([])))')!), isTrue);
    final g = wardGrant(bridge, _browser);
    expect(g, isNotNull);
    final (id, path, raw) = g!;
    expect(id, 4);
    expect(formatTerm(path), '[]');
    expect(formatTerm(raw), 'make_this_browser_my_ward($_browser)');
    expect(wardGrant(Bridge(onGrant: (_) {}), _browser), isNull, reason: 'no request form open, no grant');
  });
}
