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
//
// Since the device test of the vouched browser failed at pairing (Task 10b;
// phones/plays/p4-vouched-browser.md): the codes are GNA's demo's connection
// codes (networking/lib/connect_codes.dart), `gna1:` and JSON, and carry what
// GNA's demo codes carry, the key and the WebRTC card, each side handing the
// card it reads to its networking layer as GNA's demo does
// (networking/lib/main_web.dart, _usePhoneCode; connect_browser_screen.dart):
// the browser's code carries its card once it has read the phone's; the
// phone's code read by the browser hands its card to the browser's layer; and
// the browser's code read by the phone does the same on the phone's side.  A
// bare key typed is still taken as a code that carries the key alone.
import 'package:flutter/material.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/pairing.dart';
import 'package:glp_runtime/multiagent/glp_network.dart';
import 'package:glp_multiagent/ui_runtime/bridge.dart';
import 'package:glp_multiagent/ui_runtime/term.dart';
import 'package:grassroots_networking/connect_codes.dart' as gna;

/// The browser's key and the phone's, 64 lowercase hex digits each.
final String _browser = 'c3' * 32;
final String _phone = 'b2' * 32;

/// The code that carries [key] alone, and the code that carries [key] and [card], in GNA's format.
String _code(String key, [String? card]) => gna.ConnectCode(key: key, card: card).encode();

/// The cards the fake layers make: the browser's toward the phone, and the phone's toward the browser.
const _browserCard = 'card-of-the-browser';
const _phoneCard = 'card-of-the-phone';

/// A networking layer that records what the pairing hands it, in order: a peer declared known, a card made
/// toward a peer (the card it returns is [card]), and a peer's card punched.  Nothing else of it is used.
class _Layer implements GlpNetwork {
  final String card;
  final List<String> calls = [];
  _Layer(this.card);

  @override
  void putKnownPeer(PubKey pk) => calls.add('known ${pk.hex}');

  @override
  Future<String> webRtcCard(PubKey pk) async {
    calls.add('card ${pk.hex}');
    return card;
  }

  @override
  Future<void> punchWebRtc(PubKey pk, String card) async => calls.add('punch ${pk.hex} $card');

  @override
  dynamic noSuchMethod(Invocation invocation) => super.noSuchMethod(invocation);
}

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
    expect(tester.widget<gna.QrView>(find.byType(gna.QrView)).data, _code(_browser));
    expect(_selectable(tester, pairingCodeKey), _code(_browser));
    expect(gna.ConnectCode.decode(_selectable(tester, pairingCodeKey))?.key, _browser);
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
    // Since Task 10b's fix round 1: no code before the phone has read a browser's (Was: the phone's key
    // shown, in GNA's format, `_code(_phone)`, as QR and as text).
    expect(find.byType(gna.QrView), findsNothing);
    expect(find.byKey(pairingCodeKey), findsNothing);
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

  // Task 10b's fix round 1 (review I1): a code with the phone's key and no card, scanned by the browser,
  // would pair the two with no path; so, as spec step 2's order ("Alice's phone scans it and shows her own
  // code") and GNA's phone have it, the phone shows no code until it has read a browser's.
  testWidgets('the phone shows no scannable code before it has read a browser\'s code', (tester) async {
    final layer = _Layer(_phoneCard);
    await _show(
        tester,
        PhoneCode(
          me: _phone,
          network: layer,
          scan: (_) async => _browser,
          onWard: (_) async {},
        ));
    expect(find.byType(gna.QrView), findsNothing, reason: 'no QR code to scan before a browser\'s code is read');
    expect(find.byKey(pairingCodeKey), findsNothing);
    expect(find.textContaining(_phone), findsNothing, reason: 'the phone\'s key is not shown as a code either');
    expect(find.byKey(pairingScanKey), findsOneWidget);
    expect(find.byKey(pairingPasteKey), findsOneWidget);

    // A bare key typed (scanned here) is still a browser's code; once confirmed, the phone shows its code with
    // its card.
    await tester.tap(find.byKey(pairingScanKey));
    await tester.pumpAndSettle();
    await tester.tap(find.byKey(pairingWardYesKey));
    await tester.pumpAndSettle();
    expect(tester.widget<gna.QrView>(find.byType(gna.QrView)).data, _code(_phone, _phoneCard));
  });

  testWidgets('the browser\'s code carries its card once the phone\'s code, pasted, hands the phone\'s card to '
      'its layer', (tester) async {
    final kept = MemoryGuardianKeeper();
    final acts = <String>[];
    final layer = _Layer(_browserCard);
    final side = BrowserSide(kept, (t) async => acts.add(formatTerm(t)), network: layer);
    await _show(tester, BrowserCode(me: _browser, side: side));
    expect(gna.ConnectCode.decode(_selectable(tester, pairingCodeKey))?.card, isNull,
        reason: 'before the phone\'s code, the browser\'s code carries its key alone');

    await tester.tap(find.byKey(pairingPasteKey));
    await tester.pumpAndSettle();
    await tester.enterText(find.byType(TextField), _code(_phone, _phoneCard));
    await tester.tap(find.text('Use'));
    await tester.pumpAndSettle();

    expect(layer.calls, ['known $_phone', 'card $_phone', 'punch $_phone $_phoneCard'],
        reason: 'as GNA\'s demo: the phone declared known, the browser\'s card toward it made, the phone\'s punched');
    expect(acts, ['guardian($_phone)']);
    expect(kept.read(), _phone);
    expect(tester.widget<Text>(find.byKey(pairingGuardianKey)).data, 'Guardian: $_phone');
    final shown = gna.ConnectCode.decode(_selectable(tester, pairingCodeKey));
    expect(shown?.key, _browser);
    expect(shown?.card, _browserCard, reason: 'the browser\'s code now carries its card, for the phone to read');
    expect(tester.widget<gna.QrView>(find.byType(gna.QrView)).data, _code(_browser, _browserCard));
  });

  testWidgets('a bare key typed in the browser is still the guardian\'s code, and hands its layer nothing',
      (tester) async {
    final kept = MemoryGuardianKeeper();
    final layer = _Layer(_browserCard);
    final side = BrowserSide(kept, (_) async {}, network: layer);
    await _show(tester, BrowserCode(me: _browser, side: side));
    await tester.tap(find.byKey(pairingPasteKey));
    await tester.pumpAndSettle();
    await tester.enterText(find.byType(TextField), _phone);
    await tester.tap(find.text('Use'));
    await tester.pumpAndSettle();
    expect(kept.read(), _phone);
    expect(layer.calls, isEmpty, reason: 'a code with no card gives the layer no card to punch');
    expect(gna.ConnectCode.decode(_selectable(tester, pairingCodeKey))?.card, isNull);
  });

  testWidgets('the phone, reading a browser\'s code, shows its card, and the browser\'s next code hands the '
      'browser\'s card to its layer', (tester) async {
    final warded = <String>[];
    final layer = _Layer(_phoneCard);
    var scanned = _code(_browser);
    await _show(
        tester,
        PhoneCode(
          me: _phone,
          network: layer,
          scan: (_) async => scanned,
          onWard: (b) async => warded.add(b),
        ));
    await tester.tap(find.byKey(pairingScanKey));
    await tester.pumpAndSettle();
    expect(find.text('Make this browser my ward'), findsOneWidget);
    await tester.tap(find.byKey(pairingWardYesKey));
    await tester.pumpAndSettle();
    expect(warded, [_browser]);
    expect(layer.calls, ['known $_browser', 'card $_browser'],
        reason: 'as GNA\'s demo: the browser declared known, and the phone\'s card toward it made');
    final shown = gna.ConnectCode.decode(_selectable(tester, pairingCodeKey));
    expect(shown?.key, _phone);
    expect(shown?.card, _phoneCard, reason: 'the phone\'s code now carries its card, for the browser to read');

    // Another browser's carded code: not this browser's next code, nothing punched.
    scanned = _code('d4' * 32, _browserCard);
    await tester.tap(find.byKey(pairingScanKey));
    await tester.pumpAndSettle();
    expect(layer.calls, hasLength(2));

    // The browser's next code, pasted: its card handed to the phone's layer, with no second confirmation.
    await tester.tap(find.byKey(pairingPasteKey));
    await tester.pumpAndSettle();
    await tester.enterText(find.byType(TextField), _code(_browser, _browserCard));
    await tester.tap(find.text('Use'));
    await tester.pumpAndSettle();
    expect(find.text('Make this browser my ward'), findsNothing);
    expect(warded, [_browser]);
    expect(layer.calls, ['known $_browser', 'card $_browser', 'punch $_browser $_browserCard']);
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
