// A proposal another app hands Grassapp, the companion browser of
// udi-shapiro/Grassroots-Audit#271 (docs/superpowers/specs/
// 2026-12-11-companion-prototype-design.md, "The proposal" and "Grassapp
// side"): grassroots-propose://act?app=coins&act=pay&friend=<key>&amount=<n>.
//
// The tests: a proposal only fills the editor of Coins' open pay form and is
// never granted; a refused proposal fills nothing and shows one notice; no
// parameter of a proposal submits, approves or confirms; a later proposal
// replaces an earlier one on the screen; a proposal is held until Coins'
// request form is on the screen; and the person's own tap on the form's
// submit button grants exactly the pay(Friend, Amount) the form shows
// (lib/act_proposal.dart).
import 'package:flutter/material.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/act_proposal.dart';
import 'package:glp_multiagent/ui_runtime/bridge.dart';
import 'package:glp_multiagent/ui_runtime/construct_family.dart';
import 'package:glp_multiagent/ui_runtime/term.dart';

/// The request form of Coins, as the compiled coins agent draws it
/// (programs/currencies/coins/currency/coins_agent.glp:187).
const _requestForm = "input_box(menu([form(mint, [field('Amount', number)]), "
    "form(swap, [field('Friend', peer), field('GiveCoin', peer), field('GiveAmount', number), "
    "field('WantCoin', peer), field('WantAmount', number)]), "
    "form(pay, [field('Friend', peer), field('Amount', number)]), "
    "form(redeem, [field('Friend', peer), field('WantCoin', peer)])]))";

/// Two friends Coins has a conversation with, each shown on Coins' output as
/// opened(Q) (coins_agent.vglp, the conversation clause of serve), and a key
/// that is no friend's.  A key is 64 lowercase hex characters; one starts
/// with a digit, as keys do.
final _bob = '0b${'b0' * 31}';
final _carol = 'ca${'7e' * 31}';
final _stranger = 'dd' * 32;

/// The draws of Coins' screen: construct 0, its output, with the friends
/// opened, and construct 1, the request form at its question [].
String _output(List<String> friends) =>
    "draw(0, thread, output([${friends.map((f) => "opened('$f')").join(', ')}]))";
String _form(String at) =>
    'draw(1, $_requestForm, stream_request_r(input($at)))';

/// A bridge with Coins' output and request form drawn, and every grant made
/// on it.
(Bridge, List<String>) _bridge({bool form = true}) {
  final grants = <String>[];
  final bridge = Bridge(onGrant: (g) => grants.add(formatTerm(g)));
  expect(bridge.read(tryParseTerm(_output([_bob, _carol]))!), isTrue);
  if (form) expect(bridge.read(tryParseTerm(_form('[]'))!), isTrue);
  return (bridge, grants);
}

Uri _pay(String friend, String amount, [String extra = '']) => Uri.parse(
    'grassroots-propose://act?app=coins&act=pay&friend=$friend&amount=$amount$extra');

/// The request form drawn on the screen under the proposals' scope.
Future<void> _pumpForm(
    WidgetTester tester, Bridge bridge, ActProposals proposals) async {
  await tester.pumpWidget(MaterialApp(
      home: Scaffold(
          body: ActProposalScope(
              proposals: proposals,
              child: SingleChildScrollView(
                  child: ConstructView(
                      key: ObjectKey(bridge),
                      construct: bridge.construct(1)!,
                      grant: (p, r) => bridge.grant(1, p, r)))))));
  await tester.pump();
}

/// Whether the pay alternative of the request form is chosen.
bool _payChosen(WidgetTester tester) =>
    tester.widget<ChoiceChip>(find.widgetWithText(ChoiceChip, 'pay')).selected;

/// The text of the editor's field of [kind] at [at], or null where none is
/// drawn.
String? _field(WidgetTester tester, String kind, List<int> at) {
  final f = find.descendant(
      of: find.byKey(nodeKey(1, kind, at)), matching: find.byType(TextField));
  if (f.evaluate().isEmpty) return null;
  return tester.widget<TextField>(f).controller!.text;
}

void _expectEmpty(WidgetTester tester) {
  expect(_payChosen(tester), isFalse);
  expect(_field(tester, 'peer', const [1]), isNull);
  expect(_field(tester, 'number', const [2]), isNull);
}

void main() {
  group('reading a proposal', () {
    test('the one form is read', () {
      final r = readProposal(_pay(_bob, '5'));
      expect(r, isA<Proposed>());
      final p = (r as Proposed).proposal;
      expect(p.friend, _bob);
      expect(p.amount, 5);
    });

    test('another scheme is no proposal at all', () {
      for (final a in [
        'https://peoplesweb.org/i#abc',
        'grassroots-proposal://act?app=coins&act=pay&friend=$_bob&amount=5',
        'http://act?app=coins&act=pay&friend=$_bob&amount=5',
        '/',
      ]) {
        expect(readProposal(Uri.parse(a)), isNull, reason: a);
      }
    });

    test('submit, approve and confirm are ignored, and decide nothing', () {
      for (final extra in ['&submit=1', '&approve=yes', '&confirm=true']) {
        final r = readProposal(_pay(_bob, '5', extra));
        expect(r, isA<Proposed>(), reason: extra);
        expect((r as Proposed).proposal.amount, 5);
      }
    });
  });

  /// Every proposal the design refuses, other than a key no friend has,
  /// which is refused once the form's friends are known.
  final refused = <String, String>{
    'another host':
        'grassroots-propose://approve?app=coins&act=pay&friend=$_bob&amount=5',
    'another app': 'grassroots-propose://act?app=bonds&act=pay&friend=$_bob&amount=5',
    'another act': 'grassroots-propose://act?app=coins&act=mint&friend=$_bob&amount=5',
    'the act swap': 'grassroots-propose://act?app=coins&act=swap&friend=$_bob&amount=5',
    'no app': 'grassroots-propose://act?act=pay&friend=$_bob&amount=5',
    'no friend': 'grassroots-propose://act?app=coins&act=pay&amount=5',
    'no amount': 'grassroots-propose://act?app=coins&act=pay&friend=$_bob',
    'a key no friend has': _pay(_stranger, '5').toString(),
    'a name, not a key': _pay('bob', '5').toString(),
    'amount zero': _pay(_bob, '0').toString(),
    'amount negative': _pay(_bob, '-5').toString(),
    'amount not a number': _pay(_bob, 'five').toString(),
    'amount not an integer': _pay(_bob, '5.5').toString(),
    'amount with a sign': _pay(_bob, '%2B5').toString(),
    'amount empty': _pay(_bob, '').toString(),
    'amount huge': _pay(_bob, '99999999999999999999999999').toString(),
    'amount repeated': _pay(_bob, '5', '&amount=500').toString(),
    'friend repeated': _pay(_bob, '5', '&friend=$_carol').toString(),
    'app repeated': _pay(_bob, '5', '&app=coins').toString(),
    'act repeated': _pay(_bob, '5', '&act=pay').toString(),
    'an extra parameter repeated': _pay(_bob, '5', '&submit=1&submit=1').toString(),
    'a path': 'grassroots-propose://act/x?app=coins&act=pay&friend=$_bob&amount=5',
    'a port': 'grassroots-propose://act:1?app=coins&act=pay&friend=$_bob&amount=5',
    'a user': 'grassroots-propose://u@act?app=coins&act=pay&friend=$_bob&amount=5',
    'a fragment': '${_pay(_bob, '5')}#x',
  };

  group('a refused proposal fills nothing, grants nothing and shows one notice',
      () {
    for (final MapEntry(key: name, value: address) in refused.entries) {
      testWidgets(name, (tester) async {
        final (bridge, grants) = _bridge();
        final proposals = ActProposals()..deliver(bridge);
        await _pumpForm(tester, bridge, proposals);
        expect(proposals.handOver(Uri.parse(address)), isTrue);
        await tester.pump();
        _expectEmpty(tester);
        expect(grants, isEmpty);
        expect(find.byType(SnackBar), findsOneWidget);
        expect(find.byKey(proposalNoticeKey), findsOneWidget);
        expect(proposals.held, isNull);
      });
    }
  });

  testWidgets('another scheme is left to the invitation links: nothing filled',
      (tester) async {
    final (bridge, grants) = _bridge();
    final proposals = ActProposals()..deliver(bridge);
    await _pumpForm(tester, bridge, proposals);
    expect(
        proposals.handOver(Uri.parse(
            'grassroots-proposal://act?app=coins&act=pay&friend=$_bob&amount=5')),
        isFalse);
    expect(proposals.handOver(Uri.parse('https://peoplesweb.org/i#abc')), isFalse);
    expect(
        await proposals.didPushRouteInformation(
            RouteInformation(uri: Uri.parse('https://peoplesweb.org/i#abc'))),
        isFalse);
    await tester.pump();
    _expectEmpty(tester);
    expect(grants, isEmpty);
    expect(find.byType(SnackBar), findsNothing);
  });

  testWidgets('a proposal fills the pay form and grants nothing',
      (tester) async {
    final (bridge, grants) = _bridge();
    final proposals = ActProposals()..deliver(bridge);
    await _pumpForm(tester, bridge, proposals);
    _expectEmpty(tester);
    expect(
        await proposals.didPushRouteInformation(
            RouteInformation(uri: _pay(_bob, '5'))),
        isTrue);
    await tester.pump();
    expect(_payChosen(tester), isTrue);
    expect(_field(tester, 'peer', const [1]), _bob);
    expect(_field(tester, 'number', const [2]), '5');
    expect(grants, isEmpty);
    expect(find.byType(SnackBar), findsNothing);
    // However long the screen stays, nothing is granted.
    await tester.pumpAndSettle();
    expect(grants, isEmpty);
  });

  for (final extra in ['&submit=1', '&approve=yes', '&confirm=true']) {
    testWidgets('$extra fills the form and grants nothing', (tester) async {
      final (bridge, grants) = _bridge();
      final proposals = ActProposals()..deliver(bridge);
      await _pumpForm(tester, bridge, proposals);
      proposals.handOver(_pay(_bob, '5', extra));
      await tester.pumpAndSettle();
      expect(_field(tester, 'peer', const [1]), _bob);
      expect(_field(tester, 'number', const [2]), '5');
      expect(grants, isEmpty);
    });
  }

  testWidgets('a later proposal replaces an earlier one on the screen',
      (tester) async {
    final (bridge, grants) = _bridge();
    final proposals = ActProposals()..deliver(bridge);
    await _pumpForm(tester, bridge, proposals);
    proposals.handOver(_pay(_bob, '5'));
    await tester.pump();
    expect(_field(tester, 'peer', const [1]), _bob);
    proposals.handOver(_pay(_carol, '7'));
    await tester.pump();
    expect(_payChosen(tester), isTrue);
    expect(_field(tester, 'peer', const [1]), _carol);
    expect(_field(tester, 'number', const [2]), '7');
    expect(grants, isEmpty);
  });

  testWidgets('a refused proposal after a filled one empties the form',
      (tester) async {
    final (bridge, grants) = _bridge();
    final proposals = ActProposals()..deliver(bridge);
    await _pumpForm(tester, bridge, proposals);
    proposals.handOver(_pay(_bob, '5'));
    await tester.pump();
    expect(_field(tester, 'peer', const [1]), _bob);
    proposals.handOver(_pay(_stranger, '5'));
    await tester.pump();
    _expectEmpty(tester);
    expect(grants, isEmpty);
    expect(find.byType(SnackBar), findsOneWidget);
  });

  testWidgets(
      'the person\'s tap on the filled form grants exactly the pay it shows',
      (tester) async {
    final (bridge, grants) = _bridge();
    final proposals = ActProposals()..deliver(bridge);
    await _pumpForm(tester, bridge, proposals);
    proposals.handOver(_pay(_bob, '5'));
    await tester.pump();
    // The recipient swapped by a later proposal: the form shows carol, and
    // the person's tap pays carol what the form shows.
    proposals.handOver(_pay(_carol, '7'));
    await tester.pump();
    expect(grants, isEmpty);
    await tester.ensureVisible(find.byKey(submitKey(1, const [])));
    await tester.tap(find.byKey(submitKey(1, const [])));
    await tester.pump();
    expect(grants, [
      formatTerm(GStruct('input', [
        const GInt(1),
        const GList([]),
        GStruct('pay', [GAtom(_carol), const GInt(7)]),
      ])),
    ]);
  });

  testWidgets(
      'the filled form grants what the person\'s own typing grants',
      (tester) async {
    // The person chooses pay, types the friend and the amount, and submits.
    final (typedBridge, typedGrants) = _bridge();
    final none = ActProposals()..deliver(typedBridge);
    await _pumpForm(tester, typedBridge, none);
    await tester.tap(find.widgetWithText(ChoiceChip, 'pay'));
    await tester.pump();
    await tester.enterText(
        find.descendant(
            of: find.byKey(nodeKey(1, 'peer', const [1])),
            matching: find.byType(TextField)),
        _bob);
    await tester.enterText(
        find.descendant(
            of: find.byKey(nodeKey(1, 'number', const [2])),
            matching: find.byType(TextField)),
        '5');
    await tester.pump();
    await tester.ensureVisible(find.byKey(submitKey(1, const [])));
    await tester.tap(find.byKey(submitKey(1, const [])));
    await tester.pump();
    expect(typedGrants, hasLength(1));

    // The same pay proposed, and submitted by the person's tap.
    final (bridge, grants) = _bridge();
    final proposals = ActProposals()..deliver(bridge);
    await _pumpForm(tester, bridge, proposals);
    proposals.handOver(_pay(_bob, '5'));
    await tester.pump();
    await tester.ensureVisible(find.byKey(submitKey(1, const [])));
    await tester.tap(find.byKey(submitKey(1, const [])));
    await tester.pump();
    expect(grants, typedGrants);
  });

  testWidgets('a proposal is held until the request form is on the screen',
      (tester) async {
    // Coins not yet drawn at all: no bridge.
    final proposals = ActProposals()..deliver(null);
    expect(proposals.handOver(_pay(_bob, '5')), isTrue);
    expect(proposals.held, isNotNull);
    expect(proposals.fill.value, isNull);
    // Coins drawn, its output only: still held.
    final (bridge, grants) = _bridge(form: false);
    proposals.deliver(bridge);
    expect(proposals.held, isNotNull);
    expect(proposals.fill.value, isNull);
    // The request form drawn: the proposal fills it.
    bridge.read(tryParseTerm(_form('[]'))!);
    proposals.deliver(bridge);
    expect(proposals.held, isNull);
    await _pumpForm(tester, bridge, proposals);
    expect(_payChosen(tester), isTrue);
    expect(_field(tester, 'peer', const [1]), _bob);
    expect(_field(tester, 'number', const [2]), '5');
    expect(grants, isEmpty);
  });

  testWidgets('a held proposal for a key no friend has is refused once read',
      (tester) async {
    final proposals = ActProposals()..deliver(null);
    proposals.handOver(_pay(_stranger, '5'));
    expect(proposals.held, isNotNull);
    final (bridge, grants) = _bridge();
    await _pumpForm(tester, bridge, proposals);
    proposals.deliver(bridge);
    await tester.pump();
    expect(proposals.held, isNull);
    _expectEmpty(tester);
    expect(grants, isEmpty);
    expect(find.byType(SnackBar), findsOneWidget);
  });

  testWidgets('once the question is answered, the fill is withdrawn',
      (tester) async {
    final (bridge, grants) = _bridge();
    final proposals = ActProposals()..deliver(bridge);
    await _pumpForm(tester, bridge, proposals);
    proposals.handOver(_pay(_bob, '5'));
    await tester.pump();
    await tester.ensureVisible(find.byKey(submitKey(1, const [])));
    await tester.tap(find.byKey(submitKey(1, const [])));
    await tester.pump();
    expect(grants, hasLength(1));
    // The program draws the stream's next question; the proposal shown at the
    // answered one is not carried to it.
    bridge.read(tryParseTerm(_form('[2]'))!);
    proposals.deliver(bridge);
    expect(proposals.fill.value, isNull);
    await _pumpForm(tester, bridge, proposals);
    expect(_field(tester, 'peer', const [2, 1]), isNull);
    expect(grants, hasLength(1));
  });
}
