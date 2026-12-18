// Since Task 10c (2026-12-18): befriending a browser by an invitation link,
// shown and scanned as a QR code or pasted, on a phone and in a browser alike
// (docs/superpowers/specs/2026-12-11-vouched-browser-design.md, "Meeting and
// befriending", "Befriending a browser by link or QR code": Dan, 2026-12-18,
// "browsers should be befriended thru qr codes or invite links that contain
// also the webrtc card and whats needed to connect. Build it.").
//
// The tests: the link the person was last told, as its web address, is read
// off the output thread; Invite by link is home's button; a link scanned or
// pasted, as its address, percent-encoded or not, or as its text, is opened
// by home's form Open link, as invitation_link.dart opens a tapped address;
// and the widget shows the address as a QR code and as text, and grants the
// two acts (lib/invitation_code.dart).
import 'package:flutter/material.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/invitation_code.dart';
import 'package:glp_multiagent/ui_runtime/bridge.dart';
import 'package:glp_multiagent/ui_runtime/term.dart';
import 'package:grassroots_networking/connect_codes.dart' as gna;

/// Home's request form, as invitation_link_test.dart has it.
const _requestForm = "input_box(menu([form(trust, [field('CompilerKey', peer)]), "
    "form(install, [field('AppName', text), field('Artefact', text)]), "
    "form(invite, [field('AppName', text), field('Friend', peer)]), "
    "button(open_place), "
    "button(close_place), "
    "button(invite_link), "
    "form(open_link, [field('Link', text)]), "
    "form(list, [field('Email', text), field('Name', text)]), "
    "form(list_unlisted, [field('Email', text), field('Name', text)]), "
    "button(unlist)]))";

/// A link's text, with the characters a term's text carries.
const _link = "signed(invitation('ab12', 'cd34', '10.0.0.1:4433', 7, 1762905600), 'ef56')";
const _later = "signed(invitation('ab12', 'cd34', '10.0.0.1:4433', 8, 1762909200), 'ef57')";

/// The address the person is told, as core/self.glp's notice/5 writes it:
/// https://peoplesweb.org/i# and the link's text, not percent-encoded.
String _told(String link) => 'https://peoplesweb.org/i#$link';

/// A term's text of [s], a double-quoted string, which the screen's term reader takes with no escape
/// (ui_runtime/term.dart, `_string`); the link's text has single quotes and no double one.
String _q(String s) => '"$s"';

/// A bridge with home's request form open as construct 1 and, where [told]
/// is given, the output thread, construct 0, with the invitations told, and
/// every grant it returns.
(Bridge, List<String>) _bridge({List<String> told = const []}) {
  final grants = <String>[];
  final bridge = Bridge(onGrant: (g) => grants.add(formatTerm(g)));
  final form = tryParseTerm('draw(1, $_requestForm, stream_request_r(input([])))');
  expect(form, isNotNull);
  expect(bridge.read(form!), isTrue);
  if (told.isNotEmpty) {
    final items = [for (final l in told) 'msg(agent, person, invitation(${_q(_told(l))}))'].join(', ');
    final thread = tryParseTerm(
        'draw(0, thread(form(msg, [field(\'Constant\', shown), field(\'Constant\', shown), field(\'NoticeContent\', shown)])), '
        'output([msg(agent, person, known(bob)), $items]))');
    expect(thread, isNotNull);
    expect(bridge.read(thread!), isTrue);
  }
  return (bridge, grants);
}

void main() {
  group('reading', () {
    test('the link last told, off the output thread', () {
      expect(toldInvitation(_bridge().$1), isNull);
      expect(toldInvitation(_bridge(told: [_link]).$1), _link);
      expect(toldInvitation(_bridge(told: [_link, _later]).$1), _later);
    });

    test('a link scanned or pasted: its address, encoded or not, or its text', () {
      expect(linkOfText('https://peoplesweb.org/i#${Uri.encodeComponent(_link)}'), _link);
      expect(linkOfText(_told(_link)), _link);
      expect(linkOfText('  $_link\n'), _link);
      expect(linkOfText('https://example.org/i#abc'), isNull);
      expect(linkOfText('hello'), isNull);
      expect(linkOfText(''), isNull);
    });

    test('the address shown is percent-encoded, so that a phone opens it', () {
      final a = invitationAddress(_link);
      expect(a, 'https://peoplesweb.org/i#${Uri.encodeComponent(_link)}');
      expect(linkOfText(a), _link);
    });
  });

  group('acts', () {
    test('Invite by link is home\'s button', () {
      final (bridge, grants) = _bridge();
      final g = inviteLinkGrant(bridge);
      expect(g, isNotNull);
      final (id, path, raw) = g!;
      bridge.grant(id, path, raw);
      expect(grants, ['input(1, [], invite_link)']);
    });

    test('no request form, no act', () {
      expect(inviteLinkGrant(Bridge(onGrant: (_) {})), isNull);
    });
  });

  group('the widget', () {
    Future<void> show(WidgetTester tester, Bridge bridge, {String? scanned, String? pasted}) =>
        tester.pumpWidget(MaterialApp(
            home: Scaffold(
                body: SingleChildScrollView(
                    child: InvitationCode(
          bridge: bridge,
          scan: (_) async => scanned,
          paste: (_) async => pasted,
        )))));

    testWidgets('before a link: the button that makes one, and no code', (tester) async {
      final (bridge, grants) = _bridge();
      await show(tester, bridge);
      expect(find.byType(gna.QrView), findsNothing);
      await tester.tap(find.byKey(invitationMakeKey));
      await tester.pump();
      expect(grants, ['input(1, [], invite_link)']);
    });

    testWidgets('a link told: its address as a QR code and as text', (tester) async {
      final (bridge, _) = _bridge(told: [_link]);
      await show(tester, bridge);
      final qr = tester.widget<gna.QrView>(find.byType(gna.QrView));
      expect(qr.data, invitationAddress(_link));
      expect(find.byKey(invitationAddressKey), findsOneWidget);
      expect((tester.widget<SelectableText>(find.byKey(invitationAddressKey))).data, invitationAddress(_link));
    });

    testWidgets('a link scanned is opened by home\'s form Open link', (tester) async {
      final (bridge, grants) = _bridge();
      await show(tester, bridge, scanned: invitationAddress(_link));
      await tester.tap(find.byKey(invitationScanKey));
      await tester.pump();
      expect(grants, [formatTerm(const GStruct('input', [GInt(1), GList([]), GStruct('open_link', [GString(_link)])]))]);
    });

    testWidgets('a link pasted as its text is opened the same way', (tester) async {
      final (bridge, grants) = _bridge();
      await show(tester, bridge, pasted: _link);
      await tester.tap(find.byKey(invitationPasteKey));
      await tester.pump();
      expect(grants, [formatTerm(const GStruct('input', [GInt(1), GList([]), GStruct('open_link', [GString(_link)])]))]);
    });

    testWidgets('anything else pasted is refused, and nothing granted', (tester) async {
      final (bridge, grants) = _bridge();
      await show(tester, bridge, pasted: 'hello');
      await tester.tap(find.byKey(invitationPasteKey));
      await tester.pump();
      expect(grants, isEmpty);
      expect(find.text('That is not an invitation link.'), findsOneWidget);
    });
  });
}
