// The forms of a Sphere App (lib/sphere_screen.dart) for a motion of an
// organisation, its bylaws, the quiet hours, a freedom and a day, and the
// terms that they send, which are those that the program reads (organisation.glp,
// quiet_hours.glp, `motion_term` of the compiled app).
import 'dart:convert';
import 'dart:io';

import 'package:crypto/crypto.dart';
import 'package:flutter/material.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/chess_board.dart';
import 'package:glp_multiagent/sphere_host.dart';
import 'package:glp_multiagent/sphere_screen.dart';
import 'package:glp_multiagent/ui_runtime/term.dart';

import 'fixture_term.dart';

final _me = 'a' * 64, _will = 'b' * 64;
String _hash(String s) => '${sha256.convert(utf8.encode(s))}';

const _motions = "[motion(to_do, [word('do '), hole(1)], "
    "[fld(text, value, text)]), "
    "motion(to_have_bylaws, [word('have the bylaws '), hole(1)], "
    "[fld(text, value, text)]), "
    "motion(to_appoint, [word('appoint '), hole(1), word(' in the role '), "
    "hole(2)], [fld(person, agent, person), fld(role, value, role)])]";

const _none = 'none, none, none, none, none, none, none, none, none, none, '
    'none, none, none, none, none';

/// Opens the form of a button with [fields], runs [fill], taps the button, and
/// gives the values that it sends.
Future<String> _sent(
    WidgetTester t, String fields, Future<void> Function() fill,
    {String store = '[]', String shown = '[]'}) async {
  final sent = <String>[];
  final v = SphereView(
      me: _me,
      sphere: SphereFile.parse(
          File('../programs/spheres/childhood/sphere.txt').readAsStringSync()),
      send: (act) async => sent.add(formatTerm(act)));
  v.handle(GStruct('screens', [
    fixtureTerm("screen(yes, $store, [button(c, b, 'Propose', $shown, $fields)], "
        "[], [], [], [], $_motions, [named('$_will', 'Will')], [], [], "
        "menus([], ['$_will'], ['${'c' * 64}']))")
  ]));
  t.view.physicalSize = const Size(412, 915);
  t.view.devicePixelRatio = 1;
  addTearDown(t.view.reset);
  await t.pumpWidget(MaterialApp(
      home: Scaffold(
          body: Builder(
              builder: (context) => TextButton(
                  onPressed: () => pressOne(context, v, v.screen!.buttons),
                  child: const Text('open'))))));
  await t.tap(find.text('open'));
  await t.pumpAndSettle();
  FilledButton go() => t.widget<FilledButton>(find.byKey(const Key('send')));
  expect(go().onPressed, isNull);
  await fill();
  await t.pumpAndSettle();
  expect(go().onPressed, isNotNull);
  await t.tap(find.byKey(const Key('send')));
  await t.pumpAndSettle();
  return sent.single;
}

/// The first position of chess (chess.glp, first_pos).
final _first = 'pos([14, 12, 13, 15, 16, 13, 12, 14, '
    '${'11, ' * 8}${'0, ' * 32}${'21, ' * 8}'
    '24, 22, 23, 25, 26, 23, 22, 24], 1, cas(1, 1, 1, 1), -1, 0, [], 0)';

/// The act of the button with [values].
String _act(String values) =>
    formatTerm(fixtureTerm('presses(b, [], [$values])'));

void main() {
  testWidgets('a motion is picked by its words, and names an agent by a hash',
      (t) async {
    expect(
        await _sent(t, '[fld(act, value, motion)]', () async {
          expect(find.text('appoint ... in the role ...'), findsOneWidget);
          await t.tap(find.byKey(const Key('motion to_appoint')));
          await t.pumpAndSettle();
          await t.tap(find.text('Will'));
          await t.pumpAndSettle();
          await t.ensureVisible(find.text('📚 Teacher'));
          await t.tap(find.text('📚 Teacher'));
        }),
        _act("to_appoint('${_hash(_will)}', 'Teacher')"));
  });

  testWidgets('a motion of the state is offered by its words', (t) async {
    expect(
        await _sent(t, '[fld(act, value, motion)]', () async {
          await t.tap(find.text('appoint Will in the role teacher'));
        },
            store: "[rel(motion_of, [[o, "
                "to_appoint('${_hash(_will)}', teacher)]])]"),
        _act("to_appoint('${_hash(_will)}', teacher)"));
  });

  testWidgets('bylaws: the purpose, and any officer decides', (t) async {
    const b = "bylaws('to teach', rule(other, officer, any), $_none)";
    expect(
        await _sent(
            t,
            '[fld(organisation, created, organisation), '
            'fld(bylaws, value, text), fld(role, value, role)]', () async {
          expect(find.text('Any officer decides'), findsOneWidget);
          await t.enterText(
              find.byKey(const Key('field organisation')), 'The School');
          await t.enterText(find.byKey(const Key('field bylaws')), 'to teach');
          await t.ensureVisible(find.text('🏫 Head'));
          await t.tap(find.text('🏫 Head'));
        }),
        _act("'The School', $b, 'Head'"));
    expect(
        await _sent(t, '[fld(amendment, value, motion)]', () async {
          await t.tap(find.byKey(const Key('motion to_have_bylaws')));
          await t.pumpAndSettle();
          await t.enterText(
              find.byKey(const Key('field to_have_bylaws 1 text')), 'to teach');
        }),
        _act('to_have_bylaws($b)'));
    final v = SphereView(me: _me, send: (_) async {});
    expect(v.show(fixtureTerm(b)), 'to teach (Any officer decides)');
  });

  testWidgets('a freedom is one of three', (t) async {
    expect(
        await _sent(t, '[fld(freedom, value, freedom)]',
            () => t.tap(find.text('🤝 Friendships'))),
        _act("'Friendships'"));
  });

  testWidgets('the hours are two times of day', (t) async {
    final hours = await _sent(t, '[fld(hours, value, hours)]', () async {
      for (final w in ['from', 'to']) {
        await t.tap(find.byKey(Key('field hours $w')));
        await t.pumpAndSettle();
        await t.tap(find.text('OK'));
        await t.pumpAndSettle();
      }
    });
    final z = (7 * 60 - DateTime.now().timeZoneOffset.inMinutes) % 1440;
    expect(hours, _act('hours($z, $z)'));
  });

  testWidgets('a day is counted from 1970-01-01', (t) async {
    final now = DateTime.now();
    expect(
        await _sent(t, '[fld(day, value, date)]', () async {
          await t.tap(find.byKey(const Key('field day')));
          await t.pumpAndSettle();
          await t.tap(find.text('OK'));
        }),
        _act('${dayNumber(now)}'));
    expect(dayNumber(DateTime(1970, 1, 2, 23)), 1);
  });

  testWidgets('a move is picked on the board', (t) async {
    expect(
        await _sent(t, '[fld(next, value, position)]', () async {
          // The pawn before the king, from e2 to e4: white is below.
          final board = t.getRect(find.byType(ChessBoard));
          final squares = t.getRect(find.descendant(
              of: find.byType(ChessBoard), matching: find.byType(AspectRatio)));
          expect(board.width, lessThanOrEqualTo(412));
          Offset at(int file, int rank) =>
              squares.topLeft +
              Offset((file + .5) * squares.width / 8,
                  (7.5 - rank) * squares.height / 8);
          await t.tapAt(at(4, 1));
          await t.pump();
          await t.tapAt(at(4, 3));
        }, shown: "[named('Board', '$_first')]"),
        formatTerm(fixtureTerm("presses(b, ['$_first'], "
            "[picked('$_first', move(12, 28, 0))])")));
    final v = SphereView(me: _me, send: (_) async {});
    expect(v.show(GAtom(_first)), '♟️');
  });

  test('hours are kept in UTC and shown by the clock of the phone', () {
    const zone = Duration(hours: 2);
    final h = hoursTerm(20 * 60, 60, zone: zone);
    expect(formatTerm(h), formatTerm(fixtureTerm('hours(1080, 1380)')));
    expect(hoursOf(h, zone: zone), (20 * 60, 60));
  });
}
