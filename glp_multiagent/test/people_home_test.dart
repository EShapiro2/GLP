// Each person's status on Home (the browser design, "Screens", "Each
// person's status", 2026-12-19): home's output, drawn by people_home, lists
// each person once by the latest status the agent wrote, status(K, R, M, L,
// V), and the Link reads the networking layer's sessions first
// (lib/ui_runtime/peer_sessions.dart): no session, Not connected; a session
// and the GLP link open, Connected; a session and no link, Reachable, no
// link.  Each change waits on the event it tests, a Completer the
// PeerSessions listener completes, with timeout: Timeout.none.
import 'dart:async';

import 'package:flutter/material.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/ui_runtime/bridge.dart';
import 'package:glp_multiagent/ui_runtime/construct_family.dart';
import 'package:glp_multiagent/ui_runtime/peer_sessions.dart';
import 'package:glp_multiagent/ui_runtime/people_home.dart';
import 'package:glp_multiagent/ui_runtime/term.dart';

GTerm _status(String k, String r, GTerm m, String l, String v) =>
    GStruct('status', [GAtom(k), GAtom(r), m, GAtom(l), GAtom(v)]);

const GTerm _unmarked = GAtom('unmarked');
GTerm _vouchedBy(String g) => GStruct('marked', [
      GStruct('vouched', [GAtom(g)])
    ]);
const GTerm _unvouched = GStruct('marked', [GAtom('nobody')]);

GTerm _notice(String text) =>
    GStruct('msg', [GAtom('agent'), GAtom('person'), GAtom(text)]);

/// Home's output widget, named(people_home, thread(shown)).
const GTerm _widget = GStruct('named', [
  GAtom(peopleHomeName),
  GStruct('thread', [GAtom('shown')])
]);

Widget _home(PeerSessions sessions, List<GTerm> output) => MaterialApp(
      home: Scaffold(
        body: PeerSessionsScope(
          sessions: sessions,
          child: ConstructView(
            construct: OpenConstruct(0, _widget, GList(output)),
            grant: (_, __) {},
          ),
        ),
      ),
    );

String _row(WidgetTester tester, String k) =>
    tester.widget<Text>(find.descendant(
        of: find.byKey(personRowKey(0, k)), matching: find.byType(Text))).data!;

/// A change to [sessions] made by [change], awaited by the listener's
/// Completer.
Future<void> _changed(PeerSessions sessions, void Function() change) {
  final done = Completer<void>();
  void listener() {
    if (!done.isCompleted) done.complete();
  }

  sessions.addListener(listener);
  change();
  return done.future.whenComplete(() => sessions.removeListener(listener));
}

void main() {
  test('the link status is the network first', () {
    expect(linkStatus(session: false, glpLinkOpen: false),
        LinkStatus.notConnected);
    expect(linkStatus(session: false, glpLinkOpen: true),
        LinkStatus.notConnected);
    expect(linkStatus(session: true, glpLinkOpen: true), LinkStatus.connected);
    expect(linkStatus(session: true, glpLinkOpen: false),
        LinkStatus.reachableNoLink);
  }, timeout: Timeout.none);

  test('a session on any underlay counts, and the last one gone ends it',
      () async {
    final s = PeerSessions();
    await _changed(s, () => s.connected('bob', 'lan'));
    await _changed(s, () => s.connected('bob', 'wan'));
    await _changed(s, () => s.disconnected('bob', 'lan'));
    expect(s.hasSession('bob'), isTrue);
    await _changed(s, () => s.disconnected('bob', 'wan'));
    expect(s.hasSession('bob'), isFalse);
  }, timeout: Timeout.none);

  testWidgets(
      'a phone friend: Not connected with no session, Connected once a session '
      'and the link are both there, Reachable, no link when the link closes',
      (tester) async {
    final sessions = PeerSessions();
    await tester.pumpWidget(_home(sessions, [
      _notice('known(bob)'),
      _status('bob', 'friend', _unmarked, 'linked', 'standing'),
    ]));
    expect(_row(tester, 'bob'), 'Bob · Friend · Not connected');

    await _changed(sessions, () => sessions.connected('bob', 'pan'));
    await tester.pump();
    expect(_row(tester, 'bob'), 'Bob · Friend · Connected');

    await tester.pumpWidget(_home(sessions, [
      _notice('known(bob)'),
      _status('bob', 'friend', _unmarked, 'linked', 'standing'),
      _status('bob', 'friend', _unmarked, 'unlinked', 'standing'),
    ]));
    expect(_row(tester, 'bob'), 'Bob · Friend · Reachable, no link');
    // Listed once, by the latest status.
    expect(find.byKey(personRowKey(0, 'bob')), findsOneWidget);

    await _changed(sessions, () => sessions.disconnected('bob', 'pan'));
    await tester.pump();
    expect(_row(tester, 'bob'), 'Bob · Friend · Not connected');
  }, timeout: Timeout.none);

  testWidgets(
      'a vouched browser: vouched by its guardian, Vouch ended once its vouch '
      'ends, cleared and Connected under a fresh vouch', (tester) async {
    final sessions = PeerSessions();
    await _changed(sessions, () => sessions.connected('amy', 'wan'));
    await tester.pumpWidget(_home(sessions, [
      _status('amy', 'friend', _vouchedBy('alice'), 'linked', 'standing'),
      _status('amy', 'friend', _vouchedBy('alice'), 'unlinked', 'standing'),
      _status('amy', 'friend', _vouchedBy('alice'), 'unlinked', 'ended'),
    ]));
    expect(_row(tester, 'amy'),
        'Amy · Friend, vouched by Alice · Reachable, no link · Vouch ended');

    await tester.pumpWidget(_home(sessions, [
      _status('amy', 'friend', _vouchedBy('alice'), 'unlinked', 'ended'),
      _status('amy', 'friend', _vouchedBy('alice'), 'unlinked', 'standing'),
      _status('amy', 'friend', _vouchedBy('alice'), 'linked', 'standing'),
    ]));
    expect(_row(tester, 'amy'), 'Amy · Friend, vouched by Alice · Connected');
  }, timeout: Timeout.none);

  testWidgets(
      'an unvouched browser and a ward are listed with their relationship, a '
      'stranger is not, and the notices are drawn under the list',
      (tester) async {
    final sessions = PeerSessions();
    await tester.pumpWidget(_home(sessions, [
      _notice('known(pat)'),
      _status('pat', 'known', _unvouched, 'linked', 'standing'),
      _status('wendy', 'ward', _vouchedBy('me'), 'unlinked', 'standing'),
      _status('zoe', 'known', _unmarked, 'linked', 'standing'),
      _status('zoe', 'stranger', _unmarked, 'unlinked', 'standing'),
    ]));
    expect(_row(tester, 'pat'), 'Pat · Known, unvouched · Not connected');
    // Since fix round 1 (2026-12-19, device run 9): a person's own ward reads
    // Ward alone, the person being its voucher.  Was: expect(_row(tester,
    // 'wendy'), 'Wendy · Ward, vouched by Me · Not connected');
    expect(_row(tester, 'wendy'), 'Wendy · Ward · Not connected');
    expect(find.byKey(personRowKey(0, 'zoe')), findsNothing);
    expect(find.textContaining('known(pat)'), findsOneWidget);
  }, timeout: Timeout.none);

  testWidgets(
      'a person\'s own ward reads Ward, neither unvouched nor vouched by '
      'anyone: the person is its voucher (device run 9)', (tester) async {
    final sessions = PeerSessions();
    await _changed(sessions, () => sessions.connected('wendy', 'wan'));
    await tester.pumpWidget(_home(sessions, [
      _status('wendy', 'ward', _unvouched, 'linked', 'standing'),
      _status('vera', 'ward', _unmarked, 'unlinked', 'standing'),
    ]));
    expect(_row(tester, 'wendy'), 'Wendy · Ward · Connected');
    expect(_row(tester, 'vera'), 'Vera · Ward · Not connected');
  }, timeout: Timeout.none);
}
