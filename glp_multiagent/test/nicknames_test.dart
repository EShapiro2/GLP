// Nicknames (since 2026-12-27; Dan: "can we add the option to ... change/add a nickname?"): a name the device's
// person gives a key, kept on the device alone, shown in place of the key wherever the app names that person, the
// key beside it on the person's row on Home.
import 'dart:io';

import 'package:flutter/material.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/ui_runtime/bridge.dart';
import 'package:glp_multiagent/ui_runtime/construct_family.dart';
import 'package:glp_multiagent/ui_runtime/named_widgets.dart';
import 'package:glp_multiagent/ui_runtime/nicknames.dart';
import 'package:glp_multiagent/ui_runtime/peer_sessions.dart';
import 'package:glp_multiagent/ui_runtime/people_home.dart';
import 'package:glp_multiagent/ui_runtime/term.dart';

const _k = '3f9a0c1d2e4b5a6978';
const GTerm _widget = GStruct('named', [
  GAtom(peopleHomeName),
  GStruct('thread', [GAtom('shown')])
]);
GTerm _status(String k) =>
    GStruct('status', [GAtom(k), const GAtom('friend'), const GAtom('unmarked'), const GAtom('linked'), const GAtom('standing')]);

Widget _home() => MaterialApp(
      home: Scaffold(
        body: PeerSessionsScope(
          sessions: PeerSessions(),
          child: ListenableBuilder(
            listenable: nicknames,
            builder: (_, __) => ConstructView(
              construct: OpenConstruct(0, _widget, GList([_status(_k)])),
              grant: (_, __) {},
            ),
          ),
        ),
      ),
    );

String _row(WidgetTester tester) => tester
    .widget<Text>(find.descendant(of: find.byKey(personRowKey(0, _k)), matching: find.byType(Text)))
    .data!;

void main() {
  setUp(() => nicknames.clear());

  test('a nickname is shown in place of the key, trimmed and no longer than 40 characters, and an empty one takes '
      'it away', () {
    expect(personName(const GAtom(_k)), isNot('Nimrod'));
    nicknames.set(_k, '  Nimrod   Talmon ');
    expect(personName(const GAtom(_k)), 'Nimrod Talmon');
    expect(personName(const GAtom('alice')), 'Alice');
    nicknames.set(_k, 'x' * 60);
    expect(nicknames.of(_k)!.length, Nicknames.maxLength);
    nicknames.set(_k, '   ');
    expect(nicknames.of(_k), isNull);
  });

  test('the nicknames are kept, and read back at the next start, in memory and in a file', () {
    final m = MemoryNicknameKeeper();
    nicknames.attach(m);
    nicknames.set(_k, 'Nimrod');
    nicknames.clear();
    nicknames.attach(m);
    expect(nicknames.of(_k), 'Nimrod');

    final dir = Directory.systemTemp.createTempSync('nicknames');
    addTearDown(() => dir.deleteSync(recursive: true));
    final f = FileNicknameKeeper('${dir.path}/agents/me.nicknames.json');
    nicknames.clear();
    nicknames.attach(f);
    nicknames.set(_k, 'Dan');
    nicknames.clear();
    expect(nicknames.of(_k), isNull);
    nicknames.attach(FileNicknameKeeper('${dir.path}/agents/me.nicknames.json'));
    expect(nicknames.of(_k), 'Dan');
  });

  test('kept nicknames that are not names are not read', () {
    nicknames.attach(MemoryNicknameKeeper()..kept = 'not json');
    expect(nicknames.of(_k), isNull);
    nicknames.attach(MemoryNicknameKeeper()..kept = '{"$_k": "   "}');
    expect(nicknames.of(_k), isNull);
  });

  testWidgets('on Home the person names a friend by the button on their row: the name is shown with the key '
      'beside it, and Remove takes it away', (tester) async {
    await tester.pumpWidget(_home());
    expect(_row(tester), startsWith(personName(const GAtom(_k))));

    await tester.tap(find.byKey(nicknameButtonKey(0, _k)));
    await tester.pumpAndSettle();
    expect(find.text('Give a nickname'), findsWidgets);
    expect(find.textContaining('Only you see it, on this device'), findsOneWidget);
    await tester.enterText(find.byKey(nicknameFieldKey), 'Nimrod');
    await tester.tap(find.text('Save'));
    await tester.pumpAndSettle();
    expect(_row(tester), 'Nimrod (3f9a0c1d…) · Friend · Not connected');

    await tester.tap(find.byKey(nicknameButtonKey(0, _k)));
    await tester.pumpAndSettle();
    expect(find.text('Change the nickname'), findsWidgets);
    await tester.tap(find.text('Remove'));
    await tester.pumpAndSettle();
    expect(nicknames.of(_k), isNull);
    expect(_row(tester), startsWith(personName(const GAtom(_k))));
  });

  testWidgets('Cancel keeps the nickname as it was', (tester) async {
    nicknames.set(_k, 'Nimrod');
    await tester.pumpWidget(_home());
    await tester.tap(find.byKey(nicknameButtonKey(0, _k)));
    await tester.pumpAndSettle();
    await tester.enterText(find.byKey(nicknameFieldKey), 'Someone else');
    await tester.tap(find.text('Cancel'));
    await tester.pumpAndSettle();
    expect(nicknames.of(_k), 'Nimrod');
  });
}
