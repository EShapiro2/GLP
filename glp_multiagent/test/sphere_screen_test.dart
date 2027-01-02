// The screens of a Sphere App (lib/sphere_screen.dart), drawn from screens
// that the app of Digital Children printed in the play figure
// (programs/cssn/scenes), and the terms that the person's taps send.
import 'dart:async';
import 'dart:io';

import 'package:flutter/material.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/phone_clock.dart' show dayTimeText;
import 'package:glp_multiagent/sphere_host.dart';
import 'package:glp_multiagent/sphere_screen.dart';
import 'package:glp_multiagent/ui_runtime/term.dart';

import 'fixture_term.dart';
import 'helpers/sphere_file.dart';

/// The screens of the fixture, by their place in it.
final List<String> _screens = [
  for (final l in File('test/fixtures/sphere_childhood.txt').readAsLinesSync())
    if (!l.startsWith('%') && l.isNotEmpty) l
];

/// A view of [me], and the acts it sent.
(SphereView, List<String>) _view(String me, int screen) {
  final sent = <String>[];
  final v = SphereView(me: me, send: (act) async => sent.add(formatTerm(act)));
  v.handle(fixtureTerm("look('🎈', care)"));
  v.handle(fixtureTerm("asks_to_undertake([text('Digital Children', "
      "['A child is a ward.', 'Enter.']), text('Digital Groups', ['Post.'])])"));
  v.handle(fixtureTerm('place(closed)'));
  v.handle(GStruct('screens', [fixtureTerm(_screens[screen])]));
  return (v, sent);
}

/// [screen] with its menus: the keys near, those in the state and the new
/// phones.
GTerm _with(int screen, List<String> near, List<String> known,
    [List<String> newPhones = const []]) {
  final s = fixtureTerm(_screens[screen]) as GStruct;
  return GStruct('screens', [
    GStruct('screen', [
      ...s.args,
      GStruct('menus', [
        for (final m in [near, known, newPhones])
          GList([for (final k in m) GAtom(k)]),
      ]),
    ])
  ]);
}

/// The sphere's own file, with the tabs and where the buttons stand.
final SphereFile _sphere = childhoodSphere;

Future<void> _pump(WidgetTester t, SphereView v) async {
  // A phone's screen.
  t.view.physicalSize = const Size(412, 915);
  t.view.devicePixelRatio = 1;
  addTearDown(t.view.reset);
  await t
      .pumpWidget(MaterialApp(home: SphereSurface(view: v, sphere: _sphere)));
}

/// Opens the tab [name] and the page of the row [row] of it.
Future<void> _open(WidgetTester t, String name, String row) async {
  await t.tap(find.byKey(Key('tab $name')));
  await t.pumpAndSettle();
  await t.tap(find.widgetWithText(ListTile, row));
  await t.pumpAndSettle();
}

void main() {
  testWidgets('the text of the contract, and one button to undertake it',
      (t) async {
    final (v, sent) = _view('alice', 0);
    await _pump(t, v);
    expect(find.text('Enter.'), findsOneWidget);
    expect(find.text('Post.'), findsNothing);
    await t.tap(find.byKey(const Key('undertake')));
    await t.pumpAndSettle();
    expect(sent, ['undertakes']);
  });

  testWidgets('a phone that is near, and an act with its person', (t) async {
    final (v, sent) = _view('alice', 1);
    v.handle(fixtureTerm('place(open)'));
    v.handle(_with(1, ['bob'], const []));
    await _pump(t, v);
    await t.tap(find.widgetWithText(FilledButton, 'Acquaint'));
    await t.pumpAndSettle();
    expect(sent.single, matches(r'^presses\(digital_\w+, \[\], \[bob\]\)$'));
  });

  testWidgets('the place opens by its button', (t) async {
    final (v, sent) = _view('alice', 2);
    await _pump(t, v);
    await t.tap(find.byKey(const Key('tab Contacts')));
    await t.pumpAndSettle();
    await t.tap(find.byKey(const Key('open place')));
    await t.pumpAndSettle();
    expect(sent, ['open_place']);
  });

  testWidgets('one press opens the place and takes the act of the contract',
      (t) async {
    const c = 'Digital Encounters';
    final (v, sent) = _view('alice', 2);
    v.handle(GStruct('screens', [
      fixtureTerm("screen(yes, [], [button('$c', 1, 'Open place', [], [], ''), "
          "button('$c', 2, 'Acquaint', [], [fld(bob, met, person)], '')], "
          "[], [], [], [], [], [], [], "
          "[listed('$c', 'Contacts', [[shown(bob)]])])")
    ]));
    await _pump(t, v);
    expect(find.text('Open place'), findsOneWidget);
    await t.tap(find.text('Open place'));
    await t.pumpAndSettle();
    expect(sent.first, 'open_place');
    expect(sent.last, startsWith("presses('1'"));
    expect(sent, hasLength(2));
  });

  testWidgets('a row opens the page of its person, with the acts that name it',
      (t) async {
    final (v, sent) = _view('alice', 2);
    await _pump(t, v);
    await t.tap(find.byKey(const Key('tab Contacts')));
    await t.pumpAndSettle();
    await t.tap(find.widgetWithText(ListTile, 'dave'));
    await t.pumpAndSettle();
    await t.tap(find.text('Become friends'));
    await t.pumpAndSettle();
    expect(sent, ['presses(digital_children_1, [dave], [])']);
  });

  testWidgets(
      'the sign at the top right opens the page of the phone\'s own '
      'agent, with its lists and its acts', (t) async {
    final (v, sent) = _view('alice', 1);
    final s = _with(1, const [], const []) as GStruct;
    final screen = s.args.single as GStruct;
    v.handle(GStruct('screens', [
      GStruct('screen', [
        for (final (i, a) in screen.args.indexed)
          i == 2
              ? GList([
                  ...(a as GList).items,
                  fixtureTerm("button(digital_homepages, digital_homepages_1, "
                      "'Write', [], [fld('name for anyone', value, name)])"),
                ])
              : a
      ])
    ]));
    await _pump(t, v);
    expect(find.text('Write my names'), findsNothing);
    await t.tap(find.byKey(const Key('me')));
    await t.pumpAndSettle();
    expect(find.text('homepage'), findsOneWidget);
    expect(find.text('Write my names'), findsWidgets);
    expect(sent, isEmpty);
  });

  testWidgets('an act with more persons shows them to pick from', (t) async {
    final (v, sent) = _view('alice', 2);
    await _pump(t, v);
    await _open(t, 'Children', 'Carol');
    await t.tap(find.byKey(const Key('ends')));
    await t.pumpAndSettle();
    await t.tap(find.text('Introduce to a grown-up'));
    await t.pumpAndSettle();
    await t.tap(find.widgetWithText(ListTile, 'dave').last);
    await t.pumpAndSettle();
    expect(sent, ['presses(digital_children_25, [carol, dave], [])']);
  });

  testWidgets('an act that only ends something is behind the menu', (t) async {
    final (v, sent) = _view('alice', 2);
    await _pump(t, v);
    await _open(t, 'Friends', 'bob');
    expect(find.text('End the friendship'), findsNothing);
    await t.tap(find.byKey(const Key('ends')));
    await t.pumpAndSettle();
    await t.tap(find.text('End the friendship'));
    await t.pumpAndSettle();
    expect(sent, ['presses(digital_children_2, [bob], [])']);
  });

  testWidgets('a message is a text, whatever its characters', (t) async {
    final (v, sent) = _view('alice', 2);
    await _pump(t, v);
    await _open(t, 'Friends', 'bob');
    await t.enterText(find.byKey(const Key('field Message')), '5');
    await t.pump();
    await t.tap(find.widgetWithText(FilledButton, 'Message'));
    await t.pumpAndSettle();
    expect(sent, ["presses(digital_children_3, [bob], ['5'])"]);
  });

  testWidgets('the person reads of an app with another version of the contract',
      (t) async {
    final (v, _) = _view('alice', 1);
    v.handle(fixtureTerm("names([named(carol, 'Carol')])"));
    v.handle(fixtureTerm('other_contracts([carol])'));
    await _pump(t, v);
    const words = 'The app of Carol has another version of the contract. '
        'Update both apps.';
    expect(find.text(words), findsOneWidget);
    v.handle(fixtureTerm('other_contracts([])'));
    await t.pump();
    expect(find.text(words), findsNothing);
  });

  testWidgets('a question has yes and no, and its answer names it', (t) async {
    final (v, sent) = _view('carol', 4);
    await _pump(t, v);
    expect(find.text('Alice asks that you and dave befriend.'), findsOneWidget);
    await t.tap(find.text('yes'));
    await t.pumpAndSettle();
    expect(sent.single, matches(r'^answers\(attempt\(.*\), yes\)$'));
  });

  testWidgets('the holder of a new phone chooses a person who is near',
      (t) async {
    final (v, sent) = _view('b27c08e5' * 8, 0);
    v.handle(fixtureTerm("me(b, is_operated)"));
    v.handle(_with(0, ['3f9a61c2' * 8], const []));
    await _pump(t, v);
    // What the holder reads first (sphere.txt, Before) is a page of its own.
    await t.tap(find.byKey(const Key('next')));
    await t.pump();
    expect(find.text('b27c 08e5'), findsOneWidget);
    expect(find.text('child'), findsOneWidget);
    expect(find.byKey(const Key('undertake')), findsNothing);
    await t.tap(find.text('3f9a\u00A061c2'));
    await t.pumpAndSettle();
    expect(sent, ["chooses('${'3f9a61c2' * 8}')"]);
    v.handle(GStruct('chose', [GAtom('3f9a61c2' * 8)]));
    await t.pump();
    expect(find.byType(ListTile), findsNothing);
  });

  testWidgets('a child sees friends as tiles, and the posts of a group',
      (t) async {
    final (v, _) = _view('carol', 5);
    expect(v.child, isTrue);
    await _pump(t, v);
    expect(find.byKey(const Key('tab Children')), findsNothing);
    final s = v.screen!;
    expect([
      for (final m in messagesOf(s, const GAtom('kids_chat')))
        '${textOf(m.from)}: ${m.text}'
    ], [
      'carol: Welcome everyone!',
      'dave: Thanks Carol!',
      'eve: Hi all!'
    ]);
    await t.tap(find.byKey(const Key('tab Groups')));
    await t.pumpAndSettle();
    expect(find.text('study'), findsOneWidget);
  });

  testWidgets(
      'an agent is shown by its name, by its card with its digits, or '
      'by its digits', (t) async {
    final (v, _) = _view('alice', 0);
    final (bob, carol, dave) = ('0b' * 32, '0c' * 32, '0d' * 32);
    v.handle(GStruct('place', [const GAtom('open')]));
    v.handle(_with(1, [bob, carol, dave], const []));
    v.handle(fixtureTerm(
        "names([named('$bob', 'Bob'), by_card('$carol', 'Carol')])"));
    await _pump(t, v);
    expect(v.show(GAtom(bob)), 'Bob');
    expect(v.show(GAtom(carol)), 'Carol 0c0c 0c0c');
    expect(v.show(GAtom(dave)), '0d0d 0d0d');
    // Each term has all the names.
    v.handle(fixtureTerm("names([by_card('$dave', 'Dave')])"));
    expect(v.show(GAtom(bob)), '0b0b 0b0b');
    expect(v.show(GAtom(dave)), 'Dave 0d0d 0d0d');
  });

  testWidgets(
      'the words of the app, and what a child reads before the child '
      'enters, are those of the file', (t) async {
    final file = SphereFile.parse('Name: Kindheit\nNew phone: child\n'
        'Before: Schreib: Freunden.\nBefore: Sag nein.\n'
        'On one of Friends: Befriend, more: Message, Disallow.\nWord menu: mehr\nWord next: weiter\n'
        'Sign Disallow Site: 🌐\nSign Disallow Act: 🎈\n'
        'Word child: Kind\nWord nobody: Niemand ist da.\n'
        'Word no value: Es gibt kein ... jetzt.\nWord yes: ja\n');
    final v = SphereView(me: '3f9a61c2' * 8, send: (_) async {}, sphere: file);
    v.handle(fixtureTerm('me(b, is_operated)'));
    v.handle(_with(0, const [], const []));
    await t.pumpWidget(MaterialApp(home: SphereSurface(view: v, sphere: file)));
    await t.pump();
    for (final l in ['Schreib: Freunden.', 'Sag nein.']) {
      expect(find.text(l), findsOneWidget);
    }
    expect(find.text('Kind'), findsNothing);
    await t.tap(find.byTooltip('weiter'));
    await t.pump();
    expect(find.text('Kind'), findsOneWidget);
    expect(find.text('Niemand ist da.'), findsOneWidget);
    expect(find.text('Sag nein.'), findsNothing);
    v.handle(fixtureTerm('no_value(act, place)'));
    expect(v.notice, 'Es gibt kein place jetzt.');
    // A word that the file does not give is in English.
    expect([file.word('yes'), file.word('no')], ['ja', 'no']);

    // A button after "more" stands behind the menu of the page.
    final alice = SphereView(me: 'alice', send: (_) async {}, sphere: file)
      ..handle(GStruct('screens', [fixtureTerm(_screens[2])]));
    await t.pumpWidget(MaterialApp(
        home: Builder(
            builder: (c) => TextButton(
                onPressed: () => Navigator.push(c, pageOf(alice, file, 'bob')),
                child: const Text('open')))));
    await t.tap(find.text('open'));
    await t.pumpAndSettle();
    expect(find.byKey(const Key('field Message')), findsNothing);
    await t.tap(find.byTooltip('mehr'));
    await t.pumpAndSettle();
    expect(find.text('Message'), findsOneWidget);

    // Two buttons of one title each have a sign; one button alone has none.
    SphereButton of(String n) => SphereButton(
        'c', 'c_$n', 'Disallow', [(name: n, value: GAtom(n))], const []);
    expect([
      for (final n in ['Act', 'Site', 'Wendy']) file.signOf(of(n))
    ], [
      '🎈',
      '🌐',
      ''
    ]);
  });

  testWidgets('what sounds names an agent, and its page opens', (t) async {
    final (v, _) = _view('alice', 2);
    final sounded = <String>[];
    v.onSounds = sounded.add;
    v.handle(fixtureTerm('sounds(bob)'));
    expect(sounded, ['bob']);
    await _pump(t, v);
    t
        .state<NavigatorState>(find.byType(Navigator))
        .push(pageOf(v, _sphere, sounded.single));
    await t.pumpAndSettle();
    expect(find.byKey(const Key('field Message')), findsOneWidget);
  });

  // The guidance Child Rights by Design, principle 1 (the check of
  // 2026-12-31, item 22): letters of twice the size, a screen reader and the
  // size of what a finger hits, on every screen and tab of the fixture.
  for (var i = 0; i < _screens.length; i++) {
    testWidgets('screen $i with large letters and a screen reader', (t) async {
      final reader = t.ensureSemantics();
      final (v, _) = _view('alice', i);
      t.platformDispatcher.textScaleFactorTestValue = 2;
      addTearDown(t.platformDispatcher.clearTextScaleFactorTestValue);
      await _pump(t, v);
      Future<void> check() async {
        await expectLater(t, meetsGuideline(labeledTapTargetGuideline));
        await expectLater(t, meetsGuideline(androidTapTargetGuideline));
        await expectLater(t, meetsGuideline(textContrastGuideline));
      }

      await check();
      for (final tab in _sphere.tabs) {
        final f = find.byKey(Key('tab ${tab.name}'));
        if (f.evaluate().isEmpty) continue;
        await t.tap(f);
        await t.pumpAndSettle();
        await check();
      }
      reader.dispose();
    });
  }

  test('a line has its time and its day by the clock, and a sign for a place',
      () {
    final (v, _) = _view('alice', 2);
    v.handle(GStruct('screens', [
      fixtureTerm("screen(yes, [], [], [], [], [], [], [], [], [], "
          "[listed('Whereabouts', 'Where she is', [[word('It is at '), "
          "shown(place(575195, 0, 0, 0)), word(' since '), "
          "minute(29978733), word(', of '), day(20818)]])])")
    ]));
    expect(sentence(v, v.screen!.lists.single.rows.single),
        'It is at 🧭 since ${minuteOf(29978733)}, of 2026-12-31');
    final at = DateTime.fromMillisecondsSinceEpoch(29978733 * 60000);
    expect(minuteOf(29978733, at), at.toString().substring(11, 16));
    expect(minuteOf(29978733, at.add(const Duration(days: 1))),
        at.toString().substring(0, 16));
  });

  test('a time of day is by the clock of the phone, and an audience by names',
      () {
    final (v, _) = _view('alice', 2);
    v.handle(fixtureTerm("names([named('key of carol', 'Carol')])"));
    v.handle(GStruct('screens', [
      fixtureTerm("screen(yes, [], [], [], [], [], [], [], [], [], "
          "[listed('Quiet', 'Quiet', [[word('Quiet from '), of_day(1230), "
          "word(' with '), agents(['key of carol', "
          "'${hashOfKey('alice')}'])]])])")
    ]));
    final m = (1230 + DateTime.now().timeZoneOffset.inMinutes) % 1440;
    final row = v.screen!.lists.single.rows.single;
    expect(sentence(v, row),
        'Quiet from ${dayTimeText(m ~/ 60, m % 60)} with Carol, you');
    expect(itemOf(v, row), isNull);
  });

  test('a place has its distance and its direction from the phone', () {
    final (v, _) = _view('alice', 2);
    String at(int north, int east, [int radius = 100]) => v.show(GStruct(
        'place', [const GAtom('p'), GInt(north), GInt(east), GInt(radius)]));
    expect(at(0, 0), '🧭', reason: 'the phone has no place yet');
    v.handle(GStruct('screens', [
      fixtureTerm("screen(yes, [rel(is_at, [[place(h, 32000000, 34800000, "
          "100), 5]])], [], [], [], [], [], [], [], [], [])")
    ]));
    expect(at(32000000, 34800000), '🧭 here');
    expect(at(32000300, 34800000), '🧭 here');
    expect(at(0, 0, 0), '🧭', reason: 'a place with no position');
    expect(at(32004500, 34800000), '🧭 500 m ↑');
    expect(at(32007600, 34809000), '🧭 1.2 km ↗');
    expect(at(32000000, 34600000), '🧭 19 km ←');
  });

  testWidgets('the acts of the menu stand under the headings of their lines',
      (t) async {
    const b = 'Digital Friends';
    final (v, _) = _view('alice', 2);
    v.handle(GStruct('screens', [
      fixtureTerm("screen(yes, [rel(friend, [[bob]])], "
          "[button('$b', 1, 'Unfriend', [named('Bob', bob)], [], 'Friends'), "
          "button('$b', 2, 'Block', [named('Bob', bob)], [], 'Safety')], "
          "[], [], [], [], [], [], [], "
          "[listed('$b', 'Friends', [[shown(bob)]])])")
    ]));
    expect(
        [for (final x in v.screen!.buttons) x.heading], ['Friends', 'Safety']);
    await _pump(t, v);
    await t.tap(find.widgetWithText(ListTile, 'bob'));
    await t.pumpAndSettle();
    await t.tap(find.byKey(const Key('ends')));
    await t.pumpAndSettle();
    final shown = [
      for (final w in t.widgetList<Text>(find.descendant(
          of: find.byType(BottomSheet), matching: find.byType(Text))))
        w.data
    ];
    expect(
        shown,
        containsAllInOrder(
            ['Friends', 'End the friendship', 'Safety', 'Block']));
  });

  test('a guardian may withdraw an agreement only where the guardian agreed',
      () {
    const c = 'Digital Guardians', t = 'Withdraw agreement to guardian';
    final v = SphereView(me: 'alice', send: (_) async {}, sphere: _sphere);
    String button(int n, String wendy) =>
        "button('$c', $n, '$t', [named('Bob', bob), named('Wendy', $wendy)], "
        "[], '')";
    v.handle(GStruct('screens', [
      fixtureTerm("screen(yes, [], [${button(1, 'carol')}, "
          "${button(2, 'dave')}], [], [], [], [], [], [], [], "
          "[listed('$c', 'I agreed to a guardian', [[word('Agree to guardian '), "
          "shown(alice), shown(bob), shown(carol)]])])")
    ]));
    expect([for (final b in v.screen!.buttons) b.name], ['1']);
  });

  test('a button that asks for a motion stands only while there is one', () {
    const c = 'Digital Organisation';
    final v = SphereView(me: 'alice', send: (_) async {}, sphere: _sphere);
    List<String> titles(String standing) {
      v.handle(GStruct('screens', [
        fixtureTerm("screen(yes, [], ["
            "button('$c', 1, 'Propose', [], [fld(act, value, motion)], ''), "
            "button('$c', 2, 'Vote', [], [fld(act, value, motion)], '')], "
            "[], [], [], [], $standing, [], [], [])")
      ]));
      return [for (final b in v.screen!.buttons) b.title];
    }

    expect(titles('[]'), ['Propose']);
    expect(titles('[motion(to_admit, [word(\'admit\')], [])]'),
        isNot(contains('Vote')),
        reason: 'a motion that a field offers is none of the state');
  });

  test('a row says its value under the heading of its list', () {
    final (v, _) = _view('alice', 2);
    String row(String words, [String item = 'alice']) {
      v.handle(GStruct('screens', [
        fixtureTerm("screen(yes, [], [], [], [], [], [], [], [], [], "
            "[listed('c', 'l', [[$words]])])")
      ]));
      return rowText(v, v.screen!.lists.single.rows.single, GAtom(item));
    }

    expect(row("shown(alice), word(' has the public name '), shown('Ali')"),
        'Ali');
    expect(
        row(
            "shown(alice), word(' has the assignment '), shown('Read.'), "
                "word(' in '), shown('3B')",
            '3B'),
        'Read.');
    expect(
        row(
            "shown(alice), word(' sees '), shown(carol), word(' at '), "
                "shown(place(p, 0, 0, 0)), word(' since '), minute(5)",
            'carol'),
        '🧭, ${minuteOf(5)}');
    expect(row("shown(bob), word(' told '), shown(carol)"), 'Bob told carol');
  });

  test(
      'an act offers no child where it asks for a person, and no person '
      'where it asks for a child', () {
    final (v, _) = _view('alice', 2);
    GTerm screen() => GStruct('screens', [
          fixtureTerm("screen(yes, [], ["
              "button(c, report, 'Report', [named('Bob', bob)], [], ''), "
              "button(c, report, 'Report', [named('Bob', dave)], [], ''), "
              "button(c, report, 'Report', [named('Bob', eve)], [], ''), "
              "button(c, invite, 'Invite', [named('Will', bob)], [], ''), "
              "button(c, invite, 'Invite', [named('Will', dave)], [], ''), "
              "button(c, other, 'Other', [named('Bob', dave)], [], '')], "
              "[], [], [], [], [], [], [], [])")
        ]);
    List<String> offered() => [
          for (final b in v.screen!.buttons)
            '${b.title} ${textOf(b.shown.single.value)}'
        ];
    v.handle(fixtureTerm("kinds_of([kind_of(report, [named('Wendy', child), "
        "named('Bob', person)]), kind_of(invite, [named('Will', child), "
        "named('Will', ward)])])"));
    v.handle(screen());
    expect(offered().length, 6, reason: 'nothing is known of them');
    // It is learnt after the screen, and holds for the next screen too.
    v.handle(fixtureTerm('is_a([named(bob, person), named(dave, child), '
        'named(dave, ward)])'));
    final left = ['Report bob', 'Report eve', 'Invite dave', 'Other dave'];
    expect(offered(), left);
    v.handle(screen());
    expect(offered(), left);
    expect(v.mayBe('dave', 'person'), isFalse);
    expect(v.mayBe('eve', 'person'), isTrue);
  });

  group('the lines of the pages that the program tells', () {
    const c = 'Digital Childhood';
    final file = SphereFile.parse('Name: Childhood\nPages: Old 🎈.\n'
        'On Old: Create.\nOn Help: Report.\nWord Create: Create a group\n'
        'Word Create child: Add my child\nBefore: old');
    (SphereView, List<String>) told() {
      final sent = <String>[];
      final v = SphereView(
          me: 'alice',
          send: (act) async => sent.add(formatTerm(act)),
          sphere: file)
        ..handle(fixtureTerm("page_lines([pages([page('Children', '🎈'), "
            "page('Groups', '💬'), page('Me', '👤')]), "
            "on('Children', ['Wards', digital_childhood_16], []), "
            "on('Groups', [digital_childhood_4], ['Roll']), "
            "one(['Wards'], ['Messages', 'I sent', 'Message'], ['Of age']), "
            "before('new'), help('Report'), links('Allow')])"))
        ..handle(GStruct('screens', [
          fixtureTerm("screen(yes, [], ["
              "button('$c', digital_childhood_4, 'Create', [], "
              "[fld(group, typed, text)], ''), "
              "button('$c', digital_childhood_16, 'Create', [], "
              "[fld(child, typed, text)], ''), "
              "button('$c', digital_childhood_9, 'Message', "
              "[named(to, wendy)], [fld(text, typed, message)], '')], "
              "[], [], [], [], [], [], [], ["
              "listed('$c', 'Wards', [[shown(wendy), word(' is a ward of '), "
              "shown(alice), word(' '), minute(60)]]), "
              "listed('$c', 'I sent', [[word('Message '), shown('Third.'), "
              "word(' '), shown(wendy), word(' '), minute(180)], "
              "[word('Message '), shown('First.'), word(' '), shown(wendy), "
              "word(' '), minute(60)]]), "
              "listed('$c', 'Messages', [[shown(alice), "
              "word(' has the message '), shown('Second.'), word(' from '), "
              "shown(wendy), word(' '), minute(120)]])], "
              "menus([], [wendy], []))")
        ]));
      return (v, sent);
    }

    Future<void> pump(WidgetTester t, SphereView v) async {
      t.view.physicalSize = const Size(412, 915);
      t.view.devicePixelRatio = 1;
      addTearDown(t.view.reset);
      await t
          .pumpWidget(MaterialApp(home: SphereSurface(view: v, sphere: file)));
    }

    test('they stand in place of those of the file', () {
      final s = told().$1.sphere;
      expect(s.tabs.map((t) => '${t.name} ${t.icon}'),
          ['Children 🎈', 'Groups 💬']);
      expect(s.pages.single.more, ['Of age']);
      expect(s.before, ['new']);
      expect((s.help, s.ask), ('Report', 'Allow'));
      expect(s.on['Help'], ['Report']);
      expect(s.labelOf(told().$1.screen!.buttons.first), 'Create a group');
    });

    testWidgets('two acts of one title stand each on its own page', (t) async {
      final (v, sent) = told();
      await pump(t, v);
      expect(find.text('Create a group'), findsNothing);
      expect(find.text('Add my child'), findsOneWidget);
      unawaited(v.press(
          v.screen!.buttons
              .firstWhere((b) => v.sphere.labelOf(b) == 'Add my child'),
          const [GAtom('dana')]));
      await t.pumpAndSettle();
      expect(sent.single, startsWith('presses(digital_childhood_16'));
      await t.tap(find.byKey(const Key('tab Groups')));
      await t.pumpAndSettle();
      expect(find.text('Create a group'), findsOneWidget);
      expect(find.text('Add my child'), findsNothing);
      expect(find.textContaining('digital_childhood'), findsNothing);
    });

    testWidgets('a guardian sees the friends and the sites of a child',
        (t) async {
      final (v, _) = told();
      v
        ..handle(fixtureTerm("page_lines([pages([page('Children', '🎈')]), "
            "on('Children', ['Wards'], []), "
            "one(['Wards'], ['Friends of my child', 'Sites of my child'], [])])"))
        ..handle(GStruct('screens', [
          fixtureTerm("screen(yes, [], [], [], [], [], [], [], [], [], ["
              "listed('$c', 'Wards', [[shown(wendy), word(' is a ward of '), "
              "shown(alice), word(' '), minute(60)]]), "
              "listed('$c', 'Friends of my child', [[shown(alice), "
              "word(' sees the friend '), shown(will), word(' of '), "
              "shown(wendy), word(' '), minute(60)]]), "
              "listed('$c', 'Sites of my child', [[shown(alice), "
              "word(' sees the site '), shown('foxes.example'), word(' of '), "
              "shown(wendy), word(' '), minute(60)]])], "
              "menus([], [wendy, will], []))")
        ]));
      await pump(t, v);
      await t.tap(find.text('wendy'));
      await t.pumpAndSettle();
      expect(find.text('foxes.example'), findsOneWidget);
      await t.tap(find.text('will'));
      await t.pumpAndSettle();
      expect(find.widgetWithText(AppBar, 'will'), findsOneWidget);
    });

    testWidgets('the minute of a fact orders the messages, and is no word',
        (t) async {
      final (v, _) = told();
      expect(v.screen!.lists.first.rows.single, hasLength(3));
      expect(v.screen!.lists.first.since, [60]);
      await pump(t, v);
      await t.tap(find.text('wendy'));
      await t.pumpAndSettle();
      double y(String x) => t.getTopLeft(find.text(x)).dy;
      expect(y('First.'), lessThan(y('Second.')));
      expect(y('Second.'), lessThan(y('Third.')));
      expect(find.text(minuteOf(120)), findsOneWidget);
    });
  });
}
