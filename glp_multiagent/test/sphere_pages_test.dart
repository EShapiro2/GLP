// The pages of the Childhood Sphere App by the lines of its sphere.txt, drawn
// from the screens of a day of a parent, two children and a teacher
// (test/sphere_scene_test.dart prints them; the agents have their names here).
//
// With SHOTS=<directory> and --update-goldens it writes a picture of each page
// of [_shots] there.
import 'dart:io';

import 'package:flutter/material.dart';
import 'package:flutter/services.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/helpline.dart';
import 'package:glp_multiagent/sphere_host.dart';
import 'package:glp_multiagent/sphere_screen.dart';
import 'package:glp_multiagent/ui_runtime/look.dart';
import 'package:glp_multiagent/ui_runtime/term.dart';
import 'package:glp_multiagent/zone_countries.dart';

import 'fixture_term.dart';
import 'helpers/sphere_file.dart';

const _names = {
  'alice': 'Alice',
  'bob': 'Bob',
  'carol': 'Carol',
  'dave': 'Dave',
  'school': 'Our School',
};

final SphereFile _sphere = childhoodSphere;

List<String> _of(String who) =>
    File('test/fixtures/sphere_pages/$who.txt').readAsLinesSync();
String _key(String who) => _of(who).first;

SphereView _view(String who) =>
    SphereView(me: _key(who), send: (_) async {}, sphere: _sphere)
      ..handle(GStruct('names', [
        GList([
          for (final MapEntry(:key, :value) in _names.entries)
            GStruct('named', [GAtom(_key(key)), GAtom(value)]),
        ])
      ]))
      ..handle(childhoodKinds)
      ..handle(fixtureTerm(_of(who)[2]))
      ..handle(fixtureTerm(_of(who)[1]));

/// Opens the app of [who], and taps each of [steps]: a tab, a key, or a word.
Future<void> _open(WidgetTester t, String who, List<String> steps,
    {ThemeData? theme, SphereView? view}) async {
  t.view.physicalSize = const Size(780, 1660);
  t.view.devicePixelRatio = 2;
  addTearDown(t.view.reset);
  await t.pumpWidget(MaterialApp(
      debugShowCheckedModeBanner: false,
      theme: theme,
      home: SphereSurface(view: view ?? _view(who), sphere: _sphere)));
  for (final s in ['', ...steps]) {
    if (s.isNotEmpty) {
      await t.tap(
          (s.startsWith('#') ? find.byKey(Key(s.substring(1))) : find.text(s))
              .first);
    }
    // A volition that waits turns with no end, so nothing settles.
    for (var i = 0; i < 5; i++) {
      await t.pump(const Duration(milliseconds: 200));
    }
  }
}

const _shots = {
  'parent-1': ('alice', <String>[]),
  'parent-2-child': ('alice', ['Carol']),
  'parent-3-more': ('alice', ['Carol', '#ends']),
  'parent-4-friend': ('alice', ['#tab Friends', 'Bob']),
  'parent-5-me': ('alice', ['#me']),
  'child-1': ('carol', ['#tab Friends']),
  'child-2-friend': ('carol', ['#tab Friends', 'Dave']),
  'child-2-game': ('carol', ['#tab Friends', 'Dave', 'Chess 1']),
  'child-3-me': ('carol', ['#me']),
  'child-4-class': ('carol', ['#tab Classes', 'Class 3B']),
  'child-5-help': ('carol', ['#help']),
  'child-6-groups': ('carol', ['#tab Groups']),
  'teacher-1': ('bob', ['#tab Classes']),
  'teacher-2-class': ('bob', ['#tab Classes', 'Class 3B']),
  'teacher-3-school': ('bob', ['#tab Organisations', 'Our School']),
};

final _dialled = <String>[];

void main() {
  setUp(() {
    phoneCountry = () async => countryOf('Europe/London');
    dial = (n) async {
      _dialled.add(n);
      return true;
    };
  });

  test('the country of a time zone, and each number can be dialled', () {
    expect(countryOf('Asia/Jerusalem'), 'IL');
    expect(countryOf('Asia/Tel_Aviv'), 'IL');
    expect(countryOf('Asia/Calcutta'), 'IN');
    expect(countryOf('Etc/UTC'), null);
    for (final MapEntry(key: country, value: all)
        in _sphere.helplines.entries) {
      expect(zoneCountries, contains('\n$country '), reason: country);
      for (final h in all) {
        expect(h.number, matches(RegExp(r'^\+?[0-9 ]{3,}$')), reason: country);
        expect(h.name, isNotEmpty, reason: country);
      }
    }
  });

  test('each button and each list has a page', () {
    final named = {
      for (final t in _sphere.tabs) t.name,
      ..._sphere.on.keys,
      for (final l in [..._sphere.on.values, ..._sphere.onMore.values]) ...l,
      for (final p in _sphere.pages) ...[...p.of, ...p.here, ...p.more],
    };
    for (final who in _names.keys) {
      final s = _view(who).screen!;
      expect({for (final b in s.buttons) b.entry}.difference(named), isEmpty,
          reason: who);
      expect(
          {for (final l in s.lists) l.name}
              // Its name has a comma (the mail to CSSN T25, 2026-12-31).
              .difference({...named, 'Sent, with a person in it'}),
          isEmpty);
    }
  });

  // An act whose place is an organisation is offered with each agent that the
  // phone knows; the pages leave out those of another kind.
  test('the app offers no call yet, though the contract has it', () {
    for (final who in _names.keys) {
      expect(_of(who)[1], who == 'school' ? isNotEmpty : contains("'Call'"));
      expect([for (final b in _view(who).screen!.buttons) b.title],
          isNot(anyOf(contains('Call'), contains('Guardian call'))));
    }
  });

  test('each act that a phone may take stands on one of its pages', () {
    final lost = <String>{};
    for (final who in _names.keys) {
      final v = _view(who);
      final all = <String>{}, seen = <String>{};
      final organisations = {
        for (final l in v.screen!.lists)
          if (['Organisations', 'Takes part in'].contains(l.name))
            for (final r in l.rows)
              for (final w in r)
                if (w.value case final x?) textOf(x)
      };
      for (final b in v.screen!.buttons) {
        if (b.shown.any((x) =>
            x.name == 'Orga' && !organisations.contains(textOf(x.value)))) {
          continue;
        }
        all.add(b.entry);
        if ({..._sphere.on.keys, ..._sphere.onMore.keys}.any((l) =>
                (_sphere.on[l] ?? const []).contains(b.entry) ||
                (_sphere.onMore[l] ?? const []).contains(b.entry)) ||
            b.shown.any(
                (x) => pageFor(v, _sphere, x.value)?.has(b.entry) ?? false)) {
          seen.add(b.entry);
        }
      }
      for (final t in all.difference(seen)) {
        lost.add('$who: $t');
      }
    }
    expect(lost, isEmpty);
  });

  testWidgets('a school is no child of its founder', (t) async {
    await _open(t, 'bob', ['#tab Children']);
    expect(find.text('Dave'), findsOneWidget);
    expect(find.text('Our School'), findsNothing);
  });

  testWidgets('the page of a school has its own buttons, and one field',
      (t) async {
    await _open(t, 'bob', ['#tab Organisations', 'Our School']);
    for (final b in ['Propose', 'Open a class']) {
      expect(find.text(b), findsOneWidget, reason: b);
    }
    // No motion stands, so there is nothing to vote on.
    for (final b in ['Write the names', 'Vote', 'Enrol']) {
      expect(find.text(b), findsNothing, reason: b);
    }
    expect(find.byType(TextField), findsOneWidget);
    await t.tap(find.byKey(const Key('ends')));
    await t.pump(const Duration(seconds: 1));
    expect(find.text('Enrol'), findsOneWidget);
    expect(find.text('Appoint'), findsNothing);
    expect(find.text('Of age'), findsNothing);
  });

  testWidgets(
      'a guardian allows an act on the page of the child, and the '
      'phone of an adult has no tab of sites', (t) async {
    await _open(t, 'alice', ['Carol']);
    expect(find.text('Allow an act'), findsNothing);
    expect(find.text('Where the child is'), findsOneWidget);
    expect(find.text('I am at school.'), findsOneWidget);
    expect(find.byKey(const Key('help')), findsNothing);
    await t.tap(find.byKey(const Key('ends')));
    await t.pump(const Duration(seconds: 1));
    expect(find.text('Allow an act'), findsOneWidget);
    await _open(t, 'alice', []);
    expect(find.byKey(const Key('tab Sites')), findsNothing);
  });

  testWidgets('a child has the sign for help on each page, and picks a person',
      (t) async {
    await _open(t, 'carol', ['#tab Friends', 'Dave']);
    expect(find.text('Yes, at four.'), findsOneWidget);
    expect(find.text('♟️ Play chess'), findsOneWidget);
    expect(find.text('Do you come to the park?'), findsOneWidget);
    expect(find.byType(TextField), findsOneWidget);
    await t.tap(find.byKey(const Key('help')));
    for (var i = 0; i < 5; i++) {
      await t.pump(const Duration(milliseconds: 200));
    }
    for (final n in ['Alice', 'Bob']) {
      expect(find.text(n), findsOneWidget, reason: n);
    }
    // Dave is a child, and a report is to a person.
    expect(find.text('Dave'), findsNothing);
    await t.tap(find.text('0800 1111'));
    expect(_dialled, ['0800 1111']);
  });

  test('a move that chess does not have is told in plain words', () {
    final v = _view('carol')
      ..handle(fixtureTerm('no_value(digital_childhood_1, next)'));
    expect(v.notice, startsWith('That is not a move of chess here.'));
    v.handle(fixtureTerm("no_value(digital_childhood_1, 'Day')"));
    expect(v.notice, 'There is no value for Day now.');
  });

  testWidgets('a long work stands whole on its page, with its author',
      (t) async {
    const work = 'My street has nine houses and one tree.';
    final v = _view('bob')
      ..handle(fixtureTerm(
          _of('bob')[1].replaceAll('My street has nine houses.', work)));
    await _open(t, 'bob', ['#tab Classes', 'Class 3B', work], view: v);
    expect(find.text('Work'), findsOneWidget);
    expect(find.text('Carol'), findsOneWidget);
    expect(find.text(work), findsOneWidget);
    expect(find.text('Return'), findsOneWidget);
  });

  testWidgets('a child reports a message, with a copy of it', (t) async {
    await _open(t, 'carol', ['#tab Friends', 'Dave']);
    // Only what another wrote.
    expect(find.byTooltip('Report'), findsNWidgets(2));
    Future<void> tap(Finder f) async {
      await t.tap(f);
      for (var i = 0; i < 5; i++) {
        await t.pump(const Duration(milliseconds: 200));
      }
    }

    await tap(find.byIcon(Icons.flag_outlined));
    expect(find.text('Dave'), findsNothing);
    expect(find.text('Bob'), findsOneWidget);
    expect(find.text('0800 1111'), findsOneWidget);
    await tap(find.text('Alice').first);
    expect(
        find.textContaining('Dave: Do you come to the park?'), findsOneWidget);
  });

  testWidgets(
      'an act that waits shows on the page of the other, with their '
      'answer', (t) async {
    final v = _view('alice');
    final [String alice, bob, carol, dave] = [
      for (final w in ['alice', 'bob', 'carol', 'dave']) _key(w)
    ];
    final s = fixtureTerm(_of('alice')[1]) as GStruct;
    final one = s.args.first as GStruct, rest = s.args.skip(1);
    final args = [...one.args];
    args[3] = fixtureTerm("[vol(befriend, ['$alice', '$bob'], []), "
        "vol(acquaint, ['$alice', '$carol', '$dave'], [])]");
    args[4] = fixtureTerm("[declined(vol(befriend, ['$alice', '$bob'], []), "
        "befriend('$bob', '$alice'), e('$alice', 1, 1), '$bob')]");
    args[5] = fixtureTerm("[refused(acquaint('$carol', '$dave', '$alice'), "
        "e('$alice', 2, 1), '$dave')]");
    v.handle(GStruct(s.functor, [GStruct(one.functor, args), ...rest]));
    t.view.physicalSize = const Size(780, 1660);
    t.view.devicePixelRatio = 2;
    addTearDown(t.view.reset);
    await t
        .pumpWidget(MaterialApp(home: SphereSurface(view: v, sphere: _sphere)));
    expect(find.text('Bob said no.'), findsOneWidget);
    expect(find.text('It can not be done with Dave now.'), findsOneWidget);
    await t.tap(find.text('Carol').last);
    for (var i = 0; i < 5; i++) {
      await t.pump(const Duration(milliseconds: 200));
    }
    expect(find.text('Bob said no.'), findsNothing);
    expect(find.text('It can not be done with Dave now.'), findsOneWidget);
    expect(find.text('cancel'), findsOneWidget);
  });

  final out = Platform.environment['SHOTS'];
  for (final MapEntry(key: name, value: (who, steps)) in _shots.entries) {
    testWidgets('the page $name', (t) async {
      if (out == null) {
        await _open(t, who, steps);
        expect(t.takeException(), isNull);
        return;
      }
      late ThemeData look;
      await t.runAsync(() async {
        final cache = '${File(Platform.resolvedExecutable).parent.path}/'
            '../../material_fonts';
        for (final (f, p) in [
          ('Roboto', '$cache/Roboto-Regular.ttf'),
          ('MaterialIcons', '$cache/MaterialIcons-Regular.otf'),
          ('Chess', '/usr/share/fonts/truetype/dejavu/DejaVuSans.ttf'),
          ('Emoji', '/usr/share/fonts/truetype/noto/NotoColorEmoji.ttf'),
        ]) {
          final loader = FontLoader(f)
            ..addFont(
                File(p).readAsBytes().then((b) => ByteData.sublistView(b)));
          await loader.load();
        }
        look = (await Looks.read(File('../programs/self.glp').absolute.path))
            .withLook('Childhood', '🧒', 'care')
            .theme();
      });
      debugDisableShadows = false;
      await _open(t, who, steps,
          theme: look.copyWith(
              textTheme: look.textTheme.apply(
                  fontFamily: 'Roboto',
                  fontFamilyFallback: const ['Chess', 'Emoji'])));
      await expectLater(
          find.byType(MaterialApp), matchesGoldenFile('$out/$name.png'));
      debugDisableShadows = true;
    });
  }
}
