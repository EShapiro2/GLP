// The Grassroots App's own screens as the standard UI package draws them
// (examples/standard-ui/src/shell.rs; programs/gce/ui/design/README.md):
// Home a summary with what waits first, the tabs at the foot, a person's and
// a contract's pages, and an activity's page, the contract's own UI in a slot.
import 'dart:convert';
import 'dart:io';

import 'package:glp_packages/glp_packages.dart';
import 'package:test/test.dart';

import 'helpers.dart';

final world = jsonEncode({
  'kind': 'shell',
  'me': 'Alice',
  'people': [
    {'id': 'bob', 'name': 'Bob', 'waiting': 0},
    {'id': 'dana', 'name': 'Dana', 'waiting': 0},
  ],
  'contracts': [
    {'id': 'groups', 'name': 'Groups', 'icon': '💬', 'waiting': 0, 'line': ''},
    {'id': 'chess', 'name': 'Chess', 'icon': '♟', 'waiting': 1, 'line': '1 question waits for you'},
  ],
  'home': {
    'waiting': 1,
    'asks': [
      {'cid': '7', 'who': 'carol', 'name': 'Carol', 'text': 'Carol wants to be your friend.', 'answers': ['yes', 'no']}
    ],
    'nearby': [
      {'cid': '9', 'id': 'eve', 'name': 'Eve'}
    ],
    'introduce': [],
    'link': '',
  },
  'key': 'ab12cd34ef56ab12cd34ef56ab12cd34ef56ab12cd34ef56ab12cd34ef56ab12',
  'themes': [
    {'name': 'standard-ui', 'title': 'Standard'},
    {'name': 'night-ui', 'title': 'Night'},
  ],
  'theme': 'standard-ui',
  'packages': [
    {'name': 'chess', 'version': '1.0.0', 'kind': 'logic', 'what': '11 functions', 'hash': 'fa576538de0de0c1', 'size': '120 KB'},
  ],
  'catalog': [
    {'name': 'chess', 'title': 'Chess', 'line': 'Play chess with a friend', 'icon': '♟', 'installed': true},
    {'name': 'coins', 'title': 'Coins', 'line': 'Your own coins', 'icon': '🪙', 'installed': false},
  ],
  'about': ['About this app', 'This is a test build.', 'What is grassroots here', 'Your phone runs your own agent.'],
});

void main() {
  final ui = UiHost(examplePackage('standard-ui'));
  const w = 390, h = 800;
  List<String> texts(String sel) =>
      [for (final o in ui.draw(world, sel, w, h)) if (o is TextOp) o.text];
  String tap(String sel, int x, int y) => switch (ui.tap(world, sel, w, h, x, y)) {
        TapSelect(:final selection) => 'sel:$selection',
        TapPick(:final value) => 'pick:$value',
        _ => 'nothing',
      };

  test('home: who she is, a summary, what waits first, her world', () {
    final t = texts('');
    expect(t, containsAll(['Alice', 'Welcome to Grassroots', 'WAITING FOR YOU', 'Chess', 'YOUR WORLD']));
    expect(t.where((x) => x.startsWith('You have 2 people, 2 contracts')), hasLength(1));
    expect(t, containsAll(['Home', 'People', 'Contracts', 'Activities']));
    final ops = ui.draw(world, '', w, h);
    Directory('build').createSync(recursive: true);
    File('build/shell-home.svg').writeAsStringSync(toSvg(ops, w, h));
  });

  test('the tabs at the foot go to their starts', () {
    expect(tap('', w ~/ 8 * 3, h - 30), 'sel:people');
    expect(tap('people/person:bob', w ~/ 8 * 3, h - 30), 'sel:people');
    expect(tap('people', 20, h - 30), 'sel:home');
  });

  test('a list puts what waits first; a row opens its page; back goes up', () {
    final t = texts('activities');
    expect(t.indexOf('Chess'), lessThan(t.indexOf('Groups')));
    expect(tap('activities', 100, 64 + 30), 'sel:activities/act:chess');
    expect(tap('activities/act:chess', 10, 30), 'sel:activities');
  });

  test("an activity's page is the contract's own UI, in a slot", () {
    final slot = ui.draw(world, 'activities/act:chess', w, h).whereType<SlotOp>().single;
    expect(slot.index, 1);
    expect(slot.y, 64);
    expect(slot.h, h - 64 - 64);
  });

  test("a person's page and a contract's page; adding someone draws what home asks", () {
    expect(texts('people/person:bob'), containsAll(['Bob', 'START SOMETHING', 'Invite Bob']));
    expect(tap('people/person:bob', 150, 64 + 8 + 72 + 4 + 36 + 36), 'pick:invite:chess:bob', reason: 'what waits first');
    expect(tap('people/person:bob', 150, 64 + 8 + 30), 'pick:input:person:bob');
    expect(texts('contracts/contract:chess'), containsAll(['Chess', 'contract']));
    expect(texts('people/add'), contains('Add someone'));
    expect(texts('people/add/more'), containsAll(['THE DIRECTORY', 'List me', 'Unlist me', 'ADVANCED', 'Trust a compiler']));
  });

  test('the About page, from Home: its title, headings, and paragraphs', () {
    expect(tap('', w - 30, 32), 'sel:home/about');
    final t = texts('home/about');
    expect(t, containsAll(['You and this app', 'Alice', 'Copy', 'LOOK AND LAYOUT', 'Standard', 'Night', 'Your agent', 'Packages on this phone', 'WHAT IS GRASSROOTS HERE', 'This is a test build.']));
    expect(t, contains('ab12cd34ef56 … cd34ef56ab12'));
    expect(tap('home/about', 100, 64 + 12 + 30), 'pick:input:me');
    expect(tap('home/about', 340, 64 + 12 + 108), startsWith('pick:copy:ab12'));
    expect(tap('home/about', 100, 64 + 12 + 144 + 36 + 52 + 20), 'pick:theme:night-ui');
    final ops = ui.draw(world, 'home/about', w, 1400);
    File('build/shell-about.svg').writeAsStringSync(toSvg(ops, w, 1400));
  });

  test('Add someone: what home asks, nearby, by link, and More', () {
    final t = texts('home/add');
    expect(t, containsAll(['ASKING YOU', 'Carol wants to be your friend.', 'Yes', 'No', 'NEARBY', 'Eve', 'Befriend', 'BY LINK', 'Make an invitation link', 'Open a link you got', 'More']));
    final ops = ui.draw(world, 'home/add', w, h);
    File('build/shell-add.svg').writeAsStringSync(toSvg(ops, w, h));
    final picks = <String>{};
    for (var y = 64; y < h - 64; y += 8) {
      for (var x = 4; x < w; x += 24) {
        final r = tap('home/add', x, y);
        if (r.startsWith('pick:')) picks.add(r);
      }
    }
    expect(picks, containsAll(['pick:answer:7:yes', 'pick:answer:7:no', 'pick:answer:9:befriend', 'pick:request:open_place',
        'pick:request:close_place', 'pick:request:invite_link', 'pick:paste-link']));
    expect(ui.draw(world, 'home/add/more', w, h).whereType<SlotOp>(), isEmpty, reason: 'no form of the program drawn raw');
  });

  test('a long page scrolls: drawn below the screen, seen through the window between head and bar', () {
    final ops = ui.draw(world, 'home/about', w, h);
    final sc = scrollOf(ops)!;
    expect([sc.y, sc.h, sc.from], [64, h - 128, h]);
    expect(sc.most, greaterThan(0));
    // Packages on this phone, below the window at first, is tapped once the page is scrolled to its end.
    final row = ops.whereType<TextOp>().firstWhere((t) => t.text == 'Packages on this phone');
    final at = row.y - sc.from + sc.y - sc.most;
    final r = ui.tap(world, 'home/about', w, h, 100, at, scroll: sc.most);
    expect(r is TapSelect && r.selection == 'home/about/packages', isTrue);
    expect(ops.last is TextOp || ops.any((o) => o is EndOp), isTrue);
    expect(scrollOf(ui.draw(world, 'activities/act:chess', w, h)), isNull, reason: 'a slot page does not scroll');
  });

  test('the store: the apps the phone carries, Get where not installed, Open where installed', () {
    expect(texts('contracts/store'), containsAll(['Get more contracts', 'Chess', 'Coins', 'Open', 'Get']));
    final picks = <String>{};
    for (var y = 64; y < h - 64; y += 8) {
      for (var x = 300; x < w; x += 30) {
        picks.add(tap('contracts/store', x, y));
      }
    }
    expect(picks, containsAll(['pick:get:coins', 'sel:contracts/store/act:chess']));
  });

  test('More: the directory and the advanced requests, each asked by a form the host shows', () {
    final picks = <String>{};
    for (var y = 64; y < h - 64; y += 8) {
      for (var x = 300; x < w; x += 30) {
        picks.add(tap('home/add/more', x, y));
      }
    }
    expect(picks, containsAll(['pick:ask:list:Email/t,Name/t', 'pick:request:unlist', 'pick:ask:trust:Compiler key/k', 'pick:ask:vouch:Key/k']));
  });

  test('the grid layout: apps as tiles and people as faces on home, no bar at the foot', () {
    final g = UiHost(examplePackage('grid-ui'));
    final t = [for (final o in g.draw(world, '', w, h)) if (o is TextOp) o.text];
    expect(t, containsAll(['Hello, Alice', 'APPS', 'Groups', 'Chess', 'Get more', 'PEOPLE', 'Bob', 'Dana', 'Add']));
    expect(t, isNot(contains('Activities')), reason: 'no bar');
    expect(t, contains('2 things wait for you'));
    final r = g.tap(world, '', w, h, 16 + 1 * ((w - 32) ~/ 4) + 20, 64 + 12 + 40 + 56 + 36 + 20);
    expect(r is TapSelect && r.selection == 'home/act:chess', isTrue);
    File('build/grid-home.svg').writeAsStringSync(toSvg(g.draw(world, '', w, h), w, h));
  });

  test('packages: each with its version, what it is, its hash', () {
    expect(texts('home/about/packages'), containsAll(['Packages', 'chess 1.0.0', '11 functions · fa576538de · 120 KB']));
  });

  test('the tabs the style keeps', () {
    final t = [
      for (final o in ui.draw(world, '', w, h, style: 'TABS ARE People.')) if (o is TextOp) o.text
    ];
    expect(t, contains('People'));
    expect(t, isNot(contains('Contracts')));
  });
}
