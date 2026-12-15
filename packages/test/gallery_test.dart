// Every page of the app's own screens, in each layout and in Night and Rose, written as SVGs to build/gallery/,
// for looking at them all at once.  Not a check: run with GALLERY=1.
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
  'layouts': [
    {'name': 'standard-ui', 'title': 'List', 'line': 'tabs at the foot'},
    {'name': 'grid-ui', 'title': 'Grid', 'line': 'apps as tiles'},
  ],
  'layout': 'standard-ui',
  'colors': [
    {'name': 'light', 'title': 'Light', 'line': ''},
    {'name': 'night', 'title': 'Night', 'line': ''},
    {'name': 'paper', 'title': 'Paper', 'line': ''},
  ],
  'color': 'light',
  'vouched': [
    {'id': '4f34963b', 'name': 'Grassroots Bot'},
  ],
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
  test('the gallery', () {
    Directory('build/gallery').createSync(recursive: true);
    const w = 390, h = 800;
    const pages = ['', 'home/add', 'home/add/more', 'people', 'people/person:bob', 'contracts', 'contracts/contract:chess',
      'contracts/store', 'activities', 'activities/act:chess', 'settings', 'settings/packages'];
    for (final layout in ['standard-ui', 'grid-ui']) {
      final ui = UiHost(examplePackage(layout));
      for (final (c, style) in [('night', 'COLOR IS NIGHT.'), ('rose', 'COLOR IS ROSE.')]) {
        for (final p in pages) {
          final ops = ui.draw(world, p, w, h, style: style);
          final name = p.isEmpty ? 'home' : p.replaceAll('/', '_').replaceAll(':', '-');
          File('build/gallery/$layout-$c-$name.svg').writeAsStringSync(toSvg(ops, w, h));
        }
      }
    }
  }, skip: Platform.environment['GALLERY'] == null);
}
