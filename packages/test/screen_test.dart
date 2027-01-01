// A screen drawn by UI packages only: the standard UI package with the app's
// UI style as its settings, and tic-tac-toe's board in its slot.
import 'dart:io';

import 'package:glp_packages/glp_packages.dart';
import 'package:test/test.dart';

import 'helpers.dart';

const style = '''COLOR IS PAPER.
Board IS DRAWN BY tictactoe-board.
Play IS PRIMARY.
Win IS CALLED "Claim the win".
Draw IS IN THE MENU.''';

const screen = Screen('g1 against bob', [
  'You play X',
  'Your turn',
], [
  ScreenValue('Board', 'tictactoe.Board', 'x..o.....', field: 'cell'),
], [
  ScreenAction('play', 'Play', fields: ['cell']),
  ScreenAction('win', 'Win'),
  ScreenAction('draw', 'Draw'),
]);

void main() {
  final host = ScreenHost(UiHost(examplePackage('standard-ui')),
      [UiHost(examplePackage('tictactoe-board'))], style);

  ButtonOp button(List<DrawOp> ops, String id) =>
      ops.whereType<ButtonOp>().firstWhere((b) => b.id == id);

  test('the style names the UI package of the board', () {
    expect(host.byType.keys, ['tictactoe.Board']);
  });

  test('the screen: title, facts, the board in its slot, the actions as buttons', () {
    final ops = host.draw(screen, '', 390, 760);
    expect(ops.whereType<TextOp>().map((t) => t.text), containsAll(['g1 against bob', 'Your turn']));
    expect(ops.whereType<CircleOp>(), isNotEmpty, reason: "bob's O is drawn by tictactoe-board");
    expect(button(ops, 'play').primary, isTrue);
    expect(button(ops, 'play').enabled, isFalse, reason: 'no cell chosen yet');
    expect(button(ops, 'win').label, 'Claim the win');
    expect(ops.whereType<ButtonOp>().where((b) => b.id == 'draw'), isEmpty, reason: 'Draw is in the menu');
    Directory('build').createSync();
    File('build/screen-1.svg').writeAsStringSync(toSvg(ops, 390, 760));
  });

  test('a tap on the board picks a cell; then Play plays it', () {
    // The board's slot: find it from the standard package's own list.
    final slot = UiHost(examplePackage('standard-ui'))
        .draw(screen.toJson(), '', 390, 760, style: style)
        .whereType<SlotOp>()
        .single;
    final third = slot.w ~/ 3;
    // The centre cell, 4.
    final t = host.tap(screen, '', 390, 760, slot.x + third + third ~/ 2, slot.y + third + third ~/ 2);
    expect(t, isA<ScreenSelect>().having((s) => s.selection, 'selection', 'cell=4'));
    final ops = host.draw(screen, 'cell=4', 390, 760);
    final play = button(ops, 'play');
    expect(play.enabled, isTrue);
    expect(play.label, 'Play (cell 4)');
    File('build/screen-2.svg').writeAsStringSync(toSvg(ops, 390, 760));
    final act = host.tap(screen, 'cell=4', 390, 760, play.x + 5, play.y + 5);
    expect(act, isA<ScreenAct>().having((a) => a.action, 'action', 'play').having((a) => a.fields, 'fields', {'cell': '4'}));
  });

  test('a taken cell picks nothing', () {
    final slot = UiHost(examplePackage('standard-ui'))
        .draw(screen.toJson(), '', 390, 760, style: style)
        .whereType<SlotOp>()
        .single;
    expect(host.tap(screen, '', 390, 760, slot.x + 5, slot.y + 5), isA<ScreenNothing>());
  });

  test('the menu opens and shows Draw', () {
    final ops0 = host.draw(screen, '', 390, 760);
    final m = button(ops0, 'menu');
    final t = host.tap(screen, '', 390, 760, m.x + 2, m.y + 2);
    expect(t, isA<ScreenSelect>().having((s) => s.selection, 'selection', 'menu'));
    expect(host.draw(screen, 'menu', 390, 760).whereType<ButtonOp>().map((b) => b.id), contains('draw'));
  });

  test('the same screen in the night style', () {
    final night = ScreenHost(UiHost(examplePackage('standard-ui')),
        [UiHost(examplePackage('tictactoe-board'))], style.replaceFirst('PAPER', 'NIGHT'));
    final ops = night.draw(screen, '', 390, 760);
    expect((ops.first as RectOp).fill, '#1e1e1e');
    File('build/screen-night.svg').writeAsStringSync(toSvg(ops, 390, 760));
  });
}
