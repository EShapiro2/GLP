import 'dart:io';

import 'package:glp_packages/glp_packages.dart';
import 'package:test/test.dart';

import 'helpers.dart';

/// The first position, as the chess logic package gives it (`first`), the
/// text the chess rules in GLP printed (Chess-functions.glp, `first(X)`).
const first =
    'pos([14, 12, 13, 15, 16, 13, 12, 14, 11, 11, 11, 11, 11, 11, 11, 11, '
    '0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, '
    '0, 0, 0, 0, 0, 0, 0, 0, 21, 21, 21, 21, 21, 21, 21, 21, '
    '24, 22, 23, 25, 26, 23, 22, 24], 1, cas(1, 1, 1, 1), -1, 0, [], 0)';

/// White's pawn on b7 (49) to promote on b8 (57), a black knight on a8 (56),
/// black's king on h8 (63), white's king on e1 (4).
const promotion =
    'pos([0, 0, 0, 0, 16, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, '
    '0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, '
    '0, 0, 0, 0, 0, 0, 0, 0, 0, 11, 0, 0, 0, 0, 0, 0, '
    '22, 0, 0, 0, 0, 0, 0, 26], 1, cas(0, 0, 0, 0), -1, 0, [], 40)';

/// The middle of square [sq] on a board 400 wide, 432 high (a line above it).
(int, int) at(int sq) => (sq % 8 * 50 + 25, 32 + (7 - sq ~/ 8) * 50 + 25);

void main() {
  final view = UiHost(examplePackage('chess-board'));
  TapResult tap(String v, String sel, int sq) {
    final (x, y) = at(sq);
    return view.tap(v, sel, 400, 432, x, y);
  }

  test('the UI package draws and picks the types its manifest names', () {
    expect(view.draws, 'chess.Position');
    expect(view.picks, 'chess.Move');
  });

  test('draws the board, its 32 pieces, and who is to move above it', () {
    final ops = view.draw(first, '', 400, 432);
    expect(ops.whereType<RectOp>().length, 64);
    final texts = ops.whereType<TextOp>().map((t) => t.text).toList();
    expect(texts.first, 'White to move · move 1');
    expect(texts.where((t) => t == '♙').length, 8);
    expect(texts.where((t) => t == '♚').length, 1);
    Directory('build').createSync(recursive: true);
    File('build/chess-board.svg').writeAsStringSync(toSvg(ops, 400, 432));
  });

  test('a piece tapped shows where it may go; the square tapped next picks the move', () {
    expect(tap(first, '', 12), isA<TapSelect>().having((s) => s.selection, 'selection', '12'));
    final hints = view.draw(first, '12', 400, 432).whereType<RectOp>().where((r) => r.fill == '#b9d98a');
    expect(hints.length, 2, reason: 'e3 and e4');
    expect(tap(first, '12', 28), isA<TapPick>().having((p) => p.value, 'value', 'mv(12, 28, 0)'));
  });

  test('a square the piece may not go to starts again', () {
    expect(tap(first, '12', 36), isA<TapSelect>().having((s) => s.selection, 'selection', ''));
    expect(tap(first, '12', 6), isA<TapSelect>().having((s) => s.selection, 'selection', '6'));
  });

  test("a tap on an empty square or the other side's piece selects nothing", () {
    expect(tap(first, '', 28), isA<TapSelect>().having((s) => s.selection, 'selection', ''));
    expect(tap(first, '', 52), isA<TapSelect>().having((s) => s.selection, 'selection', ''));
    expect(view.tap(first, '', 400, 432, 450, 100), isA<TapNothing>());
  });

  test('a pawn to the last rank asks for its piece, offered on its file', () {
    final s = tap(promotion, '49', 57);
    expect(s, isA<TapSelect>().having((s) => s.selection, 'selection', '49:57'));
    final offered = view.draw(promotion, '49:57', 400, 432).whereType<TextOp>().map((t) => t.text);
    expect(offered, containsAll(['♕', '♘', '♖', '♗']));
    expect(tap(promotion, '49:57', 57), isA<TapPick>().having((p) => p.value, 'value', 'mv(49, 57, 5)'));
    expect(tap(promotion, '49:57', 49), isA<TapPick>().having((p) => p.value, 'value', 'mv(49, 57, 2)'));
    expect(tap(promotion, '49:57', 41), isA<TapPick>().having((p) => p.value, 'value', 'mv(49, 57, 4)'));
    expect(tap(promotion, '49:57', 33), isA<TapPick>().having((p) => p.value, 'value', 'mv(49, 57, 3)'));
  });

  test('text that is no position draws no board, and takes no tap', () {
    expect(view.draw('nonsense', '', 400, 432).where((o) => o is TextOp), isEmpty);
    expect(view.tap('nonsense', '', 400, 432, 25, 57), isA<TapNothing>());
  });

  test('a UI package is not a logic package', () {
    expect(() => UiHost(examplePackage('sinsq')), throwsA(anything));
  });

  test('tens: ten coins, those up to the amount lit; a tap picks a coin\'s worth', () {
    final tens = UiHost(examplePackage('tens'));
    expect(tens.draws, 'Integer');
    final lit = tens.draw('30', '', 400, 40).whereType<CircleOp>().where((c) => c.fill == '#f6e27a');
    expect(lit.length, 3);
    expect(tens.tap('30', '', 400, 40, 65, 20), isA<TapPick>().having((p) => p.value, 'value', '20'));
  });
}
