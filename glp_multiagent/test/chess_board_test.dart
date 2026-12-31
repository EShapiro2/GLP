/// The board of chess (lib/chess_board.dart).
library;

import 'dart:io';
import 'dart:ui' as ui;

import 'package:flutter/material.dart';
import 'package:flutter/rendering.dart';
import 'package:flutter/services.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/chess_board.dart';
import 'package:glp_multiagent/ui_runtime/term.dart';

/// The text of a position, as `term_to_string` prints it (chess.glp).
String position(Map<int, int> pieces, {int side = 1}) =>
    'pos([${[for (var i = 0; i < 64; i++) pieces[i] ?? 0].join(', ')}], '
    '$side, cas(1, 1, 1, 1), -1, 0, [], 0)';

final first = position({
  for (final (i, k) in const [4, 2, 3, 5, 6, 3, 2, 4].indexed) ...{
    i: 10 + k,
    8 + i: 11,
    48 + i: 21,
    56 + i: 20 + k,
  }
});

void main() {
  final picked = <ChessMove?>[];
  setUp(picked.clear);

  Future<void> show(WidgetTester t, String p,
          {int mine = 1, bool sees = false, double width = 360}) =>
      t.pumpWidget(MaterialApp(
          theme: ThemeData(
              colorScheme:
                  ColorScheme.fromSeed(seedColor: const Color(0xFF7552C4))),
          home: Scaffold(
              body: Center(
                  child: SizedBox(
                      width: width,
                      child: RepaintBoundary(
                          key: const Key('all'),
                          child: ChessBoard(
                              position: p,
                              mine: mine,
                              onPicked: sees ? null : picked.add)))))));

  Future<void> tap(WidgetTester t, String name) async {
    final square = 'abcdefgh'.indexOf(name[0]) + 8 * (int.parse(name[1]) - 1);
    await t.tap(find.byKey(Key('square $square')), warnIfMissed: false);
    await t.pump();
  }

  test('a position is read from its text, and nothing else is one', () {
    expect(ChessPosition.of(first)!.cells[4], 16);
    expect(ChessPosition.of(first)!.side, 1);
    for (final no in [
      '',
      'e4',
      'pos([], 1, cas(1, 1, 1, 1), -1, 0, [], 0)',
      first.replaceFirst('], 1,', '], 3,'),
      first.replaceFirst('14', '37'),
      first.replaceFirst('14', '17'),
    ]) {
      expect(ChessPosition.of(no), isNull, reason: no);
    }
    expect(formatTerm(const ChessMove(12, 28).on('b')),
        formatTerm(tryParseTerm('picked(b, move(12, 28, 0))')!));
  });

  testWidgets('two taps pick a move, and it may be another', (t) async {
    await show(t, first);
    await tap(t, 'e4'); // No piece of white's yet.
    await tap(t, 'e7');
    expect(picked, isEmpty);
    await tap(t, 'e2');
    expect(picked, isEmpty);
    await tap(t, 'e4');
    expect(picked, [const ChessMove(12, 28)]);
    await tap(t, 'e3');
    expect(picked.last, const ChessMove(12, 20));
    await tap(t, 'g1');
    expect(picked.last, isNull);
    await tap(t, 'f3');
    expect(picked.last, const ChessMove(6, 21));
    await tap(t, 'f3');
    expect(picked.last, isNull);
    // A new position begins again.
    await tap(t, 'f3');
    await show(t, position({12: 11, 60: 26}));
    await t.pump();
    expect(picked.last, isNull);
    final n = picked.length;
    await tap(t, 'e4');
    expect(picked, hasLength(n));
  });

  testWidgets('no move out of turn, nor on a board that is only seen',
      (t) async {
    await show(t, first, mine: 2);
    for (final s in ['e2', 'e4', 'e7', 'e5']) {
      await tap(t, s);
    }
    expect(picked, isEmpty);
    await show(t, first, sees: true);
    await tap(t, 'e2');
    await tap(t, 'e4');
    expect(picked, isEmpty);
  });

  testWidgets('the side of the owner is below', (t) async {
    Offset at(int square) => t.getCenter(find.byKey(Key('square $square')));
    await show(t, first);
    expect(at(0).dy, greaterThan(at(56).dy));
    expect(at(0).dx, lessThan(at(7).dx));
    await show(t, first, mine: 2);
    expect(at(0).dy, lessThan(at(56).dy));
    expect(at(0).dx, greaterThan(at(7).dx));
  });

  testWidgets('a pawn on the last rank becomes the piece that is picked',
      (t) async {
    await show(t, position({52: 11, 4: 16, 56: 26, 61: 24}));
    await tap(t, 'e7');
    await tap(t, 'f8');
    expect(picked, isEmpty);
    await t.tap(find.byKey(const Key('become 5')));
    await t.pump();
    expect(picked, [const ChessMove(52, 61, 5)]);
    await t.tap(find.byKey(const Key('become 2')));
    await t.pump();
    expect(picked.last, const ChessMove(52, 61, 2));
    await show(t, position({12: 21, 4: 16, 56: 26}, side: 2), mine: 2);
    await tap(t, 'e2');
    await tap(t, 'd1');
    expect(find.byKey(const Key('become 5')), findsOneWidget);
  });

  testWidgets('each square has its name and its piece for a screen reader',
      (t) async {
    final handle = t.ensureSemantics();
    await show(t, first);
    expect(find.bySemanticsLabel('e1 ♔'), findsOneWidget);
    expect(find.bySemanticsLabel('d8 ♛'), findsOneWidget);
    expect(find.bySemanticsLabel('e4'), findsOneWidget);
    handle.dispose();
  });

  testWidgets('its picture', (t) async {
    final out = Platform.environment['PICTURE'];
    if (out == null) return;
    final font = FontLoader('ChessGlyphs')
      ..addFont(rootBundle.load('assets/fonts/ChessGlyphs.ttf'));
    await t.runAsync(font.load);
    Future<void> keep(String name) async {
      final box = t.renderObject(find.byKey(const Key('all')))
          as RenderRepaintBoundary;
      await t.runAsync(() async {
        final image = await box.toImage(pixelRatio: 2);
        final png = await image.toByteData(format: ui.ImageByteFormat.png);
        File('$out/$name.png').writeAsBytesSync(png!.buffer.asUint8List());
      });
    }

    await show(t, first);
    await tap(t, 'g1');
    await tap(t, 'f3');
    await keep('white');
    await show(t, position({12: 21, 4: 16, 56: 26, 40: 15}, side: 2),
        mine: 2, width: 320);
    await tap(t, 'e2');
    await tap(t, 'd1');
    await keep('black');
  });
}
