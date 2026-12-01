import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/ui_runtime/pictures.dart';

import 'programs_dir.dart';

void main() {
  test('chessboard: a picture of the first position, a piece tapped, a move picked', () {
    final p = Pictures(programsDir()).of('chessboard')!;
    const first = 'pos([14, 12, 13, 15, 16, 13, 12, 14, 11, 11, 11, 11, 11, 11, 11, 11, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 21, 21, 21, 21, 21, 21, 21, 21, 24, 22, 23, 25, 26, 23, 22, 24], 1, cas(1, 1, 1, 1), -1, 0, [], 0)';
    final pic = p.draw(first, const [12])!;
    expect(pic.cols, 8);
    expect(pic.caption, 'White to move · move 1');
    expect(pic.cells.length, 64);
    expect(pic.cells.first.tap, 56);
    expect(pic.cells.first.sym, '♜');
    expect(pic.cells.where((c) => c.shade == 'hint').map((c) => c.tap).toSet(), {20, 28});
    expect(pic.cells.firstWhere((c) => c.tap == 12).shade, 'on');
    expect(p.pick(const [12], first), isA<PickedMore>());
    expect(p.pick(const [52], first), isA<PickedNone>());
    final v = p.pick(const [12, 28], first);
    expect(v, isA<PickedValue>());
    expect((v as PickedValue).value, contains('], 2, cas(1, 1, 1, 1), 20, 0, [], 1)'));
    expect(p.draw(null, const [])!.cells.length, 64);
  });
}
