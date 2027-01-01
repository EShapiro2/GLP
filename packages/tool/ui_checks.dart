// The UI packages of the GCE contracts, chess-board and tens (examples/),
// as Section GCE of test/run_all_tests.sh checks them: each line a name, " = "
// and what the package draws or what a tap gives.  A square is tapped at its
// middle, on a board 400 wide and 432 high (a line above it).
// Usage: dart run tool/ui_checks.dart
import 'dart:convert';
import 'dart:io';

import 'package:glp_packages/glp_packages.dart';

Package example(String name) => Package.pack(
    Manifest.fromJson((jsonDecode(File('test/fixtures/packages/$name.json').readAsStringSync()) as Map).cast()),
    File('test/fixtures/packages/$name.wasm').readAsBytesSync());

String said(TapResult r) => switch (r) {
      TapNothing() => 'nothing',
      TapSelect(:final selection) => 'sel:$selection',
      TapPick(:final value) => 'pick:$value',
      TapSlot(:final index) => 'slot:$index',
    };

const first = 'pos([14, 12, 13, 15, 16, 13, 12, 14, 11, 11, 11, 11, 11, 11, 11, 11, 0, 0, 0, 0, 0, 0, 0, 0, '
    '0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 21, 21, 21, 21, 21, 21, 21, 21, '
    '24, 22, 23, 25, 26, 23, 22, 24], 1, cas(1, 1, 1, 1), -1, 0, [], 0)';
const pawn = 'pos([0, 0, 0, 0, 16, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, '
    '0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 11, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 26, 0, 0, 0], '
    '1, cas(0, 0, 0, 0), -1, 0, [], 0)';

void main() {
  final tens = UiHost(example('tens'));
  final lit = tens.draw('40', '', 400, 40).whereType<CircleOp>().where((c) => c.fill == '#f6e27a');
  print('Ptens lit = ${lit.length}');
  print('Vtens = ${said(tens.tap('0', '', 400, 40, 105, 20))}');
  print('Vnone = ${said(tens.tap('0', '', 400, 40, 125, 60))}');

  final board = UiHost(example('chess-board'));
  (int, int) at(int sq) => (sq % 8 * 50 + 25, 32 + (7 - sq ~/ 8) * 50 + 25);
  String tap(String v, String sel, int sq) {
    final (x, y) = at(sq);
    return said(board.tap(v, sel, 400, 432, x, y));
  }

  String square(List<DrawOp> ops, int sq) {
    final (x, y) = at(sq);
    final r = ops.whereType<RectOp>().firstWhere((r) => r.x <= x && x < r.x + r.w && r.y <= y && y < r.y + r.h);
    final g = ops.whereType<TextOp>().where((t) => t.x == x && t.y == y).map((t) => t.text).join();
    final shade = {'#f0d9b5': 'light', '#b58863': 'dark', '#f6e27a': 'on', '#b9d98a': 'hint'}[r.fill] ?? r.fill;
    return '$g $shade'.trim();
  }

  final p0 = board.draw(first, '', 400, 432);
  print('Pa8 = ${square(p0, 56)}');
  print('Pcaption = ${p0.whereType<TextOp>().first.text}');
  final p12 = board.draw(first, '12', 400, 432);
  print('Pb12 = ${square(p12, 12)}, ${square(p12, 20)}, ${square(p12, 28)}, ${square(p12, 36)}');
  print('Vone = ${tap(first, '', 12)}');
  print('Vsame = ${tap(first, '12', 12)}');
  print('Ve4 = ${tap(first, '12', 28)}');
  print('Vpromo = ${tap(pawn, '48', 56)}');
  final pq = board.draw(pawn, '48:56', 400, 432);
  print('Pq = ${square(pq, 56)}, ${square(pq, 48)}, ${square(pq, 40)}, ${square(pq, 32)}');
  print('Vq = ${tap(pawn, '48:56', 56)}');
  print('Vn = ${tap(pawn, '48:56', 48)}');
  print('Vr = ${tap(pawn, '48:56', 40)}');
  print('Vb = ${tap(pawn, '48:56', 32)}');
  print('Vx = ${tap(pawn, '48:56', 3)}');
}
