// The chess logic package: the functions of the contract Chess, by the rules
// of examples/chess-rules.  tool/chess_differential.py checks the rules case
// by case against the rules in GLP they replace; here, a few by the host.
import 'package:glp_packages/glp_packages.dart';
import 'package:test/test.dart';

import 'helpers.dart';
import 'ui_test.dart' show first, promotion;

void main() {
  final p = examplePackage('chess');
  final store = tempStore()..put(p);
  final host = PackageHost(store, null);
  final chess = PackageHost.ref('chess', p.hash);
  Object call(String f, List<Object> a) => host.call(chess, f, a).single;

  test('the first position, white to move, no move made', () {
    expect(call('first', []), first);
    expect(call('side', [first]), 1);
    expect(call('mature', [first]), 0);
    expect(call('mate', [first]), 0);
    expect(call('autodraw', [first]), 0);
  });

  test('a legal move, and the position after it', () {
    expect(call('legal', ['mv(12, 28, 0)', first]), 1);
    expect(call('legal', ['mv(12, 36, 0)', first]), 0);
    final next = call('after', ['mv(12, 28, 0)', first]) as String;
    expect(next, startsWith('pos([14, 12, 13, 15, 16, 13, 12, 14, 11, 11, 11, 11, 0, 11, 11, 11'));
    expect(next, endsWith('], 2, cas(1, 1, 1, 1), 20, 0, [], 1)'));
    expect(call('side', [next]), 2);
  });

  test("fool's mate", () {
    var b = first;
    for (final m in ['mv(13, 21, 0)', 'mv(52, 36, 0)', 'mv(14, 30, 0)', 'mv(59, 31, 0)']) {
      expect(call('legal', [m, b]), 1, reason: m);
      b = call('after', [m, b]) as String;
    }
    expect(call('mate', [b]), 1);
    expect(call('autodraw', [b]), 0);
  });

  test('promotion names its piece', () {
    expect(call('legal', ['mv(49, 57, 0)', promotion]), 0);
    expect(call('legal', ['mv(49, 57, 2)', promotion]), 1);
    expect(call('legal', ['mv(49, 56, 5)', promotion]), 1);
  });

  test('text that is no position or no move is read as none', () {
    expect(call('side', ['nonsense']), 0);
    expect(call('legal', ['e2e4', first]), 0);
    expect(call('after', ['e2e4', first]), first);
  });
}
