/// The registers of a clause take time in proportion to their number.
///
/// Until 2026-12-30 each of the two register files grew by a constant, so N
/// registers written in order were copied N/8 or N/16 times over: a clause
/// that the vGLP compiler prints for the app of Digital Organisation has about
/// 490,000 registers, and its scene took 178 s, against 26 s (IVMAT T3,
/// 2026-12-30 03:00 UTC).
library;

import 'package:glp_runtime/bytecode/runner.dart';
import 'package:glp_runtime/runtime/terms.dart';
import 'package:test/test.dart';

void main() {
  // The bound is loose: a million registers take a small part of a second,
  // and took minutes.
  const n = 1000000;
  const bound = Duration(seconds: 4);

  void within(String what, void Function() run) {
    final sw = Stopwatch()..start();
    run();
    expect(sw.elapsed, lessThan(bound), reason: what);
  }

  test('a million clause registers, from 0 upwards', () {
    final vars = ClauseVars();
    within('clause registers', () {
      for (var i = 0; i < n; i++) {
        vars[i] = i;
      }
    });
    expect([vars[0], vars[16], vars[n - 1], vars[n]], [0, 16, n - 1, null]);
    vars.clear();
    expect([vars[0], vars[n - 1]], [null, null]);
  });

  test('a million anonymous variables, from -1 downwards', () {
    final vars = ClauseVars();
    within('anonymous variables', () {
      for (var i = 1; i <= n; i++) {
        vars[-i] = i;
      }
    });
    expect([vars[-1], vars[-n], vars[-n - 1], vars[0]], [1, n, null, null]);
    vars.clear();
    expect([vars[-1], vars[-n]], [null, null]);
  });

  test('a goal of a million arguments', () {
    final regs = RegisterFile();
    within('argument registers', () {
      for (var i = 0; i < n; i++) {
        regs[i] = ConstTerm(i);
      }
    });
    expect(regs.toList(), hasLength(n));
    regs[2] = null;
    regs.clear();
    expect([regs[0], regs[n - 1]], [null, null]);
    expect(regs.toList(), isEmpty);
  });
}
