/// Three goals that the table of term matching decides (GLP-Spec
/// appendix-term-matching.tex, Definition "Term Matching"), and that the engine
/// decided otherwise until 2026-12-30, when one implementation of the table
/// replaced an executor for each head instruction.
library;

import 'dart:io';

import 'package:glp_runtime/engine/glp_engine.dart';
import 'package:glp_runtime/runtime/scheduler.dart' show ExecutionStatus;
import 'package:test/test.dart';

void main() {
  final engine =
      GlpEngine(rootSelfGlpPath: File('../programs/self.glp').absolute.path);
  setUpAll(() =>
      expect(engine.loadFile('../programs/tests/matching/table.glp'), isTrue));

  test('row "Writer X1", column "Reader X2?": a head reader that occurs twice '
      'is assigned to both goal writers', () async {
    final r = await engine.runGoal('first(A, B, 5, R)');
    expect([for (final v in 'ABR'.split('')) '${r.bindings[v]}'],
        ['Const(5)', 'Const(5)', 'Const(one)']);
  });

  test('row "Term f1/n1", column "Term f2/n2": a module is no constant a',
      () async {
    final r = await engine.runGoal('module_is_a(R)');
    expect('${r.bindings['R']}', 'Const(no)');
  });

  test('a head variable assigned an unassigned reader is not known', () async {
    // k waits on B, which hold assigns once k has assigned R1.
    final r = await engine.runGoal('early(A, R)');
    expect(r.status, ExecutionStatus.suspended);
    expect(r.bindings['R'], isNull);
  });

  test('a body builds a structure of no arguments', () async {
    final r = await engine.runGoal('nullary(X)');
    expect('${engine.runtime.heap.dereference(r.bindings['X']!)}', 'g(f())');
  });
}
