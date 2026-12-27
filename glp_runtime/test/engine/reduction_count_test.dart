/// The number of a run's reductions, as the REPL's :reductions prints it.
///
/// Specification: a reduction is a goal reduced with a clause (the GLP paper,
/// glp.tex, Definition "GLP Goal/Clause Reduction"), so a goal taken from the
/// queue that suspends makes none.  The several reductions of one try, by the
/// tail calls of hand-assembled code, are counted in
/// test/bytecode/goal_formatting_test.dart; the compiler emits a spawn.  GLP's request of 2026-12-26 15:57 UTC.
/// Fixture: programs/tests/reduction_count/walk.glp.
library;

import 'dart:async';
import 'dart:io';

import 'package:test/test.dart';
import 'package:glp_runtime/engine/glp_engine.dart';
import 'package:glp_runtime/runtime/scheduler.dart';

final _root = File('../programs/self.glp').absolute.path;
final _fixture =
    File('../programs/tests/reduction_count/walk.glp').absolute.path;

/// A walk over a list of 60, past the tail-recursion budget of 26.
final _walk = 'walk([${List.filled(60, 'yes').join(',')}])';

/// The result of [goal], and the lines of its trace where [trace] is set.
Future<(ExecutionResult, List<String>)> _run(String goal,
    {bool trace = false}) async {
  final engine = GlpEngine(rootSelfGlpPath: _root)..loadFile(_fixture);
  engine.debugTrace = trace;
  final lines = <String>[];
  final result = await runZoned(() => engine.runGoal(goal),
      zoneSpecification:
          ZoneSpecification(print: (_, __, ___, line) => lines.add(line)));
  return (result, lines);
}

void main() {
  test('a tail-recursive loop counts each of its reductions, '
      'as many as the trace has', () async {
    final (r, trace) = await _run(_walk, trace: true);
    expect(r.status, ExecutionStatus.succeeded, reason: '${r.error}');
    final reduced = trace.where((l) => l.contains(':-')).length;
    expect(reduced, 61);
    expect(r.reductions, reduced);
  });

  test('a run that is not traced counts the same', () async {
    final (traced, _) = await _run(_walk, trace: true);
    final (plain, _) = await _run(_walk);
    expect(plain.reductions, traced.reductions);
    expect(plain.goalsRun, traced.goalsRun);
  });

  test('a try that suspends adds no reduction', () async {
    final (r, _) = await _run('p(X?), q(X)');
    expect(r.status, ExecutionStatus.succeeded, reason: '${r.error}');
    expect(r.reductions, 2, reason: 'q(X), and p(X?) at its second try');
    expect(r.goalsRun, 3);
    final (waiting, _) = await _run('p(X?)');
    expect(waiting.status, ExecutionStatus.suspended);
    expect(waiting.reductions, 0);
    expect(waiting.goalsRun, 1);
  });
}
