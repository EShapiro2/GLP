/// The suspended goals across a saved state, and the lists on the variables
/// that hold them (runtime.dart, [GlpRuntime.suspendGoal] and
/// [GlpRuntime.restoreState]; IGLP, Implementation Notes, "Persistence").
library;

import 'dart:math';
import 'dart:typed_data';

import 'package:glp_runtime/bytecode/runner.dart' show CallEnv;
import 'package:glp_runtime/runtime/heap_fcp.dart';
import 'package:glp_runtime/runtime/machine_state.dart';
import 'package:glp_runtime/runtime/runtime.dart';
import 'package:glp_runtime/runtime/saved_state.dart';
import 'package:glp_runtime/runtime/terms.dart';
import 'package:test/test.dart';

Uint8List _save(GlpRuntime rt, List<HeapCell> writers) {
  final w = StateWriter(
      programIdentity: Uint8List(32), agentName: 'a', agentKey: Uint8List(32));
  rt.saveState(w);
  for (final c in writers) {
    w.cell(c);
  }
  return w.finish();
}

(GlpRuntime, List<HeapCell>) _restore(Uint8List bytes, int writers) {
  final r = StateReader(bytes)..readTables(appModule: null);
  final rt = GlpRuntime()..restoreState(r);
  return (rt, [for (var i = 0; i < writers; i++) r.cell()]);
}

String _ref(GoalRef g) => '${g.id}@${g.pc}';

List<List<Object>> _entries(GlpRuntime rt) => [
      for (final e in rt.suspended.entries)
        [e.key.id, for (final g in e.value) _ref(g)]
    ];

void main() {
  test('a restored machine has the goals suspended as they were, and each '
      'binding wakes the same goals in the same order', () {
    final rnd = Random(20261229);
    for (var round = 0; round < 40; round++) {
      final rt = GlpRuntime();
      final pool = [for (var i = 0; i < 12; i++) rt.heap.allocateVariable()];
      // Some variables are bound to the readers of others, before or after
      // goals suspend on them, so that the lists go along the chains.
      final bound = <int>{};
      void chain() {
        final i = rnd.nextInt(6);
        if (!bound.add(i)) return;
        for (final a
            in rt.heap.bindWriterToReader(pool[i].$1, pool[6 + rnd.nextInt(6)].$2)) {
          rt.enqueueReactivatedGoal(a);
        }
      }

      void wake(GlpRuntime rt, HeapCell writer) {
        if (rt.heap.isFullyBound(writer)) return;
        for (final a in rt.heap.bindWriterConst(writer, 0)) {
          rt.enqueueReactivatedGoal(a);
        }
      }

      for (var step = 0; step < 30; step++) {
        switch (rnd.nextInt(8)) {
          case 0:
            chain();
          case 1:
            final i = 6 + rnd.nextInt(6);
            wake(rt, pool[i].$1);
            pool[i] = rt.heap.allocateVariable();
          default:
            final (w, r) = rt.heap.allocateVariable();
            rt.heap.bindWriterConst(w, step);
            final goal = rt.addGoal(CallEnv(args: {0: VarRef(r)}), 0)
              ..setProgram('main');
            rt.suspendGoalFCP(goal..pc = 100 + step, {
              for (var k = 0; k <= rnd.nextInt(3); k++)
                pool[rnd.nextInt(pool.length)].$2
            }.toList());
        }
      }

      final writers = [for (final (w, _) in pool) w];
      final bytes = _save(rt, writers);
      final (again, theirs) = _restore(bytes, writers.length);
      expect(_entries(again), _entries(rt));
      expect(again.goalsHeld, rt.goalsHeld);
      expect(again.gq.items.map(_ref).toList(), rt.gq.items.map(_ref).toList());
      expect(again.resolventGoals.map(_ref).toList(),
          rt.resolventGoals.map(_ref).toList());
      expect(_save(again, theirs), bytes);
      for (var i = 6; i < 12; i++) {
        expect(again.isSuspendedOn(theirs[i].pairedReader!),
            rt.isSuspendedOn(writers[i].pairedReader!));
        wake(rt, writers[i]);
        wake(again, theirs[i]);
        expect(again.gq.items.map(_ref).toList(),
            rt.gq.items.map(_ref).toList());
        expect(_entries(again), _entries(rt));
      }
      // What is in the queue is the record of a goal held.
      for (var g = again.gq.dequeue(); g != null; g = again.gq.dequeue()) {
        expect(again.goalOf(g), same(g));
      }
    }
  });

  test('the record of a goal that ended holds none of its arguments', () {
    final rt = GlpRuntime();
    final (_, r) = rt.heap.allocateVariable();
    final goal = rt.addGoal(CallEnv(args: {0: VarRef(r)}), 0);
    rt.goalEnded(goal);
    expect(goal.list, isNull);
    expect(goal.env, isNull);
    expect(rt.goalsHeld, 0);
  });
}
