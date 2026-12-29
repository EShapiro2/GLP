/// The tables and sets of cells a clause try uses (runtime/cells.dart), against
/// Dart's own map and set, below and past the size at which they are searched
/// by an index; and the table of the goals held (runtime/goal_record.dart).
library;

import 'dart:math';

import 'package:glp_runtime/runtime/cells.dart';
import 'package:glp_runtime/runtime/goal_record.dart';
import 'package:glp_runtime/runtime/heap_fcp.dart';
import 'package:test/test.dart';

void main() {
  final heap = HeapFCP();
  final cells = [for (var i = 0; i < 100; i++) heap.allocateVariable().$1];

  List<(HeapCell, Object?)> pairs(CellTable t) =>
      [for (var i = 0; i < t.length; i++) (t.cellAt(i), t.valueAt(i))];

  test('a CellTable is a map in the order of entry, at any size', () {
    final rnd = Random(1);
    final table = CellTable();
    for (final size in [1, 3, 16, 17, 40, 2, 90, 5]) {
      table.clear();
      expect(table.isEmpty, isTrue);
      final ref = <HeapCell, Object?>{};
      for (var step = 0; step < 4 * size; step++) {
        final c = cells[rnd.nextInt(size)];
        final value = rnd.nextInt(9) == 0 ? null : step;
        table[c] = value;
        ref[c] = value;
        expect(table.length, ref.length);
      }
      expect(pairs(table), [for (final e in ref.entries) (e.key, e.value)]);
      for (final c in cells) {
        expect(table.containsKey(c), ref.containsKey(c));
        expect(table[c], ref[c]);
      }
    }
  });

  test('a CellSet is a set in the order of addition, at any size', () {
    final rnd = Random(2);
    final set = CellSet();
    for (final size in [1, 3, 16, 17, 40, 2, 90, 5]) {
      set.clear();
      expect(set, isEmpty);
      final ref = <HeapCell>{};
      for (var step = 0; step < 4 * size; step++) {
        final c = cells[rnd.nextInt(size)];
        if (rnd.nextInt(4) == 0) {
          expect(set.remove(c), ref.remove(c));
        } else {
          expect(set.add(c), ref.add(c));
        }
      }
      expect(set.toList(), ref.toList());
      expect(set.toSet(), ref);
      for (final c in cells) {
        expect(set.contains(c), ref.contains(c));
      }
    }
  });

  test('a GoalTable holds the goals in the order they were made', () {
    final rnd = Random(3);
    final table = GoalTable();
    final ref = <int, GoalRecord>{};
    var next = 1;
    for (var step = 0; step < 20000; step++) {
      // The goals held grow for a while, then shrink, and so on.
      final grow = step ~/ 2500 % 2 == 0 ? 7 : 3;
      if (ref.isEmpty || rnd.nextInt(10) < grow) {
        final g = GoalRecord(next++);
        table.add(g);
        ref[g.id] = g;
      } else {
        final id = ref.keys.elementAt(rnd.nextInt(min(ref.length, 50)));
        final g = ref.remove(id)!;
        table.remove(g);
        expect(g.held, isFalse);
        table.remove(g); // one that has ended is not there
      }
      expect(table.length, ref.length);
      if (step % 500 == 0) {
        expect(table.goals, ref.values.toList());
        for (var id = 0; id <= next; id += 7) {
          expect(table.find(id), same(ref[id]));
        }
      }
    }
  });
}
