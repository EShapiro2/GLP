/// The table of cells a clause try uses (runtime/cells.dart), against Dart's
/// own map and set, below and past the size at which it is searched by a map.
library;

import 'dart:math';

import 'package:glp_runtime/runtime/cells.dart';
import 'package:glp_runtime/runtime/heap_fcp.dart';
import 'package:test/test.dart';

void main() {
  final heap = HeapFCP();
  final cells = [for (var i = 0; i < 100; i++) heap.allocateVariable().$1];

  test('a CellTable is a map, and a set, in the order of entry', () {
    final rnd = Random(1);
    final table = CellTable(), set = CellTable();
    for (final size in [1, 3, 15, 16, 17, 40, 2, 90, 5]) {
      table.clear();
      set.clear();
      expect(table.isEmpty, isTrue);
      final map = <HeapCell, Object?>{};
      for (var step = 0; step < 4 * size; step++) {
        final c = cells[rnd.nextInt(size)];
        final value = rnd.nextInt(9) == 0 ? null : step;
        expect(set.add(c), !map.containsKey(c));
        table[c] = value;
        map[c] = value;
        expect(table.length, map.length);
      }
      expect(table.cells, map.keys.toList());
      expect(set.cells, table.cells);
      for (var i = 0; i < table.length; i++) {
        expect(table.valueAt(i), map[table.cellAt(i)]);
      }
      for (final c in cells) {
        expect(table.containsKey(c), map.containsKey(c));
        expect(table[c], map[c]);
      }
    }
  });
}
