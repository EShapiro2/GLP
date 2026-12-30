/// The observers of a writer's binding, by which a `global_send` goal is woken
/// (HeapFCP.onBind): each is at the unbound writer its writer's chain ends at,
/// as a suspended goal is, and a commit examines only those of the writers it
/// binds (audit issue 339).
library;

import 'package:glp_runtime/runtime/commit.dart';
import 'package:glp_runtime/runtime/heap_fcp.dart';
import 'package:glp_runtime/runtime/terms.dart';
import 'package:test/test.dart';

/// A heap that counts its dereferences.
class _CountingHeap extends HeapFCP {
  int derefs = 0;

  @override
  Object derefAddr(HeapCell startAddr) {
    derefs++;
    return super.derefAddr(startAddr);
  }
}

void main() {
  void commit(HeapFCP heap, Map<HeapCell, Object?> sigmaHat) =>
      CommitOps.applySigmaHatFCP(heap: heap, sigmaHat: sigmaHat);

  test('a commit that binds one writer costs the same with 1000 observers of '
      'others as with none', () {
    int derefsWith(int observers) {
      final heap = _CountingHeap();
      for (var i = 0; i < observers; i++) {
        heap.onBind(heap.allocateVariable().$1, (_) => fail('not bound'));
      }
      final (w, _) = heap.allocateVariable();
      heap.derefs = 0;
      commit(heap, {w: ConstTerm(1)});
      return heap.derefs;
    }

    expect(derefsWith(1000), derefsWith(0));
  });

  test('an observer registered on a writer bound to an unbound reader fires '
      'when the end of the chain is bound', () {
    final heap = HeapFCP();
    final (x, _) = heap.allocateVariable();
    final (y, yr) = heap.allocateVariable();
    final (z, zr) = heap.allocateVariable();
    commit(heap, {x: VarRef(yr)});
    final seen = <String>[];
    heap.onBind(x, (v) => seen.add('$v'), tag: x);
    commit(heap, {y: VarRef(zr)});
    expect(seen, isEmpty);
    commit(heap, {z: ConstTerm('a')});
    expect(seen, ['${ConstTerm('a')}']);
    commit(heap, {heap.allocateVariable().$1: ConstTerm('b')});
    expect(seen, hasLength(1), reason: 'it fires once');
  });

  test('an observer fires when one commit binds its writer to a reader and the '
      'writer of that reader to a value, in either order', () {
    for (final chainFirst in [true, false]) {
      final heap = HeapFCP();
      final (x, _) = heap.allocateVariable();
      final (y, yr) = heap.allocateVariable();
      final seen = <String>[];
      heap.onBind(x, (v) => seen.add('$v'), tag: x);
      commit(heap, chainFirst
          ? {x: VarRef(yr), y: ConstTerm(1)}
          : {y: ConstTerm(1), x: VarRef(yr)});
      expect(seen, ['${ConstTerm(1)}'], reason: 'chain first: $chainFirst');
    }
  });

  test('two observers whose chains end at one writer both fire, and removing '
      'the one tagged by that writer leaves the other', () {
    for (final remove in [false, true]) {
      final heap = HeapFCP();
      final (x, _) = heap.allocateVariable();
      final (y, yr) = heap.allocateVariable();
      final seen = <String>[];
      heap.onBind(y, (_) => seen.add('y'), tag: y);
      heap.onBind(x, (_) => seen.add('x'), tag: x);
      commit(heap, {x: VarRef(yr)});
      expect(heap.bindCallbackTags.map((e) => e.$2), [y, x]);
      if (remove) heap.removeBindCallback(y, tag: y);
      commit(heap, {y: ConstTerm(1)});
      expect(seen, remove ? ['x'] : ['y', 'x']);
    }
  });

  test('of the observers a restart put back, the next commit fires those whose '
      'writers are bound, and the others wait at the ends of their chains', () {
    final heap = HeapFCP();
    final (x, _) = heap.allocateVariable();
    final (y, yr) = heap.allocateVariable();
    final (z, zr) = heap.allocateVariable();
    final (u, _) = heap.allocateVariable();
    commit(heap, {x: VarRef(yr), u: VarRef(zr)});
    commit(heap, {y: ConstTerm(1)});
    final seen = <String>[];
    heap.restoreBindCallback(x, (_) => seen.add('x'), x);
    heap.restoreBindCallback(u, (_) => seen.add('u'), u);
    expect(heap.bindCallbackTags, hasLength(2));
    commit(heap, {heap.allocateVariable().$1: ConstTerm(0)});
    expect(seen, ['x']);
    commit(heap, {z: ConstTerm(2)});
    expect(seen, ['x', 'u']);
  });
}
