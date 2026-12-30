/// The observers of a writer's binding, by which a `global_send` goal is woken
/// (HeapFCP.onBind): each is at the unbound writer its writer's chain ends at,
/// as a suspended goal is, and a commit examines only those of the writers it
/// binds (audit issue 339).
library;

import 'dart:math';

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

  test('over random chains, each commit fires exactly the callbacks whose '
      'writers it makes bound, each once, and a removed one never', () {
    for (var seed = 0; seed < 200; seed++) {
      final r = Random(seed);
      final heap = HeapFCP();
      final writers = <HeapCell>[], readers = <HeapCell>[];
      // What waits, by writer, and what has fired.
      final waiting = <HeapCell>{};
      final fired = <HeapCell>[];
      for (var i = 0; i < 30; i++) {
        final (w, rd) = heap.allocateVariable();
        writers.add(w);
        readers.add(rd);
      }
      // A writer is bound at most once, and to the reader of a later one, so
      // no cycle is made; a reader occurs once.
      final open = [for (var i = 0; i < 30; i++) i]..shuffle(r);
      final used = <int>{};
      while (open.isNotEmpty) {
        for (var k = r.nextInt(3); k > 0; k--) {
          // The callback is on the reader's one occurrence, as a link's is.
          final i = r.nextInt(30);
          final w = writers[i];
          if (used.contains(i) || heap.isFullyBound(w)) continue;
          used.add(i);
          waiting.add(w);
          heap.onBind(w, (_) => fired.add(w));
        }
        if (waiting.isNotEmpty && r.nextInt(10) == 0) {
          final w = waiting.elementAt(r.nextInt(waiting.length));
          // It sits on its writer, or has moved along the chain.
          final at = heap.bindCallbackTags.any((t) => identical(t.$1, w));
          if (at) {
            heap.removeBindCallback(w);
            waiting.remove(w);
          }
        }
        final sigma = <HeapCell, Object?>{};
        for (var k = 1 + r.nextInt(3); k > 0 && open.isNotEmpty; k--) {
          final i = open.removeLast();
          final later = [
            for (var j = i + 1; j < 30; j++)
              if (!used.contains(j)) j
          ];
          if (later.isNotEmpty && r.nextInt(3) > 0) {
            final j = later[r.nextInt(later.length)];
            used.add(j);
            sigma[writers[i]] = readers[j].ref;
          } else {
            sigma[writers[i]] = ConstTerm(i);
          }
        }
        fired.clear();
        commit(heap, sigma);
        final due = {for (final w in waiting) if (heap.isFullyBound(w)) w};
        expect(fired.toSet(), due, reason: 'seed $seed');
        expect(fired, hasLength(due.length), reason: 'seed $seed, once each');
        waiting.removeAll(due);
      }
      expect(waiting, isEmpty);
      expect(heap.bindCallbackTags, isEmpty);
    }
  });
}
