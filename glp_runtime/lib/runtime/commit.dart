import 'machine_state.dart';
import 'heap_fcp.dart';
import 'terms.dart';
import 'writer_bindings.dart';

class CommitOps {
  /// Apply tentative writer substitution σ̂w given as a map: [applyBindings] of
  /// its pairs in order, checked first for a writer bound to a writer.
  static List<GoalRef> applySigmaHatFCP({
    required HeapFCP heap,
    required Map<HeapCell, Object?> sigmaHat,
  }) {
    // Defensive WxW validation before applying bindings
    for (final entry in sigmaHat.entries) {
      final value = entry.value;
      if (value is VarRef && heap.isWriter(value.addr)) {
        final clauseWriterId = entry.key;
        final queryWriterAddr = value.addr;
        // Check if both are unbound (WxW violation)
        if (!heap.isFullyBound(clauseWriterId) && !heap.isFullyBound(queryWriterAddr)) {
          throw StateError('WxW violation in applySigmaHatFCP: W$clauseWriterId → W$queryWriterAddr (both unbound)');
        }
      }
    }
    final bindings = WriterBindings();
    sigmaHat.forEach((cell, value) => bindings[cell] = value);
    return applyBindings(heap, bindings);
  }

  /// Apply the tentative writer substitution [sigmaHat] to the heap, and
  /// return the goals it wakes, in the order it wakes them.
  ///
  /// Per IGLP app:in-heap (Variable pairs; Suspension):
  /// - VarRef has only addr field
  /// - Use heap.isWriter/isReader to check cell type
  /// - Suspensions are on writer cells
  static List<GoalRef> applyBindings(HeapFCP heap, WriterBindings sigmaHat) {
    // Most commits wake no goal, and make no list.
    var activations = const <GoalRef>[];

    final n = sigmaHat.length;
    // Whether a writer was bound to a reader, its chain to be resolved below.
    var chained = false;

    for (var i = 0; i < n; i++) {
      final writer = sigmaHat.cellAt(i);
      var value = sigmaHat.valueAt(i);

      // Skip null values (writer declared but not bound in HEAD)
      if (value == null) continue;

      // Handle VarRef (IGLP app:in-heap, Binding):
      // - If reader address: use bindWriterToReader directly (no deref)
      // - If writer address: deref to get bound value, or error if unbound
      if (value is VarRef) {
        if (heap.isReader(value.addr)) {
          // Bind writer to another variable via reader (IGLP app:in-heap, Binding)
          chained = true;
          activations =
              _joined(activations, heap.bindWriterToReader(writer, value.addr));
          continue;
        } else if (heap.isWriter(value.addr)) {
          // σ̂w contains writer address - check if it's bound to ground
          final derefResult = heap.derefAddr(value.addr);
          if (derefResult is Term && derefResult is! VarRef) {
            value = derefResult;
          } else {
            // Unbound writer in σ̂w - this is a HEAD instruction bug
            throw StateError('σ̂w contains unbound writer address ${value.addr} - HEAD instruction bug');
          }
        }
      }

      // Bind writer to ground term WITHOUT firing callbacks
      // Callbacks are deferred until all bindings complete, ensuring nested VarRefs can be dereferenced
      activations = _joined(activations,
          heap.bindWriterNoCallback(writer, value is Term ? value : ConstTerm(value)));
    }

    // Re-dereference all bound cells that contain VarRef
    // This handles dependencies in σ̂w (e.g., W1002→V1005, W1005→value)
    if (chained) {
      for (var i = 0; i < n; i++) {
        final cell = sigmaHat.cellAt(i);
        final content = cell.content;
        // Only process if still WrtTag with Pointer content (bound to another var)
        if (cell.tag == CellTag.WrtTag && content is Pointer) {
          final derefResult = heap.derefAddr(content.targetAddr);
          if (derefResult is Term && derefResult is! VarRef) {
            // Target is now bound to ground - update this cell
            cell.content = derefResult;
            cell.tag = CellTag.ValueTag;
          }
        }
      }
    }

    // Now fire all deferred callbacks after ALL bindings are complete
    // This ensures nested VarRefs in bound structures can be fully dereferenced
    // (a writer bound to a reader took its callback along: bindWriterToReader).
    // And every observer whose writer this commit made known by resolving a
    // chain rather than by a bind call — the waking a `global_send` goal would
    // get from the suspension machinery if it were a goal (heap.fireBoundCallbacks).
    if (heap.hasBindCallbacks) {
      for (var i = 0; i < n; i++) {
        final value = sigmaHat.valueAt(i);
        if (value == null) continue;
        if (value is VarRef && heap.isReader(value.addr)) continue;
        heap.firePendingCallback(sigmaHat.cellAt(i));
      }
      heap.fireBoundCallbacks();
    }

    return activations;
  }

  /// [woken], with [more] after them: a list a binding returns is empty or its
  /// own, so the first that is not empty takes the others.
  static List<GoalRef> _joined(List<GoalRef> woken, List<GoalRef> more) {
    if (more.isEmpty) return woken;
    if (woken.isEmpty) return more;
    return woken..addAll(more);
  }
}
