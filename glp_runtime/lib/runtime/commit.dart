import 'cells.dart';
import 'machine_state.dart';
import 'heap_fcp.dart';
import 'terms.dart';

class CommitOps {
  /// Apply tentative writer substitution σ̂w (FCP-exact two-cell semantics)
  /// 
  /// Per IGLP app:in-heap (Variable pairs; Suspension):
  /// - VarRef has only addr field
  /// - Use heap.isWriter/isReader to check cell type
  /// - Suspensions are on writer cells
  static List<GoalRef> applySigmaHatFCP({
    required HeapFCP heap,
    required CellTable sigmaHat,
  }) {
    final activations = <GoalRef>[];

    for (var i = 0; i < sigmaHat.length; i++) {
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
          final acts = heap.bindWriterToReader(writer, value.addr);
          activations.addAll(acts);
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
      final valueAsTerm = value is Term ? value : ConstTerm(value);
      final acts = heap.bindWriterNoCallback(writer, valueAsTerm);
      activations.addAll(acts);
    }

    // Re-dereference all bound cells that contain VarRef
    // This handles dependencies in σ̂w (e.g., W1002→V1005, W1005→value)
    for (var i = 0; i < sigmaHat.length; i++) {
      final cell = sigmaHat.cellAt(i);
      // Only process if still WrtTag with Pointer content (bound to another var)
      if (cell.tag == CellTag.WrtTag && cell.content is Pointer) {
        final targetAddr = (cell.content as Pointer).targetAddr;
        final derefResult = heap.derefAddr(targetAddr);

        if (derefResult is Term && derefResult is! VarRef) {
          // Target is now bound to ground - update this cell
          cell.content = derefResult;
          cell.tag = CellTag.ValueTag;
        }
      }
    }

    // Now fire all deferred callbacks after ALL bindings are complete
    // This ensures nested VarRefs in bound structures can be fully dereferenced
    // (a writer bound to a reader took its callback along, bindWriterToReader)
    for (var i = 0; i < sigmaHat.length; i++) {
      heap.firePendingCallback(sigmaHat.cellAt(i));
    }

    // And every observer whose writer this commit made known by resolving a
    // chain rather than by a bind call — the waking a `global_send` goal would
    // get from the suspension machinery if it were a goal (heap.fireBoundCallbacks).
    heap.fireBoundCallbacks();

    return activations;
  }
}
