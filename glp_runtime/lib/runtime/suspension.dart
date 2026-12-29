/// Shared Suspension Records (FCP Design)
/// One SuspensionRecord shared across multiple lists via wrapper nodes
/// Activated once, then disarmed to prevent double-activation
library;

import 'heap_fcp.dart' show HeapCell;
import 'machine_state.dart';

/// Shared suspension state (one per suspended goal)
/// Multiple SuspensionListNodes can point to the same record
class SuspensionRecord {
  /// The goal suspended, null once this record is disarmed.  In a run it is
  /// the goal's own record (goal_record.dart), which a binding puts back in
  /// the queue as it is.
  GoalRef? goal;
  final int resumePC; // Where to resume (kappa - procedure entry point)

  /// The goal's suspension set W (IGLP dglp.tex, Definition "dGLP Transition
  /// System"): a node for each reader the goal suspended on, in the order it
  /// suspended on them, linked by [SuspensionListNode.sibling].
  SuspensionListNode? readers;

  /// The place of this suspension in the order of the runtime's.
  int seq = 0;

  SuspensionRecord(int? goalId, this.resumePC)
      : goal = goalId == null ? null : GoalRef(goalId, resumePC);

  /// The record of a suspension of [goal], which goes on at its [GoalRef.pc].
  SuspensionRecord.of(GoalRef this.goal, this.seq) : resumePC = goal.pc;

  int? get goalId => goal?.id;

  /// Disarm this record (prevent future activation)
  void disarm() {
    goal = null;
  }

  /// The goal has gone on: its suspension set is taken apart, so that a node
  /// left on the list of a variable it no longer waits on reaches no other
  /// reader, nor what has since been written there.
  void leaveReaders() {
    var node = readers;
    readers = null;
    while (node != null) {
      final after = node.sibling;
      if (after == null) return;
      node.sibling = null;
      node = after;
    }
  }

  /// Check if this record is armed (can activate)
  bool get armed => goal != null;

  @override
  String toString() => 'SuspensionRecord(goal=$goalId, pc=$resumePC, armed=$armed)';
}

/// Wrapper node for linking shared records into suspension lists
/// Each reader cell stores a SuspensionListNode with independent 'next' pointers
/// Multiple nodes can point to the same SuspensionRecord (shared state)
class SuspensionListNode {
  final SuspensionRecord record;  // Points to shared record
  SuspensionListNode? next;       // List chain (independent per reader)

  /// The reader the goal suspended on by this node: the member of its
  /// suspension set, whose variable's writer has the node, or had it before
  /// that writer was bound to a reader and its suspensions went along the
  /// chain.  Null for a node made with none (a test's, or one a saved state
  /// has just been read into).
  HeapCell? reader;

  /// The tick at which some goal came to be suspended on [reader], and since
  /// when one has been without a break.
  int since;

  /// The next node of the goal's suspension set ([SuspensionRecord.readers]).
  SuspensionListNode? sibling;

  SuspensionListNode(this.record, [this.reader, this.since = 0]);

  /// Delegate to shared record
  bool get armed => record.armed;
  int? get goalId => record.goalId;
  int get resumePC => record.resumePC;

  @override
  String toString() => 'SuspensionListNode(record=$record)';
}
