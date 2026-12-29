/// Shared Suspension Records (FCP Design)
/// One SuspensionRecord shared across multiple lists via wrapper nodes
/// Activated once, then disarmed to prevent double-activation
library;

import 'machine_state.dart';

/// Shared suspension state (one per suspended goal)
/// Multiple SuspensionListNodes can point to the same record
class SuspensionRecord {
  /// The goal suspended, null once this record is disarmed.  In a run it is
  /// the goal's own record (goal_record.dart), which a binding puts back in
  /// the queue as it is.
  GoalRef? goal;
  final int resumePC; // Where to resume (kappa - procedure entry point)

  SuspensionRecord(int? goalId, this.resumePC)
      : goal = goalId == null ? null : GoalRef(goalId, resumePC);

  /// The record of a suspension of [goal], which goes on at its [GoalRef.pc].
  SuspensionRecord.of(GoalRef this.goal) : resumePC = goal.pc;

  int? get goalId => goal?.id;

  /// Disarm this record (prevent future activation)
  void disarm() {
    goal = null;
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

  SuspensionListNode(this.record);

  /// Delegate to shared record
  bool get armed => record.armed;
  int? get goalId => record.goalId;
  int get resumePC => record.resumePC;

  @override
  String toString() => 'SuspensionListNode(record=$record)';
}
