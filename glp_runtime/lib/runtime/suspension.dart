/// Shared Suspension Records (FCP Design)
/// One SuspensionRecord shared across multiple lists via wrapper nodes
/// Activated once, then disarmed to prevent double-activation
library;

import 'machine_state.dart' show GoalRef;

/// Shared suspension state (one per suspended goal)
/// Multiple SuspensionListNodes can point to the same record
class SuspensionRecord {
  /// The goal, which resumes at its [GoalRef.pc] (kappa - procedure entry
  /// point); null once disarmed.
  GoalRef? goal;

  SuspensionRecord(this.goal);

  /// Disarm this record (prevent future activation)
  void disarm() {
    goal = null;
  }

  /// Check if this record is armed (can activate)
  bool get armed => goal != null;

  @override
  String toString() => 'SuspensionRecord(goal=${goal?.id}, pc=${goal?.pc}, armed=$armed)';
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

  @override
  String toString() => 'SuspensionListNode(record=$record)';
}
