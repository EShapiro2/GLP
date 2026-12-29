/// Global Send mechanism for madGLP
///
/// Implements the `global_send` goal that watches a reader and sends
/// its value to a remote agent when it becomes known.
///
/// See: IGLP Definition global_send Predicate (app:global-send)
library;

import 'package:glp_runtime/runtime/heap_fcp.dart' show HeapCell;
import 'package:glp_runtime/runtime/saved_state.dart';

import 'mad_helpers.dart';
import 'global_writers_table.dart';
import 'imported_writer_records.dart';

/// A pending global_send goal waiting for a reader to become known
///
/// Spawned symmetrically when:
/// - Globalizing a reader Y?: watches Y?, sends to destination
/// - Localizing _w(p,i): watches Y_q?, sends back to p
///
/// See: IGLP Definition global_send Predicate
class GlobalSendGoal {
  /// The writer address of the pair whose reader the goal watches: the key
  /// the registry and `heap.onBind` hold the goal under, which fires when the
  /// writer is bound.
  final HeapCell readerAddr;

  /// Global name identifying the link (_w(p,i) or _r(p,i))
  final GlobalName globalName;

  /// Agent to send the message to. For a reader-name link this is per-link
  /// runtime state — the link's last recorded holder — not a destination
  /// frozen at spawn: an authorised request or an acknowledgement records a
  /// holder and the value is globalized for it (spec §app:requests-acks).
  String destination;

  /// The incarnation this end records of the agent at the other end: for a goal of
  /// a reader name anchored here, the holder's, "the incarnation of the holder
  /// that the anchor's message exporting the name was addressed to, if it was
  /// addressed to one", and otherwise that of the first request or
  /// acknowledgement from the holder (IGLP 0e14c4a, after Definition "madGLP
  /// Local State"); for a goal of an imported writer, the anchor's, the incarnation in
  /// the name, which the goal's [globalName] carries and this repeats.
  int? otherIncarnation;

  /// The requesters the anchor recorded among the link's holders, in the
  /// order their requests were authorised (IGLP §app:requests-acks: "the
  /// anchor p records s among the link's holders").  Delivery is unordered, so
  /// the anchor "cannot tell the current holder from the past one: it sends
  /// the value to each, a past holder discards it, and the current holder
  /// acknowledges" — on production the value goes to [destination] and to
  /// every one of these.
  final List<String> requesters = [];

  /// The incarnation that the request of each of [requesters] carried, which
  /// the value sent to it is addressed to.
  final Map<String, int> requesterIncarnations = {};

  GlobalSendGoal({
    required this.readerAddr,
    required this.globalName,
    required this.destination,
    this.otherIncarnation,
  });

  /// Create from a GlobalSendSpawn (conversion from spawn info to goal): a
  /// goal of an imported writer records the anchor's incarnation, the name's.
  factory GlobalSendGoal.fromSpawn(GlobalSendSpawn spawn) {
    return GlobalSendGoal(
      readerAddr: spawn.readerAddr,
      globalName: spawn.globalName,
      destination: spawn.destAgent,
      otherIncarnation: spawn.otherIncarnation,
    );
  }

  @override
  String toString() =>
      'GlobalSendGoal(reader=$readerAddr, name=$globalName, dest=$destination)';
}

/// Result of firing a global_send goal
///
/// Contains the message to be sent and any new goals spawned
/// for nested variables in the value.
class GlobalSendFiredResult {
  /// The global name for the message (G in "G := T")
  final GlobalName globalName;

  /// Destination agent
  final String destination;

  /// The requesters recorded among the link's holders before the value was
  /// produced ([GlobalSendGoal.requesters]): the value goes to each of them as
  /// well as to [destination].
  final List<String> requesters;

  /// The incarnation each of [requesters] is recorded in
  /// ([GlobalSendGoal.requesterIncarnations]).
  final Map<String, int> requesterIncarnations;

  /// The incarnation the goal recorded of the agent at the other end
  /// ([GlobalSendGoal.otherIncarnation]), which the pending value then records.
  final int? otherIncarnation;

  /// The original value (before globalization)
  final Object? value;

  /// New goals spawned for nested variables in the value
  final List<GlobalSendGoal> newGoals;

  /// The extracted variables from the value (for globalize-term-with-result)
  final List<TermVar> extractedVariables;

  /// The globalize result (for globalize-term-with-result)
  final GlobalizeResult globalizeResult;

  GlobalSendFiredResult({
    required this.globalName,
    required this.destination,
    this.requesters = const [],
    this.requesterIncarnations = const {},
    this.otherIncarnation,
    required this.value,
    required this.newGoals,
    required this.extractedVariables,
    required this.globalizeResult,
  });
}

/// Registry for pending global_send goals
///
/// Maps reader addresses to goals waiting for those readers to become known.
/// When a writer is bound, call onWriterBound() to fire any matching goals.
///
/// See: IGLP app:in-heap, The global_send goal: registered as a callback,
/// fired at the end of a commit.
class GlobalSendRegistry {
  /// Agent ID for this registry (used when globalizing values)
  final String agentId;

  /// Pending goals indexed by reader address
  final Map<HeapCell, GlobalSendGoal> _goals = {};

  GlobalSendRegistry(this.agentId);

  /// Register a goal to watch a reader
  ///
  /// If the reader is already known (bound), the goal should fire immediately.
  /// This is handled by the caller checking the reader state before registering.
  void register(GlobalSendGoal goal) {
    _goals[goal.readerAddr] = goal;
  }

  /// Register multiple goals from spawn information
  void registerSpawns(List<GlobalSendSpawn> spawns) {
    for (final spawn in spawns) {
      register(GlobalSendGoal.fromSpawn(spawn));
    }
  }

  /// Check if there's a goal watching this reader address
  bool hasGoalFor(HeapCell readerAddr) => _goals.containsKey(readerAddr);

  /// Record [newHolder] as the holder of the link [globalName]: if a not-yet-
  /// fired goal for the link exists, update its destination and return true.
  /// Returns false when no goal matches (the value was already produced, or
  /// the link never existed here).
  ///
  /// Spec (madGLP Receive, Acknowledgement case): "The receiver records s as
  /// the holder of every link whose reader name anchored at the receiver
  /// occurs in V" — the destination consulted at send time is per-link
  /// runtime state.  A request records its requester by [recordRequester].
  bool redirectGoal(GlobalName globalName, String newHolder) =>
      recordHolder(globalName, newHolder);

  /// [redirectGoal], recording [incarnation] as the incarnation the end records of the
  /// holder where given (IGLP db0a117: "the incarnation carried by the first
  /// request, acknowledgement or value from the holder").
  bool recordHolder(GlobalName globalName, String newHolder, {int? incarnation}) {
    final goal = _entryForLink(globalName)?.value;
    if (goal == null) return false;
    goal.destination = newHolder;
    if (incarnation != null) goal.otherIncarnation = incarnation;
    return true;
  }

  /// The registry's entry of the not-yet-fired goal for the link [globalName],
  /// the first registered where there are several; null where there is none.
  MapEntry<HeapCell, GlobalSendGoal>? _entryForLink(GlobalName globalName) {
    for (final entry in _goals.entries) {
      if (entry.value.globalName == globalName) return entry;
    }
    return null;
  }

  /// Record the authorised [requester] among the holders of the link
  /// [globalName] (madGLP Receive, Request case; IGLP §app:requests-acks: "the
  /// anchor p records s among the link's holders"): if a not-yet-fired goal
  /// for the link exists, the requester becomes the holder the value is
  /// globalized for, and is kept among the requesters the value is sent to on
  /// production, so an earlier requester recorded before it still receives
  /// the value.  Returns false when no goal matches.
  bool recordRequester(GlobalName globalName, String requester,
      {int? incarnation}) {
    final goal = _entryForLink(globalName)?.value;
    if (goal == null) return false;
    goal.destination = requester;
    if (incarnation != null) goal.otherIncarnation = incarnation;
    if (incarnation != null) {
      goal.requesterIncarnations[requester] = incarnation;
    }
    if (!goal.requesters.contains(requester)) {
      goal.requesters.add(requester);
    }
    return true;
  }

  /// Get the goal watching this reader address (if any)
  GlobalSendGoal? getGoalFor(HeapCell readerAddr) => _goals[readerAddr];

  /// Whether a not-yet-fired goal exists for the link [globalName].
  ///
  /// With a pending value, this distinguishes a live link from a closed one:
  /// a request matching neither is stale and is dropped rather than held.
  bool hasGoalForLink(GlobalName globalName) =>
      _entryForLink(globalName) != null;

  /// Remove the goal for the link [globalName], if any, and return it.
  ///
  /// Used when a link is refused: `'_authorise_link'` releases "the link's
  /// entry, record, and global_send goal at p".
  GlobalSendGoal? removeGoalForLink(GlobalName globalName) {
    final entry = _entryForLink(globalName);
    return entry == null ? null : _goals.remove(entry.key);
  }

  /// Remove the goal watching this reader address, if any.
  ///
  /// Spec (Definition Globalize, case 4): re-exporting an imported writer
  /// "removes the record and the global_send goal watching Y?" — the exporting
  /// agent leaves the link, so its goal must not fire.
  GlobalSendGoal? removeGoalFor(HeapCell readerAddr) => _goals.remove(readerAddr);

  /// The goals registered.
  Iterable<GlobalSendGoal> get all => _goals.values;

  /// Remove every goal [test] holds of, and return them: the retirement of
  /// link ends (IGLP db0a117, Definition "Retire": "from R_q the global_send
  /// goal of the link").
  List<GlobalSendGoal> retireWhere(bool Function(GlobalSendGoal) test) {
    final gone = [for (final g in _goals.values) if (test(g)) g];
    for (final g in gone) {
      _goals.remove(g.readerAddr);
    }
    return gone;
  }

  /// Called when a writer is bound to a value.
  ///
  /// If there's a goal watching this writer's reader, fires the goal:
  /// 1. Removes the goal (one-shot)
  /// 2. Globalizes the value (may produce new goals for nested variables)
  /// 3. Returns the result with message info and new goals
  ///
  /// The caller is responsible for:
  /// - Actually sending the message to the destination
  /// - Registering any new goals returned
  ///
  /// Returns null if no goal was watching this writer.
  ///
  /// Goal atomicity (IGLP: the goal fires at the end of a commit): The
  /// globalization and message creation must happen atomically. New goals
  /// for nested variables must be registered before the current operation
  /// completes.
  GlobalSendFiredResult? onWriterBound({
    required HeapCell writerAddr,
    required Object? value,
    required GlobalWritersTable table,
    required ImportedWriterRecords records,
    required int localIncarnation,
    required List<TermVar> Function(Object?) extractVariables,
  }) {
    final goal = _goals.remove(writerAddr);
    if (goal == null) return null;

    // Globalize the value (may spawn new goals for nested variables, and may
    // forward imported writers occurring in it — Globalize case 4), the names
    // allocated in this agent's incarnation [localIncarnation]
    final variables = extractVariables(value);
    final globalizeResult = globalize(
      variables: variables,
      localAgent: agentId,
      localIncarnation: localIncarnation,
      remoteAgent: goal.destination,
      remoteIncarnation: goal.otherIncarnation,
      table: table,
      records: records,
    );

    // Convert spawns to goals
    final newGoals = globalizeResult.spawns
        .map((s) => GlobalSendGoal.fromSpawn(s))
        .toList();

    return GlobalSendFiredResult(
      globalName: goal.globalName,
      destination: goal.destination,
      requesters: List.unmodifiable(goal.requesters),
      requesterIncarnations: Map.unmodifiable(goal.requesterIncarnations),
      otherIncarnation: goal.otherIncarnation,
      value: value,
      newGoals: newGoals,
      extractedVariables: variables,
      globalizeResult: globalizeResult,
    );
  }

  /// Number of pending goals (for testing)
  int get pendingCount => _goals.length;

  /// Write the goals into the agent's saved state, in order of registration:
  /// each with the reader it watches, which is its key, written once, its
  /// link's name, the holder it sends to and the requesters recorded (IGLP, Implementation Notes, "Persistence";
  /// Definition global_send Predicate puts the goal in the resolvent).
  void saveState(StateWriter w) {
    w.uint(_goals.length);
    for (final goal in _goals.values) {
      w.cell(goal.readerAddr);
      goal.globalName.save(w);
      w.str(goal.destination);
      w.boolean(goal.otherIncarnation != null);
      if (goal.otherIncarnation != null) w.uint(goal.otherIncarnation!);
      w.uint(goal.requesters.length);
      for (final q in goal.requesters) {
        w.str(q);
        w.uint(goal.requesterIncarnations[q] ?? 0);
      }
    }
  }

  /// Read back what [saveState] wrote, into a registry fresh from
  /// construction.  The goals' callbacks are the heap's, put back by the
  /// agent's context ([MadContext.restoreState]).
  void restoreState(StateReader r) {
    _goals.clear();
    for (var i = r.uint(); i > 0; i--) {
      final readerAddr = r.cell();
      final globalName = GlobalName.restore(r);
      final destination = r.str();
      final goal = GlobalSendGoal(
        readerAddr: readerAddr,
        globalName: globalName,
        destination: destination,
        otherIncarnation: r.boolean() ? r.uint() : null,
      );
      for (var j = r.uint(); j > 0; j--) {
        final q = r.str();
        goal.requesters.add(q);
        // A state before version 11 kept no incarnation of a requester.
        final e = r.version < 11 ? 0 : r.uint();
        if (e > 0) goal.requesterIncarnations[q] = e;
      }
      _goals[goal.readerAddr] = goal;
    }
  }

  @override
  String toString() {
    final buf = StringBuffer('GlobalSendRegistry($agentId)\n');
    for (final entry in _goals.entries) {
      buf.writeln('  [${entry.key}] ${entry.value}');
    }
    return buf.toString();
  }
}
