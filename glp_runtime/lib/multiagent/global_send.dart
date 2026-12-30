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

/// The holders of a link whose reader name is anchored here (IGLP, Definition
/// "madGLP Local State", H_p: "the recorded holders of each link whose reader
/// name is anchored at p"), each with the incarnation this end records of it,
/// or null where it records none.
///
/// The anchor exported the name to [exportedTo].  It records an agent whose
/// request was authorised, one that acknowledged a value that carries the name,
/// and one that it forwarded its own name to.  Delivery is unordered, so the
/// anchor "cannot tell the current holder from the past one: it sends the value
/// to each, a past holder discards it, and the current holder acknowledges"
/// (IGLP, "Requests and Acknowledgements").  Once another agent is recorded,
/// [exportedTo] has forwarded the reader: no value goes to it, until it
/// requests the value, having received the reader back.  Where the anchor
/// exports the reader [again] under the name, having received it back, this
/// does not hold: the request may be of a holder from before, and the value
/// goes to [exportedTo] too.
class LinkHolders {
  /// The agent the anchor exported the name to.
  final String exportedTo;

  final int? _exportedIncarnation;

  /// Whether the anchor had exported the reader under the same name before.
  final bool again;

  /// The holders recorded since, in order, one recorded again being the last.
  final Map<String, int?> _recorded = {};

  LinkHolders(this.exportedTo, [this._exportedIncarnation, this.again = false]);

  /// The holders recorded, the last recorded last.
  Iterable<String> get recorded => _recorded.keys;

  /// The agents the value goes to.
  Iterable<String> get receivers => [
        if (_recorded.isEmpty || again && !_recorded.containsKey(exportedTo))
          exportedTo,
        ..._recorded.keys,
      ];

  /// The holder as far as the anchor knows: the one recorded last.
  String get last => receivers.last;

  /// The incarnation recorded of [last].
  int? get lastIncarnation => incarnationOf(last);

  /// Whether the anchor gave the name to [agent] or recorded it as a holder: a
  /// request of [agent] is then not held (IGLP, "Held Links").
  bool contains(String agent) =>
      agent == exportedTo || _recorded.containsKey(agent);

  int? incarnationOf(String agent) =>
      _recorded[agent] ?? (agent == exportedTo ? _exportedIncarnation : null);

  /// Record [agent], in [incarnation] where it is known.
  void record(String agent, int? incarnation) {
    final known = incarnationOf(agent);
    _recorded.remove(agent);
    _recorded[agent] = incarnation ?? known;
  }

  /// Take [agent] off the holders recorded.
  void drop(String agent) => _recorded.remove(agent);

  void save(StateWriter w) {
    w.str(exportedTo);
    w.uint(_exportedIncarnation ?? 0);
    w.boolean(again);
    w.uint(_recorded.length);
    for (final MapEntry(key: agent, value: e) in _recorded.entries) {
      w.str(agent);
      w.uint(e ?? 0);
    }
  }

  static LinkHolders restore(StateReader r) {
    int? incarnation() {
      final e = r.uint();
      return e == 0 ? null : e;
    }

    final holders = LinkHolders(r.str(), incarnation(), r.boolean());
    for (var i = r.uint(); i > 0; i--) {
      final agent = r.str();
      holders._recorded[agent] = incarnation();
    }
    return holders;
  }

  @override
  String toString() => '$receivers';
}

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

  /// The agents the value goes to when it is known.  For a reader name
  /// anchored here, the holders of the link ([LinkHolders]); for an
  /// imported writer, the anchor, in the incarnation the name carries.
  final LinkHolders holders;

  /// The holder recorded last: the one the value is globalized for, and the
  /// agent at the other end of the link as far as this end knows.
  String get destination => holders.last;

  /// The incarnation this end records of [destination], or null where it
  /// records none.
  int? get otherIncarnation => holders.lastIncarnation;

  GlobalSendGoal({
    required this.readerAddr,
    required this.globalName,
    required String destination,
    int? otherIncarnation,
    bool again = false,
  }) : holders = LinkHolders(destination, otherIncarnation, again);

  GlobalSendGoal._(this.readerAddr, this.globalName, this.holders);

  /// Create from a GlobalSendSpawn (conversion from spawn info to goal): a
  /// goal of an imported writer records the anchor's incarnation, the name's.
  factory GlobalSendGoal.fromSpawn(GlobalSendSpawn spawn) {
    return GlobalSendGoal(
      readerAddr: spawn.readerAddr,
      globalName: spawn.globalName,
      destination: spawn.destAgent,
      otherIncarnation: spawn.otherIncarnation,
      again: spawn.again,
    );
  }

  @override
  String toString() =>
      'GlobalSendGoal(reader=$readerAddr, name=$globalName, to=$holders)';
}

/// Result of firing a global_send goal
///
/// Contains the message to be sent and any new goals spawned
/// for nested variables in the value.
class GlobalSendFiredResult {
  /// The global name for the message (G in "G := T")
  final GlobalName globalName;

  /// The agents the value goes to ([GlobalSendGoal.holders]), which the
  /// pending value of a reader name then has.
  final LinkHolders holders;

  /// The holder recorded last, the one the value was globalized for.
  String get destination => holders.last;

  /// The incarnation the goal recorded of [destination].
  int? get otherIncarnation => holders.lastIncarnation;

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
    required this.holders,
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

  /// The pending goals again, by the names of their links.
  final Map<GlobalName, GlobalSendGoal> _byLink = {};

  GlobalSendRegistry(this.agentId);

  /// Register a goal to watch a reader
  ///
  /// If the reader is already known (bound), the goal should fire immediately.
  /// This is handled by the caller checking the reader state before registering.
  void register(GlobalSendGoal goal) {
    removeGoalFor(goal.readerAddr);
    _goals[goal.readerAddr] = goal;
    _byLink[goal.globalName] = goal;
  }

  /// Register multiple goals from spawn information
  void registerSpawns(List<GlobalSendSpawn> spawns) {
    for (final spawn in spawns) {
      register(GlobalSendGoal.fromSpawn(spawn));
    }
  }

  /// Check if there's a goal watching this reader address
  bool hasGoalFor(HeapCell readerAddr) => _goals.containsKey(readerAddr);

  /// Record [holder] among the holders of the link [globalName], in
  /// [incarnation] where given, if a not-yet-fired goal for the link exists.
  /// Returns false when none does: the value was already produced, or the link
  /// never existed here.
  bool recordHolder(GlobalName globalName, String holder, {int? incarnation}) {
    final goal = _byLink[globalName];
    if (goal == null) return false;
    goal.holders.record(holder, incarnation);
    return true;
  }

  /// The not-yet-fired goal of the link [globalName], or null.
  GlobalSendGoal? goalForLink(GlobalName globalName) => _byLink[globalName];

  /// Get the goal watching this reader address (if any)
  GlobalSendGoal? getGoalFor(HeapCell readerAddr) => _goals[readerAddr];

  /// Whether a not-yet-fired goal exists for the link [globalName].
  ///
  /// With a pending value, this distinguishes a live link from a closed one:
  /// a request matching neither is stale and is dropped rather than held.
  bool hasGoalForLink(GlobalName globalName) =>
      _byLink.containsKey(globalName);

  /// Remove the goal for the link [globalName], if any, and return it.
  ///
  /// Used when a link is refused: `'_authorise_link'` releases "the link's
  /// entry, record, and global_send goal at p".
  GlobalSendGoal? removeGoalForLink(GlobalName globalName) {
    final goal = _byLink[globalName];
    return goal == null ? null : removeGoalFor(goal.readerAddr);
  }

  /// Remove the goal watching this reader address, if any.
  ///
  /// Spec (Definition Globalize, case 4): re-exporting an imported writer
  /// "removes the record and the global_send goal watching Y?" — the exporting
  /// agent leaves the link, so its goal must not fire.
  GlobalSendGoal? removeGoalFor(HeapCell readerAddr) {
    final goal = _goals.remove(readerAddr);
    if (goal != null && identical(_byLink[goal.globalName], goal)) {
      _byLink.remove(goal.globalName);
    }
    return goal;
  }

  /// The goals registered.
  Iterable<GlobalSendGoal> get all => _goals.values;

  /// Remove every goal [test] holds of, and return them: the retirement of
  /// link ends (IGLP db0a117, Definition "Retire": "from R_q the global_send
  /// goal of the link").
  List<GlobalSendGoal> retireWhere(bool Function(GlobalSendGoal) test) {
    final gone = [for (final g in _goals.values) if (test(g)) g];
    for (final g in gone) {
      removeGoalFor(g.readerAddr);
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
    final goal = removeGoalFor(writerAddr);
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
      goals: this,
    );

    // Convert spawns to goals
    final newGoals = globalizeResult.spawns
        .map((s) => GlobalSendGoal.fromSpawn(s))
        .toList();

    return GlobalSendFiredResult(
      globalName: goal.globalName,
      holders: goal.holders,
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
  /// link's name and the holders it sends to (IGLP, Implementation Notes, "Persistence";
  /// Definition global_send Predicate puts the goal in the resolvent).
  void saveState(StateWriter w) {
    w.uint(_goals.length);
    for (final goal in _goals.values) {
      w.cell(goal.readerAddr);
      goal.globalName.save(w);
      goal.holders.save(w);
    }
  }

  /// Read back what [saveState] wrote, into a registry fresh from
  /// construction.  The goals' callbacks are the heap's, put back by the
  /// agent's context ([MadContext.restoreState]).
  void restoreState(StateReader r) {
    _goals.clear();
    _byLink.clear();
    for (var i = r.uint(); i > 0; i--) {
      final readerAddr = r.cell();
      final globalName = GlobalName.restore(r);
      register(GlobalSendGoal._(readerAddr, globalName,
          r.version < 12 ? _holdersBefore12(r) : LinkHolders.restore(r)));
    }
  }

  /// The holders of a goal of a state before version 12, which kept the last
  /// recorded with its incarnation, and then the requesters recorded: the last
  /// recorded is again the last.
  static LinkHolders _holdersBefore12(StateReader r) {
    final last = r.str();
    final lastIncarnation = r.boolean() ? r.uint() : null;
    final holders = LinkHolders(last, lastIncarnation);
    final requesters = r.uint();
    for (var j = requesters; j > 0; j--) {
      final q = r.str();
      // A state before version 11 kept no incarnation of a requester.
      final e = r.version < 11 ? 0 : r.uint();
      holders.record(q, e == 0 ? null : e);
    }
    if (requesters > 0) holders.record(last, lastIncarnation);
    return holders;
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
