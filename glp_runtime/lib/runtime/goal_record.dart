import 'dart:async' show Timer;

import 'package:glp_runtime/bytecode/runner.dart' show CallEnv;

import 'heap_fcp.dart' show HeapCell;
import 'machine_state.dart';
import 'suspension.dart' show SuspensionRecord;

/// A goal and what the runtime holds for it: its argument registers, its
/// program key and whether one was set, its module value and whether one was
/// set (null is a value), its tail budget, and the wait it began.
///
/// The record is the goal's own entry in the queue and in the suspension
/// records, as the process record of the FCP machine is: a goal is in the
/// queue, suspended, or being reduced, and whoever holds it holds this.  So
/// the scheduler, the runner and a binding that wakes the goal reach its state
/// by a reference, where until 2026-12-29 each found it in a hash map by the
/// goal's id.  As a [GoalRef] it is its id and the program counter it goes on
/// at.
class GoalRecord implements GoalRef {
  @override
  final GoalId id;

  /// The entry of the procedure the goal calls.  It is set where the goal is
  /// put in the queue or suspended, and stands while it is there.
  @override
  Pc pc;

  CallEnv? env;
  Object? _program = _unset;
  Object? _module = _unset;

  static const Object _unset = _Unset();

  /// The goal's place in the table of the goals held ([GoalTable]), and -1
  /// once it has ended.
  int slot = -1;

  /// The drain in which the goal last suspended, 0 for none, and the place in
  /// that drain's order of the first suspension since the goal last reduced
  /// (Scheduler.drainWithStatus).
  int suspendedInDrain = 0;
  int suspendedSince = 0;

  /// The suspension the goal is in, and null while it is in the queue or being
  /// reduced.
  SuspensionRecord? suspension;

  TailBudget? tail;
  GoalWait? wait;

  GoalRecord(this.id, [this.pc = 0]);

  bool get hasProgram => !identical(_program, _unset);
  Object? get program => hasProgram ? _program : null;
  set program(Object? p) => _program = p;

  bool get hasModule => !identical(_module, _unset);
  Object? get module => hasModule ? _module : null;
  set module(Object? m) => _module = m;

  /// Whether the runtime holds the goal: it has not ended.
  bool get held => slot >= 0;

  @override
  bool operator ==(Object other) =>
      identical(this, other) ||
      other is GoalRef && other.id == id && other.pc == pc;

  @override
  int get hashCode => Object.hash(id, pc);
}

final class _Unset {
  const _Unset();
}

/// A goal's tail budget, once it has made a tail call: what is left of it, and
/// the tick of the clock it was first set at, for the saved state's order.
class TailBudget {
  int left;
  final int seq;
  TailBudget(this.left, this.seq);
}

/// The wait a goal began under a time guard: the reader its timer binds, and
/// the tick of the clock it began at, for the saved state's order.
class GoalWait {
  final HeapCell reader;
  final int seq;

  /// The timer, while it has not fired; null once it has, and for a wait
  /// restored from a saved state, whose timer did not survive, until the
  /// restart arms it again ([GlpRuntime.rearmRestoredWaits]).
  Timer? timer;

  /// The time on the machine's clock at which the wait ends, and what its
  /// timer does when it fires; both null where [timer] is.  set_clock/1 arms
  /// the timer again by them ([GlpRuntime.setClock]).  But for a wait restored
  /// from a saved state, the deadline is the one saved with it, or null where
  /// its timer had fired and its firing was not yet applied, until the restart
  /// arms its timer again ([GlpRuntime.rearmRestoredWaits]; GLP Task 5a,
  /// requirement 5, 2026-12-17).
  int? deadline;
  void Function()? fire;

  GoalWait(this.reader, this.seq);
}

/// The goals the runtime holds, queued, suspended or being reduced, in the
/// order they were made: an array in which each goal knows its place, so one
/// that ends leaves without a search.  The places left empty are closed up
/// when they are more than half, so the array is at most some twice the goals
/// held, and the cost of closing up is shared by the goals that left.
class GoalTable {
  List<GoalRecord?> _at = List<GoalRecord?>.filled(64, null);
  int _end = 0;
  int _held = 0;
  GoalId _largest = -1;

  int get length => _held;
  bool get isEmpty => _held == 0;
  bool get isNotEmpty => _held != 0;

  /// The goals held, in the order they were made, as a list of its own.
  List<GoalRecord> get goals => [
        for (var i = 0; i < _end; i++)
          if (_at[i] case final g?) g
      ];

  void add(GoalRecord g) {
    if (_end == _at.length) {
      if (_held * 2 < _end) {
        _closeUp();
      } else {
        _at = List<GoalRecord?>.filled(2 * _end, null)..setRange(0, _end, _at);
      }
    }
    g.slot = _end;
    _at[_end++] = g;
    _held++;
    if (g.id > _largest) _largest = g.id;
  }

  /// Goal [g] has ended.
  void remove(GoalRecord g) {
    final i = g.slot;
    if (i < 0) return;
    _at[i] = null;
    g.slot = -1;
    _held--;
    if (i == _end - 1) {
      var n = i;
      while (n > 0 && _at[n - 1] == null) {
        n--;
      }
      _end = n;
    }
  }

  void _closeUp() {
    var n = 0;
    for (var i = 0; i < _end; i++) {
      final g = _at[i];
      if (g == null) continue;
      if (n != i) {
        _at[n] = g;
        g.slot = n;
      }
      n++;
    }
    if (_at.length > 64 && n * 4 < _at.length) {
      _at = List<GoalRecord?>.filled(_at.length >> 1, null)
        ..setRange(0, n, _at);
    } else {
      _at.fillRange(n, _end, null);
    }
    _end = n;
  }

  /// The goal of id [id], or null where none is held: a search from the newest
  /// goal back, for a caller that has an id and no record --- a host posting a
  /// goal, whose id is the newest, or a test.  The engine has the record.
  GoalRecord? find(GoalId id) {
    if (id > _largest) return null;
    for (var i = _end - 1; i >= 0; i--) {
      final g = _at[i];
      if (g != null && g.id == id) return g;
    }
    return null;
  }
}
