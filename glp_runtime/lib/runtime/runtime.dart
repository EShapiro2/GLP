import 'dart:async' show Timer;

import 'machine_state.dart';
import 'heap_fcp.dart';
import 'suspend_ops.dart';
import 'body_kernels.dart';
import 'place_streams.dart';
import 'seam_declarations.dart';
import 'sim_clock.dart';
import 'saved_state.dart';
import 'terms.dart' show Term, ModuleTerm;
import 'package:glp_runtime/multiagent/identity.dart' show AgentSigner;
import 'package:glp_runtime/multiagent/glp_network.dart' show Application;
import 'package:glp_runtime/multiagent/mad_context.dart' show MadContext;
import 'package:glp_runtime/bytecode/runner.dart'
    show CallEnv, GoalRunner;

/// What the runtime holds for one goal ([GlpRuntime._goals]): its argument
/// registers, its program key and whether one was set, its module value and
/// whether one was set (null is a value), its tail budget and the reader of a
/// wait it began, the last two with the tick of the clock they were first set
/// at, for the saved state's order.
class GoalRecord {
  final GoalId id;
  CallEnv? env;
  Object? program;
  bool hasProgram = false;
  Object? module;
  bool hasModule = false;
  int? budget;
  int budgetSeq = 0;
  HeapCell? waitReader;
  int waitSeq = 0;

  /// The timer of the wait the goal began ([waitReader]), while it has not
  /// fired; null once it has, where the goal began none, and for a wait
  /// restored from a saved state, whose timer did not survive, until the
  /// restart arms it again ([GlpRuntime.rearmRestoredWaits]).
  Timer? waitTimer;

  /// The time on the machine's clock at which the wait the goal began ends,
  /// and what its timer does when it fires; both null where [waitTimer] is.
  /// set_clock/1 arms the timer again by them ([GlpRuntime.setClock]).  But
  /// for a wait restored from a saved state, the deadline is the one saved
  /// with it, or null where its timer had fired and its firing was not yet
  /// applied, until the restart arms its timer again
  /// ([GlpRuntime.rearmRestoredWaits]; GLP Task 5a, requirement 5,
  /// 2026-12-17).
  int? waitDeadline;
  void Function()? waitFire;

  GoalRecord(this.id);

  void setProgram(Object? p) {
    program = p;
    hasProgram = true;
  }

  void setModule(Object? m) {
    module = m;
    hasModule = true;
  }
}

class GlpRuntime {
  final HeapFCP heap;
  final GoalQueue gq;
  final BodyKernelRegistry bodyKernels;

  /// The runtime-registered runners, by program key: the Scheduler falls back
  /// to this map for a goal whose program key its own map does not hold, which
  /// is how `run/3` routes a launched goal to its module's ByteRunner.
  final Map<Object?, GoalRunner> runners = {};

  /// The state held for each goal in the queue or suspended, by its id: its
  /// argument registers, its program key, its module value (the ModuleTerm
  /// whose code the goal's PC indexes into, the `self_module`/`run`
  /// substrate: every goal carries its module, spawned goals inherit it), its
  /// tail budget and the reader of a wait it began.  One record per goal
  /// since 2026-11-01, in place of five maps keyed by the goal's id, each
  /// written at every spawn and read at every drain.  A record is made by the
  /// first setter called for its goal ([_goal]), which is the one for its
  /// registers, and goes with [goalEnded].
  final Map<GoalId, GoalRecord> _goals = <GoalId, GoalRecord>{};

  /// A clock of the setters, for the saved state: the lists it writes keep
  /// the order the old maps kept, first set first ([saveState]).
  int _goalSeq = 0;

  GoalRecord _goal(GoalId g) => _goals[g] ??= GoalRecord(g);

  /// The record of goal [g], or null where the runtime holds none for it.
  GoalRecord? goalRecordOf(GoalId g) => _goals[g];

  /// The goal-id counter.  Every goal takes its id from it --- a spawned goal,
  /// a goal run/3 activates, a REPL goal, the goal an agent's host
  /// posts at boot --- so no two goals share one.
  int nextGoalId = 1;

  /// The goal currently being reduced. The interpreter sets this immediately
  /// before invoking a body kernel, so a kernel (e.g. `self_module`) can reach
  /// its own goal's per-goal state through `rt` without the (rt, args) kernel
  /// signature carrying a goal handle.
  GoalId? currentGoalId;

  // Timer tracking for wait() guards
  int _pendingTimers = 0;
  int get pendingTimers => _pendingTimers;
  void incrementPendingTimers() => _pendingTimers++;
  void decrementPendingTimers() => _pendingTimers--;

  /// Where set, the host's: a wait's timer that fired is handed to it as an
  /// event of the agent's own, [apply] being the firing --- the binding of
  /// the wait's reader, which re-enqueues the goal waiting on it --- and the
  /// event's cycle applies it, reduces until quiescent and performs its
  /// Sends, as a delivered message's does.  IGLP, Implementation Notes,
  /// "Event-driven execution", lists an agent's events as the start, a
  /// delivered message, the person's act and a place event; a fired timer is
  /// one more, a point for the paper's owner (GLP Task 5a, 2026-12-17).
  /// Where it is not set, the firing is applied as the timer fires: the
  /// REPL's one machine, whose run waits on its queue while a timer is
  /// pending ([Scheduler.drainAsyncWithStatus]).  Until 2026-12-17 it was
  /// always applied so, and in an agent the goal it woke waited in the queue
  /// for the agent's next event: in a simulation none might come, and the
  /// boot settled with the goal unrun.
  void Function(void Function() apply)? waitFiredSink;

  /// The records of the goals whose wait's timer is armed and has not fired
  /// ([GoalRecord.waitTimer]), for [nextWaitFiring].
  final Set<GoalRecord> _armedWaits = {};

  /// The time on the system clock, in milliseconds since the epoch, at which
  /// the earliest armed wait's timer fires; null where none is armed.  A
  /// harness that waits for the timers due within a horizon reads it
  /// ([IsolateManager.settle]).  A wait's deadline is on the machine's clock
  /// ([machineNow]), which set_clock/1 may have put ahead of the system
  /// clock.
  int? get nextWaitFiring {
    int? next;
    for (final rec in _armedWaits) {
      final at = rec.waitDeadline! - _clockAhead;
      if (next == null || at < next) next = at;
    }
    return next;
  }

  // Wait state tracking for wait() guards: the reader the timer will signal
  // is the goal's record's ([GoalRecord.waitReader]); when the goal resumes,
  // it checks whether that reader is bound (the timer fired).

  // Suspension tracking: the goals blocked on each reader, the suspended set
  // S by reader (IGLP dglp.tex, Definition "dGLP Transition System")
  // Updated by suspendGoalFCP, cleared when goals reactivate
  final Map<HeapCell, Set<GoalRef>> suspended = <HeapCell, Set<GoalRef>>{};

  // The readers each goal in [suspended] waits on, its suspension set W: the
  // index by which a goal reactivated leaves [suspended] at the cost of its
  // own readers (dGLP Reduce, S' = S \ {(G, W) : G ∈ R}; IGLP dglp.tex,
  // Definition "dGLP Transition System").  Until 2026-10-02 it left by a
  // visit to every entry of [suspended], so a wakeup cost in the number of
  // goals suspended.
  final Map<GoalRef, Set<HeapCell>> _suspendedOn = <GoalRef, Set<HeapCell>>{};

  // F — the failed goals of the dGLP and madGLP Reduce transactions. A reduction
  // has three outcomes; a goal that fails joins F and the agent goes on reducing
  // the rest of its queue, since no transaction ends a computation. The
  // scheduler folds this into the run's status without stopping the drain.
  // Recorded as the text of the failed goal, which is what a diagnostic needs.
  final List<String> failedGoals = [];

  // madGLP context (set when running in multiagent mode)
  // Used by '_cold_send' kernel to access globalization infrastructure
  MadContext? madContext;

  /// The declared places and their event streams (place_streams.dart): the
  /// runtime's bookkeeping behind declare(place(P, R, E)) and remove(place(P)), kept
  /// whether a networking layer is bound or none is.
  late final PlaceStreams placeStreams = PlaceStreams(this);

  /// The nearby declarations and their presence streams, by proximity
  /// underlay name, `pan` or `lan`: the runtime's bookkeeping behind
  /// declare(nearby(U, S)) and remove(nearby(U)), fed and closed as a place's
  /// stream (GLP-Spec 210cee1, appendix-guards, "Networking seam"; IGLP
  /// b20951d, Definition "Seam Predicates" and the paragraph after it), kept
  /// whether a networking layer is bound or none is.
  late final PlaceStreams nearbyStreams = PlaceStreams(this);

  /// The format version of the saved state this machine was restored from, and
  /// the present version where it was restored from none.
  int restoredStateVersion = savedStateVersion;

  /// The reachable declaration and its stream, under the one key `wan`: the
  /// runtime's bookkeeping behind declare(reachable(S)) and remove(reachable),
  /// fed and closed as a place's stream (IGLP 7a3a34b, Definition "Seam
  /// Predicates" and the paragraph after it), kept whether a networking layer
  /// is bound or none is.  The key is that of the saved states, from the time
  /// when the stream had the sessions over the WAN alone.
  late final PlaceStreams reachableStreams = PlaceStreams(this);

  /// The public-address declaration and its stream, under the one key
  /// `wan`: the runtime's bookkeeping behind declare(public_address(S)) and
  /// remove(public_address), fed and closed as a place's stream (the GLP
  /// paper f265fec, appendix-guards, "Networking seam"; IGLP 07a2b00,
  /// Definition "Seam Predicates"), kept whether a networking layer is bound
  /// or none is.
  late final PlaceStreams publicAddressStreams = PlaceStreams(this);

  /// The network declaration and its stream, under the one key `local`: the
  /// runtime's bookkeeping behind declare(network(S)) and remove(network),
  /// fed and closed as a place's stream (the GLP paper f265fec,
  /// appendix-guards, "Networking seam"; IGLP 07a2b00, Definition "Seam
  /// Predicates"), kept whether a networking layer is bound or none is.
  late final PlaceStreams networkStreams = PlaceStreams(this);

  /// The declarations made to the networking layer that stand, kept so that
  /// a restart makes each to the new layer again (seam_declarations.dart;
  /// IGLP 0c77e47, Implementation Notes, "Persistence").
  final SeamDeclarations seamDeclarations = SeamDeclarations();

  /// The app whose program the agent runs and the app installed on the
  /// device, as the host gives them, which `self_app/2` assigns (GLP-Spec
  /// cce13ce, appendix-guards, "Networking seam"; IGLP 59c40e2, Definition
  /// "Seam Predicates"); they differ after an update the runtime refused.
  /// Null, or either null, where the host gives none.
  ({Application? running, Application? installed})? selfApps;

  /// The machine's simulated clock and its queue of pending tokens (GLP-Spec
  /// appendix-guards.tex at 5fd9a15, "Simulated time": "The clock is of one
  /// machine, as when_idle is"), behind '_start_clock', '_rated' and
  /// '_step_clock'.
  final SimClock simClock = SimClock();

  /// What this runtime holds of the agent's identity: the public key
  /// `self_key/1` answers and a certificate names, and a signature by the
  /// networking layer, which holds the private key and signs with it, for
  /// `sign/3` and the compiler's certificate (the GLP paper f265fec,
  /// appendix-guards, "Identity and signature"; IGLP 07a2b00, Implementation
  /// Notes, "The contract"; multiagent/identity.dart).  Set by the engine at
  /// construction, a [LayerSigner] over the agent's layer, or over a layer of
  /// the engine's own where it is given none ([GlpEngine.identity]); null in
  /// a bare runtime, which holds no key.  The runtime keeps no
  /// private key: a host makes the agent's key pair and hands it to the layer
  /// at its instantiation (IGLP, "Boot" and "Persistence").
  AgentSigner? identity;

  /// The name by which the runtime gives a program the key [hex], 64
  /// lowercase hex characters: the key itself over a real network, and in a
  /// simulation the readable name standing for it, so that one person is one
  /// name everywhere a program meets them, by self_key/1, signature/2,
  /// decompose_module/4, a presence and a message's sender alike (IGLP,
  /// Implementation Notes, "Simulation realisation"; Remark "Agent Names").
  /// Set by the host that binds a simulation's layer ([MadContext.network]).
  String Function(String hex) keyName = _keyItself;

  /// The key, 64 lowercase hex characters, a name the runtime gave a program
  /// stands for ([keyName]); the name itself where it names no key.
  String Function(String name) keyNamed = _keyItself;

  static String _keyItself(String k) => k;

  /// The person send_to_user/1 emits to, the '_output'/1 kernel's two ends
  /// (GLP-Spec appendix-guards.tex, "Output to the person": send_to_user(
  /// Stream) "emits each element of Stream to the person operating the
  /// agent").  Where [outputTermCallback] is set, a person's bridge is the
  /// person: it is handed each element whole, the ground term, and nothing is
  /// printed or read back.  Where it is not, a terminal is the person:
  /// [outputCallback], or stdout where that is not set either, is handed the
  /// element as a terminal shows it (body_kernels.dart, [formatGroundTerm]).
  /// Until 2026-10-11 there was the terminal alone, and a screen parsed what
  /// it printed.
  void Function(Term term)? outputTermCallback;
  void Function(String)? outputCallback;

  /// Clear wait state for a goal (after timer completes)
  void clearWaitState(int goalId) {
    _goals[goalId]?.waitReader = null;
  }

  /// The machine's clock (GLP-Spec appendix-guards.tex, "Clock access
  /// (now/1, set_clock/1)"): the system clock until set_clock(T) sets it to
  /// T, from which it runs on.  Kept as what the machine's clock is ahead of
  /// the system clock, in milliseconds; now/1 and the time guards read
  /// [machineNow].
  int _clockAhead = 0;

  /// Whether set_clock/1 may set this machine's clock: "the host that starts
  /// a machine says whether its clock may be set, and the application on a
  /// smartphone says it may not; there set_clock aborts" (the same
  /// paragraph).  A test and the REPL leave it so; [AgentRuntime], the
  /// machine of an agent on a smartphone, says it may not.
  bool clockSettable = true;
  int get machineNow => systemClock() + _clockAhead;

  /// The system clock, Unix milliseconds.  A test gives one of its own.
  int Function() systemClock = () => DateTime.now().millisecondsSinceEpoch;

  /// set_clock(T): the machine's clock reads [t], Unix milliseconds, and runs
  /// on from it.  A goal that waits by wait/1 or wait_until/1 waits for a
  /// time on this clock, so its timer is armed again for what is left of its
  /// wait, and fires at once where its time has come.
  void setClock(int t) {
    _clockAhead = t - systemClock();
    for (final rec in _goals.values) {
      final timer = rec.waitTimer;
      if (timer == null) continue;
      timer.cancel();
      rec.waitTimer = _waitTimer(rec.waitDeadline!, rec.waitFire!);
    }
  }

  Timer _waitTimer(int deadline, void Function() fire) {
    final left = deadline - machineNow;
    return Timer(Duration(milliseconds: left > 0 ? left : 0), fire);
  }

  /// The goal [goalId] began a wait ([Runtime.setWaitReader]) that ends when
  /// the machine's clock reads [deadline]; [fire] is run then.
  void startWaitTimer(int goalId, int deadline, void Function() fire) {
    final rec = _goal(goalId);
    rec.waitDeadline = deadline;
    rec.waitFire = fire;
    rec.waitTimer = _waitTimer(deadline, fire);
    _armedWaits.add(rec);
  }

  /// Arm the timer of the wait of the goal [goalId], on the reader [reader]
  /// whose writer is [writer], to fire when the machine's clock reads
  /// [deadline], at once where it reads that or later: the time guards'
  /// suspension does (runner.dart, `_waitOnTimer`), and the restart, for a
  /// wait it restored ([rearmRestoredWaits]).  The timer is pending until its
  /// firing is applied.  Until 2026-12-17 the guards' suspension armed it
  /// itself, and nothing armed a restored wait.
  void armWait(int goalId, int deadline, HeapCell writer, HeapCell reader) {
    // Track pending timer
    incrementPendingTimers();

    // Start timer that binds writer when it fires.  The goal's record keeps
    // it while it has not fired, so that a goal reduced with another clause,
    // or ended, cancels it ([Runtime.releaseWait]).
    startWaitTimer(goalId, deadline, () {
      waitTimerFired(goalId);
      // The firing: bind the writer, which re-enqueues the goal waiting on the
      // reader, and the timer is no longer pending.  An agent's host applies it
      // as an event of the agent's own, in a cycle of its own after the events
      // before it ([GlpRuntime.waitFiredSink]; IGLP, Implementation Notes,
      // "Event-driven execution", where a fired timer is one more event, a
      // point for the paper's owner); with no host it is applied now.  A goal
      // whose wait is over by the time it is applied --- reduced with another
      // clause, or ended, after the timer fired and before the host's cycle
      // came --- is not woken by it: its record no longer holds this reader
      // ([Runtime.releaseWait]), as a cancelled timer would not have woken it.
      // Until 2026-12-17 the firing was always applied as the timer fired, and
      // in an agent the goal it woke waited in the queue for the agent's next
      // event.
      void apply() {
        if (getWaitReader(goalId) == reader) {
          // Bind writer to 0 (any value works)
          final reactivated = heap.bindVariableConst(writer, 0);
          // Enqueue reactivated goals and clean up suspended map
          for (final goalRef in reactivated) {
            enqueueReactivatedGoal(goalRef);
          }
        }
        // Decrement pending timer count
        decrementPendingTimers();
      }

      final sink = waitFiredSink;
      if (sink == null) {
        apply();
      } else {
        sink(apply);
      }
    });
  }

  /// At a restart, arm again the timer of every restored goal that waits on
  /// one, in the order the waits began (GLP Task 5a, requirement 5, Dan,
  /// 2026-12-17: "upon restart and rearm the timers compare the last time
  /// they fired, with the current time, and if they should fire (current time
  /// >= last fire + time left or interval) they should fire").  A wait holds
  /// its deadline T, the machine's clock's time it ends at, saved with it:
  /// where the machine's clock, as wait_until/1 reads it ([machineNow]), is
  /// at or past T, the timer fires at once, and its firing is an event of the
  /// agent's as any fired timer's ([waitFiredSink]); otherwise it is armed
  /// for the time left, T minus now.  A wait saved with its timer fired and
  /// its firing not yet applied --- the application suspended when the timer
  /// fired, and the state saved again before it resumed --- holds no
  /// deadline ([waitTimerFired] cleared it) and is due: it fires at once.  A
  /// wait whose reader is bound is over, its goal woken, and is not armed.
  /// So a recurring timer, as a guardian's renewal, fires once at a restart
  /// that comes after its deadline, and its program arms the next as usual.
  /// The host calls it in the restart's cycle (AgentRuntime, `_Resume`).
  /// Until 2026-12-17 a restored goal waited on its timer's reader for ever:
  /// its timer did not survive the termination, and nothing armed it again.
  void rearmRestoredWaits() {
    final restored = [
      for (final g in _goals.values)
        if (g.waitReader != null && g.waitTimer == null) g
    ]..sort((a, b) => a.waitSeq.compareTo(b.waitSeq));
    for (final rec in restored) {
      final reader = rec.waitReader!;
      if (heap.isFullyBound(reader)) continue;
      final writer = heap.tryWriterForReader(reader);
      if (writer == null) {
        throw StateError('goal ${rec.id} waits on a timer whose reader has no '
            'writer');
      }
      armWait(rec.id, rec.waitDeadline ?? machineNow, writer, reader);
    }
  }

  /// The timer of [goalId]'s wait fired.
  void waitTimerFired(int goalId) {
    final rec = _goals[goalId];
    if (rec == null) return;
    rec.waitTimer = null;
    rec.waitDeadline = null;
    rec.waitFire = null;
    _armedWaits.remove(rec);
  }

  /// The wait of the goal [goalId] is over though its timer has not fired:
  /// the goal was reduced with a clause that does not wait on it, or ended.
  /// The timer is cancelled and no longer pending, and the wait's reader is
  /// forgotten.  wait(D) "suspends for D milliseconds then succeeds" and
  /// wait_until(T) "suspends until the current time is at or past timestamp
  /// T" (GLP-Spec appendix-guards.tex, the time guards): each is a guard of
  /// one clause, and once the goal is reduced with another clause no goal
  /// waits on the timer, so a run with no goal left ends.  Until 2026-11-12
  /// the timer stayed pending, and the run waited for it: tick([], 0). and
  /// tick(_, 1) :- wait(20000) | true., its stream closed after a second,
  /// answered after twenty-one (GSA #5, Code_inbox 2026-11-12 09:46 UTC,
  /// play_sovereign waiting on a wait_until of the next day).
  void releaseWait(int goalId) {
    final rec = _goals[goalId];
    if (rec == null) return;
    final timer = rec.waitTimer;
    if (timer != null) {
      timer.cancel();
      rec.waitTimer = null;
      rec.waitDeadline = null;
      rec.waitFire = null;
      _armedWaits.remove(rec);
      decrementPendingTimers();
    }
    rec.waitReader = null;
  }

  /// Set wait state for a goal
  void setWaitReader(int goalId, HeapCell readerId) {
    final rec = _goal(goalId);
    if (rec.waitReader == null) rec.waitSeq = ++_goalSeq;
    rec.waitReader = readerId;
  }

  /// Get the wait reader for a goal (if any)
  HeapCell? getWaitReader(int goalId) => _goals[goalId]?.waitReader;

  // when_idle (GLP-Spec appendix-guards.tex at e3a8d52, the time guards):
  // "when_idle suspends while the machine has a Reduce or a Communicate to
  // make, and succeeds when it has none."  A goal suspends on it as on wait/1:
  // on the reader of a fresh variable, whose writer the scheduler binds when
  // the machine is idle (Scheduler.drainWithStatus), which re-tries the goal.
  // Keyed by goal, in the order the goals first suspended on it.
  final Map<int, ({HeapCell writer, HeapCell reader})> _idleWaits = {};

  /// The machine has no Reduce and no Communicate to make (IGLP eadadcd,
  /// Implementation Notes, "The when_idle Guard": "The guard succeeds when
  /// the agent's run queue is empty and, in madGLP, its outbox too: a queued
  /// outbound message is a Communicate still to make").  The goal whose guard
  /// asks has been taken from the queue, so its own reduction is not counted.
  /// A message in a madGLP agent's outbox counts while it is one the agent's
  /// Send is enabled for, unsent and not held (Definition madGLP Send); a
  /// held message waits on authorise_link/2, not on the machine.
  /// A goal whose wait/1 or wait_until/1 has ended can be reduced ("no clause
  /// without when_idle can reduce another goal of the machine", the GLP paper,
  /// appendix-guards.tex, d50e65e), also before its timer's firing is applied,
  /// which puts it in the queue; every firing is followed by a drain.
  bool get isIdle {
    if (gq.length != 0) return false;
    if (_waitEnded) return false;
    final ctx = madContext;
    return ctx is! MadContext || !ctx.mp.hasSendable;
  }

  /// Some goal's wait has ended and its timer's firing is not applied yet: the
  /// timer fired and its firing waits to be applied, being pending and not
  /// armed, or the machine's clock reads its deadline or later.
  bool get _waitEnded {
    if (_pendingTimers == 0) return false;
    if (_pendingTimers > _armedWaits.length) return true;
    final now = machineNow;
    return _armedWaits.any((rec) => rec.waitDeadline! <= now);
  }

  /// The reader goal [goalId] suspends on while it waits on when_idle: the
  /// one it already waits on, or a fresh one, the goal then joining the end
  /// of the goals that wait.
  HeapCell idleReader(int goalId) {
    final w = _idleWaits[goalId];
    if (w != null) return w.reader;
    final (writer, reader) = heap.allocateVariable();
    _idleWaits[goalId] = (writer: writer, reader: reader);
    return reader;
  }

  /// Goal [goalId] has passed when_idle: it no longer waits on it.
  void clearIdleWait(int goalId) => _idleWaits.remove(goalId);

  // widowed_writer/1 and widowed_reader/1 (the GLP paper 07835e1, appendix-guards.tex, the guard table):
  // a goal whose guard asks whether a variable's pair occurs anywhere, and
  // finds it does, suspends as on when_idle: on the reader of a fresh
  // variable, whose writer the scheduler binds at quiescence once the watched
  // cell occurs nowhere ([wakeWidowed]), which re-tries the goal.  Keyed by
  // goal, each with the cell it watches, in the order the goals first
  // suspended.
  final Map<int, ({HeapCell writer, HeapCell reader, HeapCell watched})>
      _widowWaits = {};

  // The cell that [wakeWidowed] found to occur nowhere, by the goal it put
  // back in the queue for it, until the goal has passed the guard or ended.
  // What occurs nowhere never occurs again, the guard being monotonic.  It is
  // no part of the saved state: a goal restored is tried by a scan.
  final Map<int, HeapCell> _widowed = {};

  /// Whether [cell], a writer or a reader, occurs in the agent's state: in a
  /// goal of the resolvent, queued or suspended, other than [exceptGoal], the
  /// goal being reduced, or in a link end the agent holds --- the roots the
  /// state is saved from ([saveState], and in madGLP [MadContext.saveState])
  /// and every cell they reach by an occurrence, a pairing being none
  /// ([StateWriter.scan]).  A variable sent to another agent occurs in the
  /// global_send goal, the record or the table entry of its link, until the
  /// end is retired.  A reader some goal is suspended on occurs, every key of
  /// [suspended] being a root of the scan, so the state is scanned only for a
  /// cell no goal is suspended on: as a rule a question's reader has the goal
  /// that waits for the answer.
  /// A cell the scan at quiescence found to occur nowhere, for which goal
  /// [exceptGoal] is re-tried, occurs nowhere still, and is not scanned for
  /// again ([_widowed]).
  bool cellOccurs(HeapCell cell, {int? exceptGoal}) =>
      suspended.containsKey(cell) ||
      (!identical(_widowed[exceptGoal], cell) &&
          _occurrences({cell}, exceptGoal: exceptGoal).isNotEmpty);

  /// The cells of [sought] that occur in the agent's state.
  Set<HeapCell> _occurrences(Set<HeapCell> sought, {int? exceptGoal}) {
    final w = StateWriter.scan(sought, exceptGoal: exceptGoal);
    saveState(w);
    final ctx = madContext;
    if (ctx is MadContext) ctx.saveState(w, scanning: true);
    return w.occurrences();
  }

  /// The reader goal [goalId] suspends on while it waits on widowed_writer/1 and widowed_reader/1 for
  /// the cell [watched] to occur nowhere: the one it already waits on, or a
  /// fresh one.
  HeapCell widowReader(int goalId, HeapCell watched) {
    final w = _widowWaits[goalId];
    if (w != null && identical(w.watched, watched)) return w.reader;
    final (writer, reader) = heap.allocateVariable();
    _widowWaits[goalId] = (writer: writer, reader: reader, watched: watched);
    return reader;
  }

  /// Goal [goalId] has passed widowed_writer/1 and widowed_reader/1: it no longer waits on it.
  void clearWidowWait(int goalId) {
    _widowWaits.remove(goalId);
    _widowed.remove(goalId);
  }

  /// Some goal may be waiting on widowed_writer/1 and widowed_reader/1.
  bool get hasWidowWaits => _widowWaits.isNotEmpty;

  /// At quiescence, re-try every goal waiting on widowed_writer/1 and widowed_reader/1 whose watched cell
  /// now occurs nowhere in the agent's state: bind the writer of the reader
  /// it suspended on, which puts it back in the queue.  One scan of the state
  /// serves every wait, and none is made while a goal is suspended on each
  /// watched cell ([cellOccurs]).  True if a goal was re-tried.  An entry whose
  /// goal went on by another of its readers has no goal suspended on its
  /// reader, and is dropped first.
  bool wakeWidowed() {
    _widowWaits.removeWhere((_, w) => !suspended.containsKey(w.reader));
    if (_widowWaits.values.every((w) => suspended.containsKey(w.watched))) {
      return false;
    }
    final occurring =
        _occurrences({for (final w in _widowWaits.values) w.watched});
    var woke = false;
    for (final goalId in _widowWaits.keys.toList()) {
      final w = _widowWaits[goalId]!;
      if (occurring.contains(w.watched)) continue;
      _widowWaits.remove(goalId);
      _widowed[goalId] = w.watched;
      final reactivated = heap.bindVariableConst(w.writer, 0);
      for (final goalRef in reactivated) {
        enqueueReactivatedGoal(goalRef);
      }
      if (reactivated.isNotEmpty) woke = true;
    }
    return woke;
  }

  /// The number of goals whose state the runtime holds: those in the queue
  /// or suspended, once every goal that ended has left ([goalEnded]).
  int get goalsHeld => _goals.length;

  /// Some goal may be waiting on when_idle.  An entry whose goal has since
  /// been re-tried by another reader and gone on is counted until
  /// [wakeIdle] passes over it.
  bool get hasIdleWaits => _idleWaits.isNotEmpty;

  /// Re-try one goal that waits on when_idle, the one that has waited
  /// longest: bind the writer of the reader it suspended on, which puts it
  /// back in the queue.  One at a time, since the goal re-tried may make work
  /// for the machine, and then the next is not idle.  An entry whose goal was
  /// re-tried by another of its readers wakes nothing (its suspension record
  /// is disarmed) and is passed over.  True if a goal was re-tried.
  bool wakeIdle() {
    while (_idleWaits.isNotEmpty) {
      final goalId = _idleWaits.keys.first;
      final w = _idleWaits.remove(goalId)!;
      final reactivated = heap.bindVariableConst(w.writer, 0);
      for (final goalRef in reactivated) {
        enqueueReactivatedGoal(goalRef);
      }
      if (reactivated.isNotEmpty) return true;
    }
    return false;
  }

  GlpRuntime({HeapFCP? heap, GoalQueue? gq, BodyKernelRegistry? bodyKernels})
      : heap = heap ?? HeapFCP(),
        gq = gq ?? GoalQueue(),
        bodyKernels = bodyKernels ?? _createDefaultBodyKernels();

  /// Create body kernel registry with standard kernels registered
  static BodyKernelRegistry _createDefaultBodyKernels() {
    final registry = BodyKernelRegistry();
    registerStandardBodyKernels(registry);
    return registry;
  }

  /// Suspend goal using FCP-exact shared suspension records
  void suspendGoalFCP({
    required int goalId,
    required int kappa,
    required Set<HeapCell> readerVarIds,
  }) {
    // Track which readers have this goal suspended
    final goalRef = GoalRef(goalId, kappa);
    for (final readerId in readerVarIds) {
      suspended.putIfAbsent(readerId, () => <GoalRef>{}).add(goalRef);
    }
    if (readerVarIds.isNotEmpty) {
      _suspendedOn.putIfAbsent(goalRef, () => <HeapCell>{}).addAll(readerVarIds);
    }

    SuspendOps.suspendGoalFCP(
      heap: heap,
      goalId: goalId,
      kappa: kappa,
      readerVarIds: readerVarIds,
    );
  }

  /// One tail reduction of goal [g] spends one of its tail budget: true at
  /// zero, when the scheduler yields and the budget is reset to
  /// [tailRecursionBudgetInit].
  bool tailReduce(GoalId g) {
    final rec = _goal(g);
    final current = rec.budget ?? tailRecursionBudgetInit;
    final next = (current <= 0) ? 0 : current - 1;
    if (rec.budget == null) rec.budgetSeq = ++_goalSeq;
    if (next == 0) {
      rec.budget = tailRecursionBudgetInit;
      return true;
    } else {
      rec.budget = next;
      return false;
    }
  }

  int budgetOf(GoalId g) => _goals[g]?.budget ?? tailRecursionBudgetInit;

  void setGoalEnv(GoalId g, CallEnv env) {
    _goal(g).env = env;
  }

  CallEnv? getGoalEnv(GoalId g) => _goals[g]?.env;

  /// A new goal's record, its registers set: what a spawn makes in one step,
  /// setting its program and module on the record it returns.
  GoalRecord addGoal(GoalId g, CallEnv env) => _goal(g)..env = env;

  /// Goal [g] has ended: it reduced with no goal of its body continuing it, or
  /// it failed.  It is no longer in the queue or the suspended set (dGLP
  /// Transition System: a Reduce replaces the goal by its body, a Fail moves
  /// it to F, which keeps its text), so its argument registers, its program
  /// and module, its tail budget and any wait it began are dropped.  Until
  /// 2026-10-02 they were kept for the whole run, some 500 bytes a goal: 1.6
  /// of the 5 GB live at the end of a year of sGLP's 100-agent social graph.
  void goalEnded(GoalId g) {
    releaseWait(g);
    if (_widowed.isNotEmpty) _widowed.remove(g);
    _goals.remove(g);
  }

  void setGoalProgram(GoalId g, Object? program) {
    _goal(g).setProgram(program);
  }

  Object? getGoalProgram(GoalId g) => _goals[g]?.program;

  /// Set the module VALUE a goal runs (its ModuleTerm) — read back by
  /// `self_module`, inherited by spawned children.
  void setGoalModule(GoalId g, Object? module) {
    _goal(g).setModule(module);
  }

  /// Get the module VALUE a goal runs (its ModuleTerm), or null if unset.
  Object? getGoalModule(GoalId g) => _goals[g]?.module;

  /// The root self.glp's declared type-identity table (TGLP, Implementation
  /// Notes, "The tables"), keyed as the root's compiled code carries each
  /// procedure, `:p/n`: the table of the caller's scope for a goal that runs
  /// no module, one posted at the root with no program loaded, whose scope is
  /// the root's.  `find_type` reads it there (module_kernels.dart).  Built on
  /// first use by the engine that set it; null where none did.  Untyped, as
  /// [ModuleTerm.declaredTypes] is.
  Object? Function()? rootDeclaredTypes;

  /// A suspended goal re-enqueued through the activation its binding returns
  /// (IGLP, Implementation Notes, "Event-driven execution"): it goes back into
  /// the queue and leaves [suspended] as it is enqueued (dGLP Reduce, S' = S \
  /// {(G, W) : G ∈ R}).  This is the one path by which a woken goal is
  /// re-enqueued: every binding's activations, the runner's commit and
  /// body-structure bindings among them, go through it (GLP #11 Cowork,
  /// Code_inbox 2026-11-03 16:40 UTC, item 8; until 2026-11-05 the runner put
  /// them in the queue itself and the scheduler took them out of [suspended]
  /// when it took them, and until 2026-10-02 such a goal stayed in [suspended]
  /// for the rest of the run: after 30 days of sGLP's social graph the map
  /// held 464,267 goals, 631 of them suspended).  The state is stored between
  /// cycles (IGLP, "Persistence"), so the moment within a cycle at which the
  /// goal leaves [suspended] is not observed.
  void enqueueReactivatedGoal(GoalRef goal) {
    gq.enqueue(goal);
    _removeFromSuspended(goal);
  }

  // ===========================================================================
  // The agent's saved state (IGLP, Definition "Restart"; Implementation Notes,
  // "Persistence": "the resolvent with its goal identities and suspension
  // sets")
  // ===========================================================================

  /// Write the resolvent and what the runtime holds of each goal: the goal-id
  /// counter and the heap's serial counter; F, the failed goals, as text; the
  /// queue A in order; each goal held, queued or suspended, with its argument
  /// registers, its program and module and its tail budget; the suspended
  /// goals S, by reader and by goal, in the order they suspended (the
  /// suspension lists themselves are on the writer cells the state writes);
  /// the goals waiting on a timer, each with its wait's deadline, or on
  /// when_idle; and the declared places.
  /// Written at the end of an event cycle, when no goal is being reduced.
  void saveState(StateWriter w) {
    w.uint(nextGoalId);
    w.uint(heap.HP);
    w.uint(failedGoals.length);
    for (final f in failedGoals) {
      w.str(f);
    }
    final queued = gq.items.toList();
    w.uint(queued.length);
    for (final g in queued) {
      w.goalRef(g);
    }
    // The goals' registers, programs, modules, budgets and wait readers, each
    // list as the map it was until 2026-11-01 wrote it: the goals that have
    // the thing, first set first.  Registers, programs and modules are set
    // together, in the record's order; a budget and a wait reader begin
    // later, in the order of their clock ([_goalSeq]).
    // In a scan for widowed_writer/1 and widowed_reader/1 the goal being reduced is left out
    // ([StateWriter.scan], exceptGoal): its own arguments are no occurrence.
    final withEnv = [
      for (final g in _goals.values)
        if (g.env != null && g.id != w.exceptGoal) g
    ];
    w.uint(withEnv.length);
    for (final g in withEnv) {
      final env = g.env!;
      w.uint(g.id);
      w.uint(env.length);
      for (final MapEntry(key: slot, value: arg) in env.entries) {
        w.uint(slot);
        w.term(arg);
      }
    }
    final withProgram = [for (final g in _goals.values) if (g.hasProgram) g];
    w.uint(withProgram.length);
    for (final g in withProgram) {
      final program = g.program;
      if (program != null && program is! String) {
        throw StateError('goal ${g.id} runs a program keyed by '
            '${program.runtimeType}, which has no saved form');
      }
      w.uint(g.id);
      w.optStr(program as String?);
    }
    final withModule = [for (final g in _goals.values) if (g.hasModule) g];
    w.uint(withModule.length);
    for (final g in withModule) {
      final module = g.module;
      if (module != null && module is! ModuleTerm) {
        throw StateError('goal ${g.id} carries a module of kind '
            '${module.runtimeType}, which has no saved form');
      }
      w.uint(g.id);
      w.module(module as ModuleTerm?);
    }
    final withBudget = [for (final g in _goals.values) if (g.budget != null) g]
      ..sort((a, b) => a.budgetSeq.compareTo(b.budgetSeq));
    w.uint(withBudget.length);
    for (final g in withBudget) {
      w.uint(g.id);
      w.uint(g.budget!);
    }
    w.uint(suspended.length);
    for (final MapEntry(key: reader, value: goals) in suspended.entries) {
      w.cell(reader);
      w.uint(goals.length);
      for (final g in goals) {
        w.goalRef(g);
      }
    }
    w.uint(_suspendedOn.length);
    for (final MapEntry(key: goal, value: readers) in _suspendedOn.entries) {
      w.goalRef(goal);
      w.uint(readers.length);
      for (final r in readers) {
        w.cell(r);
      }
    }
    final withWait = [for (final g in _goals.values) if (g.waitReader != null) g]
      ..sort((a, b) => a.waitSeq.compareTo(b.waitSeq));
    w.uint(withWait.length);
    for (final g in withWait) {
      w.uint(g.id);
      w.cell(g.waitReader!);
      // The wait's deadline, which a restart re-arms its timer from; none
      // where the timer fired and its firing is not yet applied
      // ([rearmRestoredWaits]; GLP Task 5a, requirement 5, 2026-12-17).
      w.optSint(g.waitDeadline);
    }
    w.uint(_idleWaits.length);
    for (final MapEntry(key: id, value: pair) in _idleWaits.entries) {
      w.uint(id);
      w.cell(pair.writer);
      w.cell(pair.reader);
    }
    // The goals waiting on widowed_writer/1 and widowed_reader/1, each with the cell it watches, which
    // is written as a pairing: the wait is no occurrence of it, nor of what
    // it was bound to since.
    w.uint(_widowWaits.length);
    for (final MapEntry(key: id, value: wait) in _widowWaits.entries) {
      w.uint(id);
      w.cell(wait.writer);
      w.cell(wait.reader);
      w.watchedCell(wait.watched);
    }
    placeStreams.saveState(w);
    nearbyStreams.saveState(w);
    reachableStreams.saveState(w);
    publicAddressStreams.saveState(w);
    networkStreams.saveState(w);
    seamDeclarations.saveState(w);
  }

  /// Read back what [saveState] wrote, into this runtime, fresh from its
  /// engine's construction: nothing queued, held or suspended.  A goal that
  /// waits on a timer (wait/1, wait_until/1) is restored suspended on its
  /// timer's reader; the timer itself did not survive the termination.  The
  /// wait's deadline is restored with it, and the host's restart arms the
  /// timer again from it ([rearmRestoredWaits]; GLP Task 5a, requirement 5,
  /// 2026-12-17).
  void restoreState(StateReader r) {
    restoredStateVersion = r.version;
    if (gq.length != 0 || _goals.isNotEmpty || suspended.isNotEmpty) {
      throw StateError('an agent\'s state is restored into a runtime that '
          'already holds goals');
    }
    nextGoalId = r.uint();
    heap.HP = r.uint();
    failedGoals
      ..clear()
      ..addAll([for (var i = r.uint(); i > 0; i--) r.str()]);
    for (var i = r.uint(); i > 0; i--) {
      gq.enqueue(r.goalRef());
    }
    for (var i = r.uint(); i > 0; i--) {
      final id = r.uint();
      final args = <int, Term>{};
      for (var j = r.uint(); j > 0; j--) {
        final slot = r.uint();
        args[slot] = r.term();
      }
      _goal(id).env = CallEnv(args: args);
    }
    for (var i = r.uint(); i > 0; i--) {
      final id = r.uint();
      _goal(id).setProgram(r.optStr());
    }
    for (var i = r.uint(); i > 0; i--) {
      final id = r.uint();
      _goal(id).setModule(r.module());
    }
    for (var i = r.uint(); i > 0; i--) {
      final id = r.uint();
      _goal(id)
        ..budget = r.uint()
        ..budgetSeq = ++_goalSeq;
    }
    for (var i = r.uint(); i > 0; i--) {
      final reader = r.cell();
      suspended[reader] = {for (var j = r.uint(); j > 0; j--) r.goalRef()};
    }
    for (var i = r.uint(); i > 0; i--) {
      final goal = r.goalRef();
      _suspendedOn[goal] = {for (var j = r.uint(); j > 0; j--) r.cell()};
    }
    for (var i = r.uint(); i > 0; i--) {
      final id = r.uint();
      _goal(id)
        ..waitReader = r.cell()
        // A state of version 8 or 9 kept no deadline: its waits are due.
        ..waitDeadline = r.version < 10 ? null : r.optSint()
        ..waitSeq = ++_goalSeq;
    }
    for (var i = r.uint(); i > 0; i--) {
      final id = r.uint();
      final writer = r.cell();
      _idleWaits[id] = (writer: writer, reader: r.cell());
    }
    for (var i = r.uint(); i > 0; i--) {
      final id = r.uint();
      final writer = r.cell();
      final reader = r.cell();
      _widowWaits[id] = (writer: writer, reader: reader, watched: r.cell());
    }
    placeStreams.restoreState(r);
    nearbyStreams.restoreState(r);
    reachableStreams.restoreState(r);
    publicAddressStreams.restoreState(r);
    networkStreams.restoreState(r);
    seamDeclarations.restoreState(r);
  }

  /// The goals held, by id, and the program key each runs: what a restarted
  /// agent's host makes runners for.
  Map<GoalId, Object?> get goalPrograms => Map.unmodifiable({
        for (final g in _goals.values)
          if (g.hasProgram) g.id: g.program,
      });

  /// The goals of the resolvent, each with its program counter, the entry of
  /// the procedure it calls: the queue A and the suspended goals S, a goal
  /// waiting on a timer or on when_idle among them (IGLP, Definition "Restart"
  /// and Termination and Restart, "every procedure called by a goal of the
  /// resolvent").  A goal may be listed more than once.
  Iterable<GoalRef> get resolventGoals sync* {
    yield* gq.items;
    for (final goals in suspended.values) {
      yield* goals;
    }
    yield* _suspendedOn.keys;
  }

  /// Remove a goal from every entry of [suspended] it is in: those of the
  /// readers it waits on, which [_suspendedOn] holds.
  void _removeFromSuspended(GoalRef goal) {
    final readers = _suspendedOn.remove(goal);
    if (readers == null) return;
    for (final readerId in readers) {
      final goals = suspended[readerId];
      if (goals == null) continue;
      goals.remove(goal);
      if (goals.isEmpty) suspended.remove(readerId);
    }
  }
}
