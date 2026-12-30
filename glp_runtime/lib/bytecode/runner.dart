import 'dart:collection' show Queue, SetBase;

import 'package:glp_runtime/runtime/runtime.dart';
import 'package:glp_runtime/runtime/terms.dart';
import 'package:glp_runtime/runtime/heap_fcp.dart'
    show CellTag, HeapCell, HeapFCP, Pointer;
import 'package:glp_runtime/runtime/commit.dart';
import 'package:glp_runtime/runtime/body_kernels.dart';
import 'opcodes.dart';
import 'package:glp_runtime/engine_v2/step_outcome.dart';

enum RunResult { terminated, suspended, yielded }

/// A runner that executes one goal's [RunnerContext] to a [RunResult]: the
/// byte loop, `ByteRunner` in `engine_v2/interp.dart`, which interprets the PC
/// in `cx.kappa` as a byte offset into its code section.  The scheduler holds a
/// goal's runner behind this interface.
abstract interface class GoalRunner {
  RunResult runWithStatus(RunnerContext cx);

  /// The procedure name (signature) whose entry is at program-counter [pc], a
  /// byte offset, or null if none — used by the scheduler for trace display.
  String? procNameForPc(int pc);
}

/// Result of guard evaluation
enum GuardResult {
  success,  // Guard succeeded, continue with clause
  failure,  // Guard failed, try next clause
  suspend,  // Guard blocked on unbound readers (already added to cx.Si)
}

class BytecodeProgram {
  final List<Op> ops;  // The instruction objects (opcodes.dart), labels among them
  final Map<LabelName, int> labels;
  BytecodeProgram(this.ops) : labels = _indexLabels(ops);
  static Map<LabelName, int> _indexLabels(List<Op> ops) {
    final m = <LabelName,int>{};
    for (var i = 0; i < ops.length; i++) {
      final op = ops[i];
      // Keep first occurrence of each label (for multi-clause procedures)
      if (op is Label && !m.containsKey(op.name)) {
        m[op.name] = i;
      }
    }
    return m;
  }

  /// Merge another program into this one (prepend stdlib)
  /// Returns a new BytecodeProgram with all ops from both
  BytecodeProgram merge(BytecodeProgram other) {
    final mergedOps = [...other.ops, ...ops];
    return BytecodeProgram(mergedOps);
  }
}

/// Goal-call environment: maps arg slots to heterogeneous Terms (VarRef, ConstTerm, StructTerm).
/// IGLP: argument registers hold Terms, not just variable IDs.
class CallEnv {
  /// The arguments by slot, dense from 0: `A1` at index 0.  A slot past the
  /// end, or one holding null, is empty.  A register file and not a map, as
  /// the process record of the FCP machine is a vector of argument words
  /// (Houri and Shapiro; `Args_PR`), loaded into the registers by index.
  List<Term?> _args;

  CallEnv({Map<int, Term>? args}) : _args = _listOf(args);

  /// An environment over [args] itself, not a copy.
  CallEnv.ofList(List<Term?> args) : _args = args;

  static List<Term?> _listOf(Map<int, Term>? args) {
    if (args == null || args.isEmpty) return const <Term?>[];
    var n = 0;
    for (final slot in args.keys) {
      if (slot >= n) n = slot + 1;
    }
    final list = List<Term?>.filled(n, null);
    for (final MapEntry(key: slot, value: arg) in args.entries) {
      list[slot] = arg;
    }
    return list;
  }

  /// Get argument term at slot (A1, A2, ..., An)
  Term? arg(int slot) => slot < _args.length ? _args[slot] : null;

  /// Whether the goal has an argument at [slot].
  bool has(int slot) => slot < _args.length && _args[slot] != null;

  /// The number of arguments held.
  int get length {
    var n = 0;
    for (final a in _args) {
      if (a != null) n++;
    }
    return n;
  }

  /// The arguments held, in slot order.
  Iterable<Term> get values sync* {
    for (final a in _args) {
      if (a != null) yield a;
    }
  }

  /// The arguments held with their slots, in slot order.
  Iterable<MapEntry<int, Term>> get entries sync* {
    for (var i = 0; i < _args.length; i++) {
      final a = _args[i];
      if (a != null) yield MapEntry(i, a);
    }
  }

  /// The arguments as a map by slot, for display.
  Map<int, Term> get argBySlot => {for (final e in entries) e.key: e.value};

  /// Replace the arguments (for requeue/tail calls): [newArgs] is taken as
  /// it is, not copied.
  void update(List<Term?> newArgs) {
    _args = newArgs;
  }
}

/// A register file indexed from 0, growing as it is written: the argument
/// registers a body goal is built in ([RunnerContext.argSlots]), and the
/// clause's variables ([RunnerContext.clauseVars]).  It doubles
/// when it grows, so N registers written in order take time N.  Reading a
/// register never written gives null.  [clear] empties the registers written
/// since the last clear and nothing more.
class RegisterFile {
  List<Term?> _r = List<Term?>.filled(8, null, growable: true);
  int _hi = 0;

  Term? operator [](int i) => i < _r.length ? _r[i] : null;

  void operator []=(int i, Term? v) {
    if (i >= _r.length) {
      _r.length = 2 * i + 8;
    }
    _r[i] = v;
    if (i >= _hi) _hi = i + 1;
  }

  void clear() {
    if (_hi == 0) return;
    _r.fillRange(0, _hi, null);
    _hi = 0;
  }

  /// The registers written since the last clear, 0 to the highest, as a new
  /// list: a goal's arguments, to become its [CallEnv].
  List<Term?> toList() => List<Term?>.of(_r.getRange(0, _hi), growable: false);
}

/// Environment frame for permanent variables (Y registers)
/// Used by non-tail-recursive predicates to save local state across procedure calls
class EnvironmentFrame {
  final EnvironmentFrame? parent;  // Previous environment (E register)
  final int continuationPointer;   // Return address (CP register)
  final List<Object?> permanentVars; // Y1, Y2, ..., Yn permanent variables

  EnvironmentFrame({
    required this.parent,
    required this.continuationPointer,
    required int size,
  }) : permanentVars = List.filled(size, null);
}

/// The goal's suspension set U: the readers the goal suspends on when no
/// clause selects it (IGLP Implementation Notes, "Clause try").  It notes
/// whether the current clause attempt added to it, [touched], and that is how
/// a clause that suspended is told from one that failed: a reader is added here
/// where the commit suspends, and never where a match or a guard fails --- a
/// guard member that suspends puts its readers in Si, as a head match does
/// ([_guardUndecided]).  A clause that meets a mismatch fails, whatever it
/// suspended on before
/// (GLP-Spec appendix-term-matching.tex, Definition "Term Matching": "The writer
/// mgu is the union of all writer assignments if no fail was encountered and
/// the suspension set is empty"), so its own suspension set Si reaches U only
/// when it suspended (`ByteRunner`, `_applyNextClauseByte`).
class SuspensionSet extends SetBase<HeapCell> {
  final Set<HeapCell> _readers = <HeapCell>{};

  /// Whether a reader was added since the clause attempt began.
  bool touched = false;

  @override
  bool add(HeapCell value) {
    touched = true;
    return _readers.add(value);
  }

  @override
  bool contains(Object? element) => _readers.contains(element);

  @override
  HeapCell? lookup(Object? element) => _readers.lookup(element);

  @override
  bool remove(Object? value) => _readers.remove(value);

  @override
  Iterator<HeapCell> get iterator => _readers.iterator;

  @override
  int get length => _readers.length;

  @override
  Set<HeapCell> toSet() => _readers.toSet();
}

/// What stands for the subterm a head pattern meets at an unbound goal reader.
/// The reader is suspended on (GLP-Spec appendix-term-matching.tex, row "Reader
/// X1?", column "Term f2/n2": "suspend on X1?") and the pattern under it is
/// SKIPPED: its positions match nothing and fail nothing, and a clause variable
/// whose writer occurrence lies in it, and has no value yet, is UNKNOWN
/// ([RunnerContext.unknownKeys]).  The rest of the head is still matched, so a
/// later mismatch fails the clause.  Known by its identity.
final StructTerm _skipped = StructTerm('skipped', const <Term>[]);

class RunnerContext {
  final GlpRuntime rt;
  int goalId;
  int kappa;  // Mutable - updated by Requeue for tail calls
  CallEnv env;
  final Map<HeapCell, Object?> sigmaHat = <HeapCell, Object?>{}; // σ̂w: tentative writer bindings
  final Set<HeapCell> Si = <HeapCell>{};       // clause-level preliminary suspension set
  final SuspensionSet U = SuspensionSet(); // goal-level suspension set (reader IDs)
  bool inBody = false;

  /// The UNKNOWN clause variables are those whose writer occurrence lies inside
  /// a skipped subterm ([_skipped]) and that had no value when it was met: the
  /// writer occurrence is the one that gives a head variable its value
  /// (appendix-term-matching.tex, column "Writer X2", "X2 := T1"), and under a
  /// suspended reader that subterm is not there yet.  Such a variable holds
  /// [_skipped], and once an occurrence of it is placed in a structure or a
  /// guard's argument, the variable that stands for it, whose writer is here.  It
  /// stays unknown for the rest of the clause attempt: a later occurrence never
  /// gives it a value, and fails only where the table fails whatever the
  /// variable.  A guard over it is decided by the guard's own decision, the
  /// variable standing for any term, as the goal reader above it may be assigned
  /// any term ([_undecidedMember]): it fails where no term makes it succeed, and
  /// is otherwise passed by (GLP #3 Cowork, 2026-10-02 15:31 UTC, B).  The clause
  /// cannot commit, its suspension set being non-empty; what is still asked of it
  /// is whether it fails.  A goal writer in a term that such a match, or that of
  /// a repeated head writer, gives a goal reader is unknown too
  /// ([_markUnknown]).
  final Set<HeapCell> unknownKeys = <HeapCell>{};

  /// The REPEATED HEAD WRITERS of the clause being tried: the clause variables
  /// whose writer occurs more than once in its head, which the byte runner
  /// reads off the head's instructions at `clause_try`
  /// (`ByteRunner._clauseFrom`).  A head writer occurs more than once
  /// only where the success of a guard implies that its reader is bound to a
  /// ground term (GLP-Spec glp.tex, Remark "Guards and SRSW": "both X and X?
  /// may occur multiple times in the clause"), and the goal reduces with the
  /// clause if the goal and the head have a writer mgu (Definitions "Writer
  /// MGU" and "GLP Goal/Clause Reduction"): every occurrence of such a writer
  /// is matched as the writer mgu matches it ([_matchRepeatedWriter]), a goal
  /// writer it meets being assigned what the writer mgu assigns it, in either
  /// argument order --- the term the other occurrences meet --- where the
  /// table's row "Writer X1", column "Writer X2" ("fail", GLP-Spec
  /// appendix-term-matching.tex) is defined only for two terms that jointly
  /// satisfy SO, which a head repeating a writer does not.  Until 2026-10-12 a
  /// goal writer met by any occurrence failed the clause, so `two(3, Y)` and
  /// `two(Y, 3)` failed against `two(R, R) :- ground(R?) | true`.
  Set<int> repeatedHeadWriters = const <int>{};

  /// The pairs of unbound writers the occurrences of a repeated head writer
  /// have met at one position, neither yet assigned ([_matchRepeatedWriter]):
  /// the writer mgu assigns both the one term, which a later occurrence may
  /// supply (`three(Y, Z, 3)` against `three(R, R, R)`).  A pair still
  /// unassigned at commit has no term to be assigned and no reader to wait
  /// on, and the clause fails ([OpExecutors.execCommit]).
  final List<(HeapCell, HeapCell)> writerPairs = <(HeapCell, HeapCell)>[];

  /// What some readers substitution gives the goal's readers that the
  /// occurrences of a repeated head writer have met ([_writerMguUnify]), and what
  /// the writer mgu then assigns a writer that has met its own reader.  The
  /// clause waits on the readers.
  final Map<HeapCell, Term> given = <HeapCell, Term>{};

  // The structure being read or built, the next position in it, and whether it
  // is being built.
  StructTerm currentStructure = _skipped;
  int S = 0;
  bool building = false;

  /// The structures the current one is nested in, each with its next position
  /// and whether it is being built, the outermost first.
  final List<(StructTerm, int, bool)> parents = [];

  /// The argument register the structure being built is for, of a goal or a
  /// guard; null where it is the head's, or none is being built.
  int? targetSlot;

  /// The clause's variables and temporary registers, by index.
  final RegisterFile clauseVars = RegisterFile();

  /// The argument registers for goal and guard calls (A1, A2, ..., An).
  final RegisterFile argSlots = RegisterFile();

  // Environment frames for permanent variables (Y registers)
  EnvironmentFrame? E;  // Current environment pointer
  int? CP;              // Continuation pointer (return address)

  // Track spawned goals for display
  final List<String> spawnedGoals = [];

  // Track reduction for trace output
  String? goalHead;  // Formatted head goal for trace (mutable for tail calls)
  String? goalProcName;  // Procedure name for delayed head formatting
  void Function(int goalId, String head, String body)? onReduction;

  /// The reductions of this run, one at its proceed and one at each tail call,
  /// counted whether or not the run is traced: a run may make several, up to
  /// the tail-recursion budget (machine_state.dart, tailRecursionBudgetInit),
  /// and a run that suspends or fails before it commits to a clause makes none.
  int reductions = 0;

  /// Whether this run reduced its goal: the scheduler reads it after the run
  /// to tell a goal that reduced from one that failed.
  bool get reduced => reductions > 0;

  /// Whether this run keeps the reduction trace.  The scheduler passes
  /// [onReduction] and [goalHead] only when it traces, and a goal is formatted
  /// only for the trace, so a run that is not traced formats no goal.
  bool get tracing => onReduction != null && goalHead != null;

  /// Re-format the goal head from current env state (after σ̂ applied to heap).
  /// This shows bound values instead of unbound variable names.
  String reformatHead() {
    final name = goalProcName ?? goalHead ?? '?';
    final args = <String>[];
    // No arity cap: argument slots are dense from 0 and env.arg returns null past
    // the last one, so break on the first null. The former `i < 10` truncated the
    // trace of goals with more than ten arguments.
    for (int i = 0; ; i++) {
      final arg = env.arg(i);
      if (arg == null) break;
      args.add(termFormatter != null
          ? termFormatter!(arg)
          : arg.toString());
    }
    if (args.isEmpty) return name;
    return '$name(${args.join(', ')})';
  }

  // Control trace output
  bool debugOutput;

  // Custom term formatter for consistent variable naming
  String Function(Term, {bool markReaders})? termFormatter;

  RunnerContext({
    required this.rt,
    required this.goalId,
    required this.kappa,
    CallEnv? env,
    this.goalHead,
    this.goalProcName,
    this.onReduction,
    this.debugOutput = false,
    this.termFormatter,
  }) : env = env ?? CallEnv();

  /// Make this context the one for a run of goal [goalId]: every field set as
  /// the constructor sets it, the containers emptied.  One context serves a
  /// scheduler's runs in turn, as the FCP machine's worker state serves every
  /// process ([Scheduler]); until 2026-11-02 each run made its own.
  void reset({
    required int goalId,
    required int kappa,
    CallEnv? env,
    String? goalHead,
    String? goalProcName,
    void Function(int goalId, String head, String body)? onReduction,
    bool debugOutput = false,
    String Function(Term, {bool markReaders})? termFormatter,
  }) {
    this.goalId = goalId;
    this.kappa = kappa;
    this.env = env ?? CallEnv();
    this.goalHead = goalHead;
    this.goalProcName = goalProcName;
    this.onReduction = onReduction;
    this.debugOutput = debugOutput;
    this.termFormatter = termFormatter;
    clearClause();
    U.clear();
    U.touched = false;
    argSlots.clear();
    spawnedGoals.clear();
    reductions = 0;
    E = null;
    CP = null;
  }

  void clearClause() {
    sigmaHat.clear();
    Si.clear();
    U.touched = false;
    unknownKeys.clear();
    repeatedHeadWriters = const <int>{};
    writerPairs.clear();
    given.clear();
    inBody = false;
    clauseVars.clear();
    targetSlot = null;
    parents.clear();
  }
}


// ==========================================================================
// Term matching
//
// A clause variable holds what the matching has given it so far: null, a term
// of the goal, an unbound variable --- by its writer where the variable is a
// writer of the goal's or a fresh one, by its reader where it is the goal's
// reader --- or [_skipped], where it is unknown.
// ==========================================================================

extension on VarRef {
  bool get isReader => addr.tag == CellTag.RoTag;

  /// The writer of the variable, of which this is an occurrence.
  HeapCell get writer => isReader ? (addr.content as Pointer).targetAddr : addr;
}

/// [t] as the goal holds it, its bindings on the heap followed: a term that is
/// no variable, or an unbound variable, its writer where [t] is that writer
/// itself and its reader otherwise.
Term _goalTerm(RunnerContext cx, Term t) {
  if (t is! VarRef) return t;
  final heap = cx.rt.heap;
  final end = heap.derefAddr(t.addr) as Term;
  return end is! VarRef || identical(end.addr, t.addr)
      ? end
      : heap.pairedReaderAddr(end.addr).ref;
}

/// [_goalTerm] of [t] under the tentative bindings σ̂w too.  A chain passes
/// each of them once, or it is a cycle: `p(X?, X)` against `p(W, W?)`.
Term _resolve(RunnerContext cx, Term t) {
  final sigmaHat = cx.sigmaHat;
  var v = _goalTerm(cx, t);
  for (var n = sigmaHat.length; n > 0 && v is VarRef; n--) {
    final assigned = sigmaHat[v.writer];
    if (assigned == null) break;
    v = _goalTerm(cx, assigned as Term);
  }
  return v;
}

/// [_goalTerm] of [t] under the writer mgu being found: a writer is followed by
/// its assignment in σ̂w, and a reader not, since the writer mgu assigns the
/// goal's writers alone; [RunnerContext.given] is followed for each.
Term _resolveInMatch(RunnerContext cx, Term t) {
  var v = _goalTerm(cx, t);
  for (var n = cx.sigmaHat.length + cx.given.length; n > 0 && v is VarRef; n--) {
    final assigned =
        cx.given[v.addr] ?? (v.isReader ? null : cx.sigmaHat[v.addr]);
    if (assigned == null) break;
    v = _goalTerm(cx, assigned as Term);
  }
  return v;
}

/// Whether [t], given by [_goalTerm], is a goal writer: one this clause attempt
/// has not assigned, for one it has stands for what it was assigned, as the
/// placement of a nested structure after `pop` meets it.
bool _isGoalWriter(RunnerContext cx, Term t) =>
    t is VarRef && !t.isReader && !cx.sigmaHat.containsKey(t.addr);

/// Whether a clause variable that holds [held] is UNKNOWN
/// ([RunnerContext.unknownKeys]).
bool _isUnknown(RunnerContext cx, Term? held) =>
    identical(held, _skipped) ||
    held is VarRef && cx.unknownKeys.contains(held.addr);

// The table of GLP-Spec appendix-term-matching.tex, Definition "Term
// Matching", by its columns, the head's vertex; each takes the goal's.  A fail
// leaves the clause, whatever it suspended on before; a suspension adds the
// goal's reader to Si and goes on, so that a later mismatch is seen.

/// Column "Term f2/n2", n2 = 0: the constant [k].
StepOutcome _matchConstant(RunnerContext cx, Term goal, Object? k) {
  final t = _goalTerm(cx, goal);
  if (t is VarRef) {
    if (t.isReader) {
      cx.Si.add(t.addr);
    } else {
      cx.sigmaHat[t.addr] = ConstTerm(k);
    }
    return StepOutcome.advance;
  }
  return t is ConstTerm && t.value == k
      ? StepOutcome.advance
      : StepOutcome.nextClause;
}

/// Column "Term f2/n2": a structure, entered.  A goal writer is assigned one
/// that the instructions which follow fill.
StepOutcome _matchStructure(
    RunnerContext cx, Term goal, String functor, int arity) {
  final t = _goalTerm(cx, goal);
  if (t is StructTerm && t.functor == functor && t.args.length == arity) {
    _enter(cx, t, 0, false);
  } else if (t is! VarRef) {
    return StepOutcome.nextClause;
  } else if (t.isReader) {
    cx.Si.add(t.addr);
    _enter(cx, _skipped, 0, false);
  } else {
    _build(cx, functor, arity);
    cx.sigmaHat[t.addr] = cx.currentStructure;
  }
  return StepOutcome.advance;
}

/// Columns "Reader X2?" and "Writer X2": an occurrence of clause variable
/// [varIndex].
StepOutcome _matchVariable(
    RunnerContext cx, Term goal, int varIndex, bool isReader) {
  final t = _goalTerm(cx, goal);
  final held = cx.clauseVars[varIndex];
  if (isReader) {
    // X1 := X2?, and a goal reader or term fails.
    if (t is! VarRef || t.isReader) return StepOutcome.nextClause;
    if (_isUnknown(cx, held)) return StepOutcome.advance;
    if (held == null) {
      cx.clauseVars[varIndex] = t;
    } else {
      cx.sigmaHat[t.addr] = _asReader(cx, held);
    }
    return StepOutcome.advance;
  }
  // X2 := T1, and a goal writer fails, but at a repeated head writer.
  if (cx.repeatedHeadWriters.contains(varIndex)) {
    if (held != null && !identical(held, _skipped)) {
      return _matchRepeatedWriter(cx, held, t);
    }
    if (held != null) _markUnknown(cx, t);
    cx.clauseVars[varIndex] = t;
    return StepOutcome.advance;
  }
  if (_isGoalWriter(cx, t)) return StepOutcome.nextClause;
  if (_isUnknown(cx, held)) return StepOutcome.advance;
  if (held == null) {
    cx.clauseVars[varIndex] = t;
  } else if (held is VarRef && !held.isReader) {
    cx.sigmaHat[held.addr] = t;
  }
  return StepOutcome.advance;
}

/// The reader occurrence of a clause variable that holds [held].
Term _asReader(RunnerContext cx, Term held) => held is VarRef && !held.isReader
    ? cx.rt.heap.pairedReaderAddr(held.addr).ref
    : held;

/// The occurrence of clause variable [varIndex] in a term the clause builds, or
/// in a guard: a fresh variable where it holds nothing yet, and for an unknown
/// variable the one variable that stands for it ([RunnerContext.unknownKeys]).
Term _occurrence(RunnerContext cx, int varIndex, bool isReader) {
  var held = cx.clauseVars[varIndex];
  if (held == null || identical(held, _skipped)) {
    final (writer, _) = cx.rt.heap.allocateVariable();
    if (held != null) cx.unknownKeys.add(writer);
    held = cx.clauseVars[varIndex] = writer.ref;
  }
  if (isReader) return _asReader(cx, held);
  return held is VarRef ? held.writer.ref : held;
}

// ==========================================================================
// Structures: the one being read or built, and where the next position is
// ==========================================================================

void _enter(RunnerContext cx, StructTerm struct, int s, bool building) {
  cx.currentStructure = struct;
  cx.S = s;
  cx.building = building;
}

/// Begin a structure of [functor]/[arity], its positions to be filled by
/// [_place].
void _build(RunnerContext cx, String functor, int arity) =>
    _enter(cx, StructTerm(functor, List<Term>.filled(arity, _skipped)), 0, true);

/// The goal's subterm at the next position of the structure being read; null
/// under a goal reader the clause suspended on.
Term? _nextSubterm(RunnerContext cx) {
  final struct = cx.currentStructure;
  return identical(struct, _skipped) ? null : struct.args[cx.S++];
}

/// Fill the next position of the structure being built with [t].
void _place(RunnerContext cx, Term t) {
  cx.currentStructure.args[cx.S++] = t;
  if (cx.targetSlot != null) _complete(cx);
}

/// An argument of a goal or a guard ([RunnerContext.targetSlot]) goes where it
/// belongs once its last position is filled: a nested one in its parent, which
/// it may complete in turn, the outermost in its argument register.
void _complete(RunnerContext cx) {
  while (cx.S == cx.currentStructure.args.length) {
    final completed = cx.currentStructure;
    if (cx.parents.isEmpty) {
      final slot = cx.targetSlot!;
      cx.targetSlot = null;
      final goalWriter = cx.argSlots[slot];
      if (cx.inBody && goalWriter is VarRef) {
        // put_list's.
        cx.rt.heap
            .bindVariable(goalWriter.addr, completed)
            .forEach(cx.rt.enqueueReactivatedGoal);
      } else {
        _put(cx, slot, completed);
      }
      return;
    }
    final (parent, s, _) = cx.parents.removeLast();
    parent.args[s] = completed;
    _enter(cx, parent, s + 1, true);
  }
}

/// Put [t] in argument register [slot]: for a goal of the body, whose arguments
/// are variables, a fresh one bound to it where it is none; for a guard, before
/// the commit, as it is, nothing being bound on the heap.
void _put(RunnerContext cx, int slot, Term t) {
  if (cx.inBody && t is! VarRef) {
    final (writer, reader) = cx.rt.heap.allocateVariable();
    cx.rt.heap.bindVariable(writer, t);
    t = reader.ref;
  }
  cx.argSlots[slot] = t;
}

/// A later occurrence in the head of a REPEATED HEAD WRITER
/// ([RunnerContext.repeatedHeadWriters]) whose variable holds [value] --- the
/// goal subterm an earlier occurrence met, or the variable a reader
/// occurrence or a structure built for a goal writer gave it --- meeting the
/// goal subterm [goalSubterm].  Such a clause is licensed by a guard whose
/// success implies the reader ground (GLP-Spec glp.tex, Remark "Guards and
/// SRSW": "both X and X? may occur multiple times in the clause"), and the
/// goal reduces with it if the goal and the head have a writer mgu
/// (Definitions "Writer MGU" and "GLP Goal/Clause Reduction"): a writers
/// substitution under which the goal subterms every occurrence meets are one
/// term.  So the two are unified as the writer mgu unifies them
/// ([_writerMguUnify]): a goal writer either meets is assigned the term the
/// other holds there, in either argument order; a goal reader met suspends
/// the goal, some readers substitution assigning it the term ("if there is a
/// readers substitution σ such that Aσ can be reduced, such readers are
/// identified, the goal A suspends on these readers", glp.tex), and the rest
/// of the head is matched under that assignment ([RunnerContext.given]); a clash
/// fails.  Two unbound writers met at one
/// position are both assigned the term a later occurrence gives one of them
/// ([RunnerContext.writerPairs]).  Until 2026-10-12 the two were decided as
/// ground equality decides them, and a goal writer met failed the clause:
/// `two(f(W), f(1))` failed against `two(R, R) :- ground(R?) | true`, where
/// the writer mgu assigns W := 1.  Until 2026-12-30 no assignment was kept for
/// a goal reader met, and the writers in the term were unassigned for the
/// guard: `two(f(W), R?)` failed, where `two(R?, f(W))` suspended, and
/// `three(R?, 1, 2)` suspended.
StepOutcome _matchRepeatedWriter(
    RunnerContext cx, Term value, Term goalSubterm) {
  // The clause waits on the readers met, which are of the goal.
  return _writerMguUnify(cx, value, goalSubterm) && _assignWriterPairs(cx)
      ? StepOutcome.advance
      : StepOutcome.nextClause;
}

/// Unify [a] and [b] as the writer mgu does, for a repeated head writer
/// ([_matchRepeatedWriter]): an unbound writer --- a goal writer, or the
/// variable's own --- is assigned in σ̂w the term the other holds at its
/// position, or the reader it meets there; two unbound writers are a pair
/// ([RunnerContext.writerPairs]); an unbound reader met is given the same
/// ([RunnerContext.given]), and added to the clause's suspension set; constants
/// are compared and compounds of one functor and arity descended into.  False at
/// a clash --- two constants that differ, a functor or arity that differs, a
/// constant against a compound --- a mutual reference, which "is neither ground
/// nor a constant type" (TGLP typed-glp.tex), or a variable that would be
/// assigned a term containing itself ([_assignInMatch]).
bool _writerMguUnify(RunnerContext cx, Term a, Term b) {
  final pairs = <(Term, Term)>[(a, b)];
  final walked = <(Term, Term)>{};
  while (pairs.isNotEmpty) {
    final (x, y) = pairs.removeLast();
    final vx = _resolveInMatch(cx, x);
    final vy = _resolveInMatch(cx, y);
    if (vx is MutualRefTerm || vy is MutualRefTerm) return false;
    if (vx is VarRef || vy is VarRef) {
      if (vx is VarRef && vy is VarRef) {
        if (vx.addr == vy.addr) continue;
        if (vx.isReader || vy.isReader) {
          final (v, r) = vy.isReader ? (vx, vy) : (vy, vx);
          if (!_assignInMatch(cx, v, r)) return false;
        } else {
          cx.writerPairs.add((vx.addr, vy.addr));
        }
        continue;
      }
      final (v, term) = vx is VarRef ? (vx, vy) : (vy as VarRef, vx);
      if (!_assignInMatch(cx, v, term)) return false;
      continue;
    }
    if (!_sameFunctor(vx, vy)) return false;
    if (vx is! StructTerm || identical(vx, vy) || !walked.add((vx, vy))) {
      continue;
    }
    final argsY = (vy as StructTerm).args;
    for (var i = argsY.length - 1; i >= 0; i--) {
      pairs.add((vx.args[i], argsY[i]));
    }
  }
  return true;
}

/// Whether [x] and [y], neither a variable, are two structures of one functor
/// and arity, or one constant.
bool _sameFunctor(Term x, Term y) {
  if (x is StructTerm) {
    return y is StructTerm &&
        x.functor == y.functor &&
        x.args.length == y.args.length;
  }
  return x is ConstTerm ? y is ConstTerm && x.value == y.value : x == y;
}

/// Assign the variable [v] the term [term], for [_writerMguUnify]: a writer in
/// σ̂w, and a reader in [RunnerContext.given], the goal waiting on it, as on a
/// reader in [term] that is the reader of [v], [v] then being unknown.  The
/// writers in a term that a reader or an unknown writer is assigned are unknown
/// ([_markUnknown]).  False where [term] contains [v], no finite term being its
/// value (the occurs check), or a mutual reference.
bool _assignInMatch(RunnerContext cx, VarRef v, Term term) {
  final terms = <Term>[term];
  final visited = Set<Term>.identity();
  final unknown = v.isReader || cx.unknownKeys.contains(v.addr);
  var waitOn = v.isReader ? v : null;
  while (terms.isNotEmpty) {
    final t = _resolveInMatch(cx, terms.removeLast());
    if (t is MutualRefTerm) return false;
    if (t is VarRef) {
      if (t.addr == v.addr) return false;
      if (!t.isReader) {
        if (unknown) cx.unknownKeys.add(t.addr);
      } else if (t.writer == v.addr) {
        waitOn = t;
      } else if (v.isReader && identical(t, term)) {
        cx.Si.add(t.addr);
      }
    } else if (t is StructTerm && visited.add(t)) {
      terms.addAll(t.args);
    }
  }
  if (waitOn == null) {
    cx.sigmaHat[v.addr] = term;
  } else {
    cx.Si.add(waitOn.addr);
    cx.given[v.addr] = term;
    if (!v.isReader) cx.unknownKeys.add(v.addr);
  }
  return true;
}

/// The unassigned writers in [term], which a readers substitution is to give a
/// goal reader or a part of its term, are unknown ([RunnerContext.unknownKeys]):
/// that substitution gives a term in their places, and the writer mgu assigns
/// them that term.
void _markUnknown(RunnerContext cx, Term term) {
  final terms = <Term>[term];
  final visited = Set<Term>.identity();
  while (terms.isNotEmpty) {
    final t = _resolveInMatch(cx, terms.removeLast());
    if (t is VarRef) {
      if (!t.isReader) cx.unknownKeys.add(t.addr);
    } else if (t is StructTerm && visited.add(t)) {
      terms.addAll(t.args);
    }
  }
}

/// Assign each pair of [RunnerContext.writerPairs] one of whose writers now
/// has a term or a reader: the other is unified with it ([_writerMguUnify]),
/// until no pair changes.  False where that unification fails.
bool _assignWriterPairs(RunnerContext cx) {
  var changed = true;
  while (changed && cx.writerPairs.isNotEmpty) {
    changed = false;
    for (var i = cx.writerPairs.length - 1; i >= 0; i--) {
      final (p, q) = cx.writerPairs[i];
      final vp = _resolveInMatch(cx, p.ref);
      final vq = _resolveInMatch(cx, q.ref);
      if (vp is VarRef && !vp.isReader && vq is VarRef && !vq.isReader) {
        if (vp.addr == vq.addr) cx.writerPairs.removeAt(i);
        continue;
      }
      cx.writerPairs.removeAt(i);
      changed = true;
      if (!_writerMguUnify(cx, p.ref, q.ref)) return false;
    }
  }
  return true;
}

/// The unbound variables of a guard argument: the unbound readers met, and
/// whether an unbound writer was, and a mutual reference, which "holds the
/// writer of a stream tail, so it is neither ground nor a constant type" (TGLP
/// typed-glp.tex) ([_termVariables]).
class _TermVariables {
  final Set<HeapCell> readers = <HeapCell>{};
  bool writer = false;
  bool mutualRef = false;

  /// Whether the walk met a binding of σ̂, an unknown writer or a global name:
  /// what it found is then not kept with the term.
  bool unkept = false;

  /// [v], unbound, is met.  An unknown writer ([RunnerContext.unknownKeys])
  /// stands for any term, and is with the readers.
  void add(RunnerContext cx, VarRef v) {
    final unknown = !v.isReader && cx.unknownKeys.contains(v.addr);
    if (unknown) unkept = true;
    if (v.isReader || unknown) {
      readers.add(v.addr);
    } else {
      writer = true;
    }
  }

  /// The structures the walk examined, a structure carrying the ground mark
  /// counted once and its arguments not examined.
  int structures = 0;
}

/// Called, where set, with the number of structures each ground test
/// examined ([_TermVariables.structures]): by the ground instruction (0x41)
/// and by ground/1 of the generic guard call.  For tests of the ground mark;
/// null otherwise.
void Function(int structures)? groundTestObserver;

/// A structure being walked by [_termVariables]: [args], its arguments, the
/// next to examine at [next]; [struct], the structure to mark; [ground], whether every
/// argument examined so far is ground on the heap's bindings; [tentative],
/// whether the walk reached the structure through a tentative binding (σ̂), so
/// that its parent is not ground on the heap's bindings; and [through], the
/// variables whose bindings led the walk to it, null for none.
final class _WalkFrame {
  final List<Term> args;
  final StructTerm struct;
  final bool tentative;
  final List<HeapCell>? through;
  int next = 0;
  bool ground = true;
  _WalkFrame(this.args, this.struct, this.tentative, this.through);
}

/// The unbound variables of [term], a guard argument, its bindings followed,
/// the tentative ones (σ̂) among them ([_resolve]).
///
/// The ground mark (IGLP appendix-implementation-notes.tex, "Ground mark"):
/// a structure carrying it is ground, and its arguments are not examined.
/// With [mark], as a ground test calls it, the walk marks every structure it
/// finds ground on the heap's bindings: its arguments are examined after it,
/// so it is marked when its last argument is done.  A structure is not marked
/// when the walk met in it an unbound variable, a mutual reference, a global
/// name, or a binding of σ̂, which the clause may yet abandon.  Whether each
/// variable and each structure met was found ground is kept for the walk and
/// is what a further occurrence of it is; until 2026-12-26 a further
/// occurrence was not ground, so f(X?, X?) was never marked, nor what held it
/// (audit issue 339).
///
/// A ground test that suspends keeps with the structure it tested the
/// unassigned readers it met ([StructTerm.groundWait]), and a later walk that
/// comes to the structure examines what those readers are assigned in place of
/// its arguments, so a list that one goal writes and another tests ground is
/// walked once and not again at each new element.  Nothing is kept when the
/// walk met an unassigned writer or a mutual reference, the test then failing,
/// or a binding of σ̂ or a global name.  When such a structure is found ground,
/// every structure in it is marked ([_markGround]).
_TermVariables _termVariables(RunnerContext cx, Term term,
    {bool mark = false}) {
  final heap = cx.rt.heap;
  final out = _TermVariables();

  // A term that needs no walk: a variable neither the clause nor the heap
  // binds, a constant, or a structure that carries the ground mark.
  final top = _goalTerm(cx, term);
  if (top is ConstTerm) return out;
  if (top is StructTerm && top.groundMark) {
    out.structures = 1;
    return out;
  }
  if (top is VarRef && !cx.sigmaHat.containsKey(top.writer)) {
    out.add(cx, top);
    return out;
  }

  // Whether each variable and structure met was found ground on the heap's
  // bindings: false until it is known.
  final varGround = <HeapCell, bool>{};
  final structGround = Map<Object, bool>.identity();
  final frames = <_WalkFrame>[];

  // Examines [t], an argument of the structure of frames.last or the term at
  // the top: whether it is ground on the heap's bindings.  A structure is
  // pushed as a frame and examined after, and its frame reports to its parent
  // when it is done.
  bool examine(Term t) {
    var tentative = false;
    List<HeapCell>? through;
    bool decided(bool ground) {
      if (ground && through != null) {
        for (final v in through) {
          varGround[v] = true;
        }
      }
      return ground;
    }

    while (true) {
      if (t is VarRef) {
        final addr = t.addr;
        final met = varGround[addr];
        if (met != null) return decided(met && !tentative);
        varGround[addr] = false;
        (through ??= []).add(addr);
        final end = _goalTerm(cx, t);
        if (end is VarRef) {
          final assigned = cx.sigmaHat[end.writer];
          if (assigned == null) {
            out.add(cx, end);
            return false;
          }
          tentative = true;
          out.unkept = true;
          t = assigned as Term;
        } else {
          t = end;
        }
      } else if (t is StructTerm) {
        out.structures++;
        if (t.groundMark) return decided(!tentative);
        final met = structGround[t];
        if (met != null) return decided(met && !tentative);
        structGround[t] = false;
        final wait = t.groundWait;
        frames.add(_WalkFrame(
            wait == null
                ? t.args
                : [for (final r in wait.readers) VarRef(r)],
            t,
            tentative,
            through));
        return true;
      } else if (t is MutualRefTerm) {
        out.mutualRef = true;
        return false;
      } else {
        final constant = t is! GlobalNameTerm;
        if (!constant) out.unkept = true;
        return decided(!tentative && constant);
      }
    }
  }

  examine(top);
  final tested = frames.isEmpty ? null : frames.first.struct;
  while (frames.isNotEmpty) {
    final f = frames.last;
    if (f.next < f.args.length) {
      if (!examine(f.args[f.next++])) f.ground = false;
    } else {
      frames.removeLast();
      final struct = f.struct;
      if (f.ground) {
        structGround[struct] = true;
        if (mark) {
          if (struct.groundWait != null) {
            out.structures += _markGround(heap, struct);
          }
          struct.groundMark = true;
        }
        final through = f.through;
        if (through != null && !f.tentative) {
          for (final v in through) {
            varGround[v] = true;
          }
        }
      }
      if ((!f.ground || f.tentative) && frames.isNotEmpty) {
        frames.last.ground = false;
      }
    }
  }
  if (mark &&
      tested != null &&
      out.readers.isNotEmpty &&
      !out.writer &&
      !out.mutualRef &&
      !out.unkept) {
    final readers = out.readers.toList(growable: false);
    final wait = tested.groundWait;
    if (wait == null) {
      tested.groundWait = GroundWait(readers);
    } else {
      wait.readers = readers;
    }
  }
  return out;
}

/// Marks [struct], ground on the heap's bindings, and every structure in it
/// that has no mark, and returns their number.  A walk that took a structure's
/// kept readers ([StructTerm.groundWait]) in place of its arguments has not
/// come to the structures in it.
int _markGround(HeapFCP heap, StructTerm struct) {
  var marked = 0;
  final pending = <StructTerm>[struct];
  while (pending.isNotEmpty) {
    final s = pending.removeLast();
    if (s.groundMark) continue;
    s
      ..groundMark = true
      ..groundWait = null;
    marked++;
    for (final arg in s.args) {
      Object? t = arg;
      while (t is VarRef) {
        final addr = t.addr;
        t = heap.isReader(addr)
            ? heap.getReaderValue(addr)
            : heap.getValue(addr);
      }
      if (t is StructTerm && !t.groundMark) pending.add(t);
    }
  }
  return marked;
}

/// ground/1 on [arg]: an unbound writer or a mutual reference fails it, no
/// readers substitution grounding either; unbound readers leave it undecided
/// ([_undecidedMember]); with none, it succeeds.  It marks what it finds ground
/// ([_termVariables]).
GuardResult _groundGuard(RunnerContext cx, Term arg) {
  final vars = _termVariables(cx, arg, mark: true);
  groundTestObserver?.call(vars.structures);
  if (vars.writer || vars.mutualRef) return GuardResult.failure;
  if (vars.readers.isNotEmpty) return _undecidedMember(cx, vars.readers);
  return GuardResult.success;
}

/// no_readers/1 on [arg]: its unbound readers, none succeeding and some leaving
/// it undecided ([_undecidedMember]).  GLP-Spec appendix-guards.tex:
/// "no_readers(f(X?)) suspends but known(f(X?)) succeeds."
GuardResult _noReadersGuard(RunnerContext cx, Term arg) {
  final readers = _termVariables(cx, arg).readers;
  if (readers.isEmpty) return GuardResult.success;
  return _undecidedMember(cx, readers);
}

/// A guard member left undecided on [readers], as [_undecidedMember] decides
/// it: suspended, its readers of the goal in the clause's suspension set Si and
/// the next member tried, or failed.  "A guard conjunction succeeds if all
/// members succeed; it suspends if any member suspends and none fail; it fails
/// if any member fails" (GLP-Spec glp.tex, Guards), whatever the order of its
/// members: a member that fails leaves the clause, its Si with it (the drivers'
/// next clause, [SuspensionSet.touched] unset), and a clause whose Si is
/// non-empty at commit suspends ([OpExecutors.execCommit]).  Until 2026-10-02 a
/// member that suspended added its readers to the goal's U and left the clause,
/// so a later member that fails was never tried: c1(N, M) :- N? > 5, M? > 5
/// suspended c1(X?, 3), where the same guards swapped failed it (GLP #3
/// Cowork, 2026-10-02 08:40 UTC, G).
StepOutcome _guardUndecided(RunnerContext cx, Iterable<HeapCell> readers) =>
    _guardStep(_undecidedMember(cx, readers));

/// The step a guard member's decision is: a failure leaves the clause, and
/// a success, or a suspension whose readers are in Si, goes on to the next
/// member.
StepOutcome _guardStep(GuardResult decision) => decision == GuardResult.failure
    ? StepOutcome.nextClause
    : StepOutcome.advance;

/// A guard member that does not succeed, where some instance of it under a
/// readers substitution would (GLP-Spec glp.tex, Guards): it suspends, or it
/// fails, by whose readers [readers] are --- the unbound readers it was decided
/// on.  [negated] is `=?\=`'s, whose success is that no readers substitution
/// makes its two arguments ground and equal, and [unknown] that the decision
/// met an unknown variable besides [readers] ([RunnerContext.unknownKeys]).
///
/// "If a GLP goal A cannot be reduced now, but there is a readers substitution
/// σ such that Aσ can be reduced, such readers are identified, the goal A
/// suspends on these readers" (glp.tex): a goal suspends on its own readers,
/// those it holds ([_readersOfGoal]), and no readers substitution binds a
/// variable the clause alone holds --- a fresh one of the head, in a structure
/// it gives a goal writer, or the clause's own output (GLP #3 Cowork,
/// 2026-10-02 15:31 UTC, A).  So the member waits on the goal's readers among
/// [readers], and fails where waiting cannot decide it:
///
/// - Every guard but `=?\=` succeeds only where each of [readers] is bound:
///   one the clause alone holds stays unbound in every instance, and the
///   member fails.
/// - `=?\=` succeeds in an instance assigning a reader of the goal a term with
///   a fresh writer in it, which no readers substitution grounds, and fails
///   where [readers] hold none of the goal's.
///
/// An unknown variable --- its writer occurrence under a goal reader the head
/// suspends on, its value the goal's subterm there, not yet given --- stands
/// for any term ([RunnerContext.unknownKeys]): it is a variable of the goal,
/// and adds no reader to Si, the clause already suspending on the goal reader
/// above it.  Until 2026-10-02 the member waited on every one of [readers],
/// and a goal whose clause guarded a variable it alone held waited for ever:
/// hq(f(X), Y, yes) :- X? =?= w(Y?) | true and hw(f(X), Y, yes) :- X? =?\= Y? |
/// true held hq(W, b, R) and hw(W, b, R).
GuardResult _undecidedMember(RunnerContext cx, Iterable<HeapCell> readers,
    {bool negated = false, bool unknown = false}) {
  var metUnknown = unknown;
  // Each reader not of an unknown variable, by the variable it stands for.
  final variableOf = <HeapCell, Object>{};
  for (final r in readers) {
    final v = _variableAt(cx, r);
    if (v == null) continue;
    if (v is HeapCell && cx.unknownKeys.contains(v)) {
      metUnknown = true;
    } else {
      variableOf[r] = v;
    }
  }
  final ofGoal = _readersOfGoal(cx, variableOf.values.toSet());
  final waitOn = [
    for (final e in variableOf.entries)
      if (ofGoal.contains(e.value)) e.key,
  ];
  final heldByClause = waitOn.length < variableOf.length;
  if (negated ? (waitOn.isEmpty && !metUnknown) : heldByClause) {
    return GuardResult.failure;
  }
  cx.Si.addAll(waitOn);
  return GuardResult.suspend;
}

/// The variable the occurrence at [addr] stands for, its bindings on the heap
/// followed: the address of the unbound writer cell its chain ends at; null
/// where the chain ends at a value.
Object? _variableAt(RunnerContext cx, HeapCell addr) {
  final end = cx.rt.heap.derefAddr(addr);
  if (end is VarRef) return end.addr;
  return null;
}

/// Which of [variables] --- each as [_variableAt] gives it --- the goal holds a
/// reader of: a reader reachable from the goal's arguments through the
/// bindings on the heap, the tentative ones (σ̂) aside, they being the
/// clause's.  An occurrence is a reader where its chain passes a reader: one
/// that does not start at the unbound writer cell it ends at, a writer being
/// bound to a reader or a term and never to a writer.  The goal is searched
/// breadth first, until every one is found: a guard waits on readers the head
/// matched, near the top of the goal's arguments, whatever lies deeper in
/// them.
Set<Object> _readersOfGoal(RunnerContext cx, Set<Object> variables) {
  final heap = cx.rt.heap;
  final found = <Object>{};
  if (variables.isEmpty) return found;
  final pending = Queue<Object?>.of(cx.env.values);
  final seen = <HeapCell>{};
  final seenStructs = Set<StructTerm>.identity();
  while (pending.isNotEmpty && found.length < variables.length) {
    final t = pending.removeFirst();
    if (t is VarRef) {
      final addr = t.addr;
      if (!seen.add(addr)) continue;
      final end = heap.derefAddr(addr);
      if (end is VarRef) {
        if (end.addr != addr && variables.contains(end.addr)) {
          found.add(end.addr);
        }
      } else {
        pending.add(end);
      }
    } else if (t is StructTerm) {
      // A structure carrying the ground mark ([_termVariables]) holds no
      // variable, so its arguments are not searched.  Until 2026-11-28 they
      // were: a goal waiting on a ground guard over a term in the making
      // searched the whole of its arguments at each try, and the checker of
      // speech-act schemas ran past an hour on a contract of 550 schemas.
      if (!t.groundMark && seenStructs.add(t)) pending.addAll(t.args);
    }
  }
  return found;
}

/// The guards [_evaluateGuard] evaluates, by name and arity: the guard
/// predicates of the catalogue (GLP-Spec appendix-guards.tex) the runtime
/// implements and the generic guard instruction names.  `ground/1`, `known/1`,
/// `otherwise/0` and `=?=/2` have instructions of their own besides (codegen.dart,
/// _generateGuard); `no_readers/1` has only its instruction, which takes a
/// variable.  The compiler refuses a guard instruction naming anything else, so
/// an unknown guard is refused at compile time (codegen.dart) and never reaches
/// the evaluator.  `valid_attestation/4` is no guard: the catalogue's guard
/// table does not carry it and `signature/2` does its work (GLP, 2026-09-20
/// 11:53 UTC); it was evaluated here until 2026-10-10.
const Set<String> runtimeGuards = {
  '</2', '>/2', '=</2', '>=/2', '=:=/2', '=\\=/2', '@</2',
  'ground/1', 'known/1', 'integer/1', 'string/1', 'constant/1', 'number/1',
  'real/1', 'list/1', 'compound/1', 'module/1', 'is_mutual_ref/1', 'unknown/1',
  'otherwise/0', 'wait/1', 'wait_until/1', 'when_idle/0', 'no_readers/1',
  'widowed_writer/1', 'widowed_reader/1', '=?=/2', '=?\\=/2',
};

/// The arithmetic comparison guards (GLP-Spec appendix-guards.tex,
/// "Arithmetic comparison guards"), by name: each evaluates both operands as
/// arithmetic expressions in [_evaluateGuard] before it is decided.
const Set<String> _arithmeticComparisons = {'<', '>', '=<', '>=', '=:=', '=\\='};

/// The guards that decide the unbound readers of their arguments themselves
/// ([OpExecutors.execGuard]).
const Set<String> _decidesItsReaders = {
  ..._arithmeticComparisons, //
  'unknown', 'widowed_writer', 'widowed_reader', '=?=', '=?\\=', '@<',
};

/// Whether constant [a] precedes constant [b] in the standard order of
/// constants, which `@<` decides (GLP-Spec appendix-guards.tex, 2bfb42b): "a
/// number precedes a string; numbers compare by value, and strings by the codes
/// of their characters, lexicographically".  Each is a [num], a [String] or the
/// empty list [Nil].  No paper places the empty list in this order; it keeps
/// the place it had before the order was written, by its text `[]`.
bool _precedesInStandardOrder(Object a, Object b) {
  final x = a is Nil ? a.toString() : a;
  final y = b is Nil ? b.toString() : b;
  if (x is num && y is num) return x < y;
  if (x is num) return true; // a number precedes a string
  if (y is num) return false;
  return _compareCharacterCodes(x as String, y as String) < 0;
}

/// [a] against [b] by the codes of their characters, lexicographically: the
/// first differing code decides, and a proper prefix precedes.  A character's
/// code is its Unicode code point, so a character beyond U+FFFF, which Dart
/// holds as two UTF-16 code units, is compared as the one character it is.
int _compareCharacterCodes(String a, String b) {
  final ia = a.runes.iterator;
  final ib = b.runes.iterator;
  while (true) {
    final moreA = ia.moveNext();
    final moreB = ib.moveNext();
    if (!moreA) return moreB ? -1 : 0;
    if (!moreB) return 1;
    final d = ia.current - ib.current;
    if (d != 0) return d;
  }
}

/// The time guards' suspension (`wait/1`, `wait_until/1`): the goal suspends
/// on a reader the runtime binds when the machine's clock reads [deadline],
/// and succeeds when it is re-tried after that.  A goal that already waits
/// keeps suspending on its reader until the timer has fired.
GuardResult _waitOnTimer(RunnerContext cx, int deadline) {
  // Check if this goal already has a pending wait
  final existingReader = cx.rt.getWaitReader(cx.goalId);
  if (existingReader != null) {
    // Goal resumed after suspension - check if timer fired
    if (cx.rt.heap.isFullyBound(existingReader)) {
      // Timer fired, reader is bound - clear state and succeed
      cx.rt.clearWaitState(cx.goalId);
      return GuardResult.success;
    } else {
      // Timer hasn't fired yet - keep suspending on same reader
      cx.Si.add(existingReader);
      return GuardResult.suspend;
    }
  }

  // First call - create fresh reader/writer pair for timer notification
  final (writerAddr, readerAddr) = cx.rt.heap.allocateVariable();

  // Store wait state for this goal
  cx.rt.setWaitReader(cx.goalId, readerAddr);

  // Arm the timer that binds the writer when it fires, and count it pending
  // until its firing is applied ([GlpRuntime.armWait], where the firing's
  // comments are).  Until 2026-12-17 the timer was armed here, in the code
  // GlpRuntime.armWait now holds, which a restart shares to re-arm a
  // restored wait ([GlpRuntime.rearmRestoredWaits]; GLP Task 5a,
  // requirement 5).
  cx.rt.armWait(cx.goalId, deadline, writerAddr, readerAddr);

  // Suspend on the timer's reader, which the runtime binds: it is no
  // reader of the guard's argument ([_guardUndecided] decides those).
  // Until 2026-10-02 the reader went to U and the guard reported failure,
  // U telling the clause's suspension from a failure.
  cx.Si.add(readerAddr);
  return GuardResult.suspend;
}

/// The evaluation of a guard's operands in [_evaluateGuard], and what it met
/// on the way: the unbound readers that blocked it ([blockedReaders]), whether
/// an operand has no value under any readers substitution
/// ([undefinedInEveryInstance]), and whether an argument of `@<` is bound to a
/// term that is no constant ([noConstant]).  One per guard evaluated.
class _GuardOperands {
  final RunnerContext cx;
  _GuardOperands(this.cx);

  // Unbound readers that blocked arithmetic/constant evaluation of a guard
  // operand (readers nested inside expression structures — the top-level
  // dereference in execGuard does not descend into structures). Per the guards
  // reference (Comparison Guards), a comparison whose operand is an unbound
  // reader SUSPENDS; it fails only on bound, non-numeric operands or a false
  // comparison. When evaluation returns null AND this set is non-empty, the
  // guard suspends on these readers instead of failing.
  final blockedReaders = <HeapCell>{};

  // Whether an operand evaluated has no value under any readers substitution:
  // a bound term that is neither a number nor an arithmetic expression, an
  // unbound writer, which no readers substitution assigns, a quotient or
  // remainder whose divisor is zero or, under `//` and `mod`, which take
  // integers only, whose operand is no integer, or a function whose argument
  // is outside its domain.  Every arithmetic operator and function needs a
  // value of each of its operands, so then no instance of the comparison
  // succeeds, and it fails, whatever readers blocked the rest of it: "A guard
  // fails if no such instance exists" (GLP-Spec glp.tex, Guards).  Until
  // 2026-10-02 it waited on those readers: cz(X, yes) :- X? / 0 > 1 | true
  // held cz(Q?, R) (GLP #3 Cowork, 2026-10-02 17:12 UTC, S3).
  var undefinedInEveryInstance = false;
  num? undefined() {
    undefinedInEveryInstance = true;
    return null;
  }

  // The number an arithmetic expression of type Exp evaluates to (the root
  // self.glp): numbers, +, -, *, /, // and mod, pow and the sixteen unary
  // functions, each as its kernel computes it --- "Arithmetic comparison
  // guards evaluate their arguments as arithmetic expressions of type Exp"
  // (GLP-Spec appendix-guards.tex, 026515d).  Null where an unbound reader
  // blocks it ([blockedReaders]) or it has no value ([undefined]): a `-` of
  // one argument among them, unary negation being no operator of Exp (TGLP
  // 6858789, appendix-root-self.tex).
  num? evaluateNumeric(Term t) {
    final v = _resolve(cx, t);
    if (v is ConstTerm && v.value is num) return v.value as num;
    if (v is VarRef) {
      if (v.isReader) {
        blockedReaders.add(v.addr); // Unbound reader blocks evaluation
        return null;
      }
      // An unbound writer: no readers substitution assigns it.  One that
      // stands for an unknown variable, any term, is left as it was.
      return cx.unknownKeys.contains(v.addr) ? null : undefined();
    }
    if (v is StructTerm) {
      // Evaluate arithmetic expression
      switch (v.functor) {
        case '+':
          if (v.args.length != 2) return undefined();
          final a = evaluateNumeric(v.args[0]);
          final b = evaluateNumeric(v.args[1]);
          if (a == null || b == null) return null;
          return a + b;
        case '-':
          if (v.args.length != 2) return undefined();
          final a = evaluateNumeric(v.args[0]);
          final b = evaluateNumeric(v.args[1]);
          if (a == null || b == null) return null;
          return a - b;
        case '*':
          if (v.args.length != 2) return undefined();
          final a = evaluateNumeric(v.args[0]);
          final b = evaluateNumeric(v.args[1]);
          if (a == null || b == null) return null;
          return a * b;
        case '/':
          if (v.args.length != 2) return undefined();
          final a = evaluateNumeric(v.args[0]);
          final b = evaluateNumeric(v.args[1]);
          // A zero divisor aborts whatever the dividend becomes.
          if (b == 0) return undefined();
          if (a == null || b == null) return null;
          return a / b;
        case '//':
        case 'mod':
          // Integers only, as '_idiv' and '_mod' take them: an operand that
          // is no integer has no value, nor has a zero divisor, whatever
          // readers stand in the other (GLP-Spec appendix-guards.tex,
          // 026515d; GLP #3 Cowork, 2026-10-02 20:58 UTC, "20:10" B).  Until
          // 2026-10-02 `//` divided reals and `mod` truncated its operands, so
          // X? mod 0.5 =:= 1 with X = 5 threw IntegerDivisionByZeroException.
          if (v.args.length != 2) return undefined();
          final a = evaluateNumeric(v.args[0]);
          final b = evaluateNumeric(v.args[1]);
          if (a != null && a is! int) return undefined();
          if (b != null && (b is! int || b == 0)) return undefined();
          if (a == null || b == null) return null;
          return v.functor == '//' ? a ~/ b : a % b;
        default:
          // pow and the sixteen unary functions of Exp, each as its kernel
          // computes it ([expFunction]): an argument outside the function's
          // domain has no value, whatever readers stand elsewhere (GLP-Spec
          // appendix-guards.tex, 026515d; GLP #3 Cowork, 2026-10-02 20:58
          // UTC, "20:10" C).  Any other functor is no arithmetic one and has
          // no value either.  Until 2026-10-02 every function came here and
          // had none, so sqrt(X?) > 1 never succeeded.
          if (!isExpFunction(v.functor, v.args.length)) return undefined();
          final xs = [for (final a in v.args) evaluateNumeric(a)];
          if (xs.contains(null)) return null;
          return expFunction(v.functor, [for (final x in xs) x!]) ??
              undefined();
      }
    }
    // A bound term that is not a number: a constant of another kind, a
    // string, a module value.
    return undefined();
  }

  // Set where an argument is bound to a term that is no constant.
  var noConstant = false;
  // The constant an argument is, as the order takes it: a number (num), a
  // string (String) or the empty list ([Nil]); null where it is not yet
  // known (its reader recorded) or is no constant.
  Object? evalConst(Term t) {
    final v = _resolve(cx, t);
    if (v is VarRef) {
      if (v.isReader) blockedReaders.add(v.addr);
      return null;
    }
    if (v is ConstTerm) {
      final k = v.value;
      if (k is String || k is num || k is Nil) return k;
    }
    noConstant = true;
    return null;
  }
}

/// The guard [predicateName] on [args], each resolved ([_resolve]).
GuardResult _evaluateGuard(
    String predicateName, List<Term> args, RunnerContext cx) {
  Object? getValue(Term v) => v is ConstTerm ? v.value : v;

  final operands = _GuardOperands(cx);

  // A guard operand failed to evaluate: undecided if unbound readers blocked
  // the evaluation (guards-reference: comparison guards suspend on unbound
  // reader operands), suspending on the goal's and failing on one the clause
  // alone holds ([_undecidedMember]); fail otherwise (bound but non-numeric —
  // a type error).
  GuardResult blockedOrFail() {
    if (operands.blockedReaders.isNotEmpty) {
      return _undecidedMember(cx, operands.blockedReaders);
    }
    return GuardResult.failure;
  }

  // A comparison whose operands did not both evaluate: it fails where one has
  // no value under any readers substitution ([undefinedInEveryInstance]),
  // whatever readers blocked the other, and is otherwise as above.
  GuardResult comparisonBlockedOrFail() =>
      operands.undefinedInEveryInstance ? GuardResult.failure : blockedOrFail();

  switch (predicateName) {
    // The arithmetic comparison guards ([_arithmeticComparisons]): both
    // operands evaluated, left first, and compared by the operator.
    case '<':
    case '>':
    case '=<':
    case '>=':
    case '=:=':
    case '=\\=':
      if (args.length < 2) return GuardResult.failure;
      final a = operands.evaluateNumeric(args[0]);
      final b = operands.evaluateNumeric(args[1]);
      if (a != null && b != null) {
        final holds = switch (predicateName) {
          '<' => a < b,
          '>' => a > b,
          '=<' => a <= b,
          '>=' => a >= b,
          '=:=' => a == b,
          _ => a != b,
        };
        return holds ? GuardResult.success : GuardResult.failure;
      }
      return comparisonBlockedOrFail();

    // The standard order of constants (GLP-Spec appendix-guards.tex, 2bfb42b):
    // "@< succeeds if both arguments are ground constants and the first
    // precedes the second in the standard order of constants: a number
    // precedes a string; numbers compare by value, and strings by the codes of
    // their characters, lexicographically" ([_precedesInStandardOrder]).  An
    // argument bound to a term that is no constant fails the guard, whatever
    // the other is: no instance of it succeeds (glp.tex, Guards).  Until
    // 2026-10-09 it compared the printed text of the two, so 10 @< 9 and
    // -1 @< -2 succeeded, 9 @< 10 and 5 @< '!' failed, and f(a) @< X? waited
    // on X?.
    case '@<':
      if (args.length < 2) return GuardResult.failure;
      final lc = operands.evalConst(args[0]);
      final rc = operands.evalConst(args[1]);
      if (lc != null && rc != null) {
        return _precedesInStandardOrder(lc, rc)
            ? GuardResult.success
            : GuardResult.failure;
      }
      if (operands.noConstant) return GuardResult.failure;
      return blockedOrFail();

    // Type guards
    case 'ground':
      // A term built in the guard, decided as ground (0x41) decides a
      // variable ([_groundGuard]).  Until 2026-10-02 this succeeded on any
      // term, the caller having looked for unbound readers at its top alone:
      // ground(h(Z?)) succeeded with Z? unbound, ground(h(W)) with W an
      // unbound writer, and ground(h(M?)) on a mutual reference.
      if (args.isEmpty) return GuardResult.failure;
      return _groundGuard(cx, args[0]);

    case 'no_readers':
      if (args.isEmpty) return GuardResult.failure;
      return _noReadersGuard(cx, args[0]);

    case 'widowed_writer':
    case 'widowed_reader':
      // The GLP paper 6596c6b, appendix-guards.tex, the guard table:
      // widowed_writer(X), "the reader paired to the writer the argument
      // stands for is reachable from no goal of the agent, the goal being
      // reduced not counted, and occurs in no link end the agent holds";
      // widowed_reader(X?),
      // "the writer paired to the reader the argument stands for" likewise;
      // each declared in its one mode, `procedure widowed_writer(_).` and
      // `procedure widowed_reader(_?).`.  The head's binding makes the
      // clause's variable the goal's (Remark Guards and SRSW: the variable in
      // the guard, its pair in the head, neither elsewhere): a head reader X?
      // against the goal's unbound writer W makes X stand for W
      // ([_matchVariable]), and a head writer X against the goal's reader
      // R? makes X? stand for R?.  The variables reachable are those of the agent's
      // state as the store saves it, the goal being reduced left out
      // ([GlpRuntime.cellOccurs]); a variable sent to another agent occurs in
      // its link end, until the end is retired (IGLP cec4682, Definition
      // "Retire").  An argument that is not an unassigned variable of the
      // guard's mode --- a value, a reader whose writer is assigned, or a
      // variable of the other mode --- is never widowed, and the guard fails.
      // While the paired variable is reachable the goal suspends on a reader the
      // scheduler assigns at quiescence once it is reachable from nowhere
      // ([GlpRuntime.wakeWidowed]): the guard is monotonic.
      if (args.isEmpty) return GuardResult.failure;
      final heap = cx.rt.heap;
      final x = args[0];
      if (x is! VarRef) return GuardResult.failure;
      final HeapCell? paired;
      if (predicateName == 'widowed_writer') {
        paired = x.isReader ? null : heap.pairedReaderAddr(x.addr);
      } else {
        paired = x.isReader ? x.writer : null;
      }
      if (paired == null) return GuardResult.failure;
      if (!cx.rt.cellOccurs(paired, exceptGoal: cx.goalId)) {
        cx.rt.clearWidowWait(cx.goalId);
        return GuardResult.success;
      }
      cx.Si.add(cx.rt.widowReader(cx.goalId, paired));
      return GuardResult.suspend;

    case 'known':
      // Check if argument is not a variable
      if (args.isEmpty) return GuardResult.failure;
      final arg = args[0];
      if (arg is VarRef) {
        return GuardResult.failure;
      }
      return GuardResult.success;

    case 'integer':
      // Test if Xi is an integer
      if (args.isEmpty) return GuardResult.failure;
      final val = getValue(args[0]);
      return (val is int) ? GuardResult.success : GuardResult.failure;

    case 'string':
      // Succeeds if X is a String: a string, or the empty list [], whose type
      // is String (TGLP appendix-root-self.tex: "The empty list is a String,
      // hence a Constant"), though as a value it is the constant [] and no
      // string ([nil]).
      if (args.isEmpty) return GuardResult.failure;
      final val = getValue(args[0]);
      return val is String || val is Nil
          ? GuardResult.success
          : GuardResult.failure;

    case 'constant':
      // Succeeds if X is a constant. Per the root self.glp type definitions
      // `Constant ::= Number ; String ; Module` — a String (the empty list []
      // among them, by its type: TGLP appendix-root-self.tex), a Number, or a
      // Module term. The guard previously rejected module terms, disagreeing
      // with the types.
      if (args.isEmpty) return GuardResult.failure;
      final val = getValue(args[0]);
      return val is String || val is Nil || val is num || val is ModuleTerm
          ? GuardResult.success
          : GuardResult.failure;

    case 'number':
      // Succeeds if X is a number
      if (args.isEmpty) return GuardResult.failure;
      final val = getValue(args[0]);
      return val is num ? GuardResult.success : GuardResult.failure;

    case 'real':
      // Succeeds if X is a Real (GLP-Spec appendix-guards.tex, 12be29b:
      // `procedure real(Real?).`, Ground yes), the runtime's floating-point
      // number, a double: the lexer reads a literal with a decimal point as
      // one, and `/` and '_real' give one.  So real(2.0) succeeds and real(2),
      // an Integer, fails, as integer(2.0) does.  An unbound reader leaves it
      // undecided before it is reached ([OpExecutors.execGuard]).
      if (args.isEmpty) return GuardResult.failure;
      final val = getValue(args[0]);
      return (val is double) ? GuardResult.success : GuardResult.failure;

    case 'list':
      // Succeeds if X is a list ([] or [H|T])
      if (args.isEmpty) return GuardResult.failure;
      final val = getValue(args[0]);
      if (val is Nil) {
        return GuardResult.success;
      }
      // Non-empty list: StructTerm('.', [head, tail])
      if (val is StructTerm && val.functor == '.' && val.args.length == 2) {
        return GuardResult.success;
      }
      return GuardResult.failure;

    case 'compound':
      // Succeeds if X is a compound term (structure with functor and arity > 0)
      // Per guards-reference.md: "Test for compound term"
      // Lists are compound since [X|Xs] = '.'(X, Xs)
      // Does NOT imply groundness - may contain unbound subterms
      if (args.isEmpty) return GuardResult.failure;
      final val = getValue(args[0]);
      if (val is StructTerm && val.args.isNotEmpty) {
        return GuardResult.success;
      }
      return GuardResult.failure;

    case 'module':
      // Succeeds if X is a ModuleTerm (ground module reference)
      if (args.isEmpty) return GuardResult.failure;
      final mval = getValue(args[0]);
      if (mval is ModuleTerm) {
        return GuardResult.success;
      }
      return GuardResult.failure;

    case 'is_mutual_ref':
      // Succeeds if X is a MutualRefTerm.  It grounds nothing ("Ground: no",
      // GLP-Spec appendix-guards.tex); a repeated reader of a mutual reference
      // is licensed by its type, MutualRef (TGLP typed-glp.tex, 350eb7d).
      if (args.isEmpty) return GuardResult.failure;
      final val = getValue(args[0]);
      if (val is MutualRefTerm) {
        return GuardResult.success;
      }
      return GuardResult.failure;

    case 'unknown':
      // Test if dereferencing leads to an unbound variable
      // Per spec: "Succeeds if X is bound to an unbound variable"
      // This means we follow the binding chain to its end
      if (args.isEmpty) return GuardResult.failure;
      return args[0] is VarRef ? GuardResult.success : GuardResult.failure;

    // Control guards
    case 'otherwise':
      // Unreachable: execGuard routes a generic call of otherwise/0 to
      // execOtherwise (0x46), the one rule for it.  Reaching here is a fault.
      throw StateError(
          'otherwise/${args.length} reached the guard evaluator; otherwise '
          'takes no arguments and is decided by execOtherwise (0x46)');

    // Time guards
    case 'wait':
      // wait(Duration) - Wait for Duration milliseconds using GLP suspension
      // Semantics:
      // - Unbound Duration: handled by caller (suspend on reader)
      // - Non-number: fail
      // - Duration <= 0: succeed immediately
      // - Duration > 0: create reader/writer pair, start timer, suspend on reader
      //   Timer fires → binds writer → ROQ reactivates goal
      // IMPORTANT: On resume, check if timer has already fired (avoid infinite loop)
      if (args.isEmpty) return GuardResult.failure;
      final duration = operands.evaluateNumeric(args[0]);
      if (duration == null) return blockedOrFail();
      if (duration <= 0) return GuardResult.success;
      // A wait that has begun keeps the time it ends at, on the machine's
      // clock; the time given here is used only where it begins.
      return _waitOnTimer(cx, cx.rt.machineNow + duration.toInt());

    case 'wait_until':
      // wait_until(Timestamp) - Suspend until absolute time has passed
      // Semantics:
      // - Unbound Timestamp: handled by caller (suspend on reader)
      // - Non-number: fail
      // - current time >= Timestamp: succeed
      // - current time < Timestamp: suspend until time passes (timer-based)
      if (args.isEmpty) return GuardResult.failure;
      final timestamp = operands.evaluateNumeric(args[0]);
      if (timestamp == null) return blockedOrFail();
      // The current time is the machine's clock's (GLP-Spec
      // appendix-guards.tex, "Clock access (now/1, set_clock/1)").
      if (cx.rt.machineNow >= timestamp) return GuardResult.success;

      // Time hasn't arrived yet — use timer-based suspension (same as wait)
      return _waitOnTimer(cx, timestamp.ceil());

    case 'when_idle':
      // GLP-Spec appendix-guards.tex (e3a8d52), the time guards: "when_idle
      // suspends while the machine has a Reduce or a Communicate to make, and
      // succeeds when it has none."  The machine's idleness decides it: its
      // queue empty, this goal having been taken from it, and in madGLP its
      // outbox too (IGLP eadadcd, Implementation Notes, "The when_idle
      // Guard"; GlpRuntime.isIdle).  Otherwise the goal suspends on a reader
      // the scheduler assigns when the machine is idle (GlpRuntime.wakeIdle),
      // and is re-tried then.
      if (cx.rt.isIdle) {
        cx.rt.clearIdleWait(cx.goalId);
        return GuardResult.success;
      }
      cx.Si.add(cx.rt.idleReader(cx.goalId));
      return GuardResult.suspend;

    case '=?=':
    case '=?\\=':
      // The ground equality guards (GLP-Spec appendix-guards.tex, bbff21d),
      // decided as ground_equal (0x45) decides =?= ([_groundEqualityGuard]).
      // =?\= has no instruction of its own (IGLP code-format-fragment.tex,
      // 9b45225), so every =?\= comes here, and every =?= with an operand that
      // is not a variable; [execGuard] leaves their unbound readers to the
      // decision.
      if (args.length < 2) return GuardResult.failure;
      return _groundEqualityGuard(predicateName, args[0], args[1], cx);

    default:
      // Unreachable: the compiler refuses a guard instruction that names no
      // guard of [runtimeGuards] (codegen.dart, _generateGuard).  Until
      // 2026-10-02 an unknown guard printed a [WARN] here and failed the
      // clause at run time.
      throw StateError('unknown guard predicate $predicateName/${args.length} '
          'reached the guard evaluator; the compiler refuses an unknown guard');
  }
}

/// What the ground equality guards decide of their two arguments, `=?=` and
/// `=?\=` alike.  A guard predicate states its success condition and nothing
/// else (GLP-Spec appendix-guards.tex, bbff21d): "=?= succeeds if both
/// arguments are ground and equal.  =?\= succeeds if no readers substitution
/// makes them ground and equal."  Suspension and failure follow from the guard
/// semantics (glp.tex, Guards): "A guard suspends if it does not succeed but
/// some instance of it under a readers substitution would succeed.  A guard
/// fails if no such instance exists."  So one question decides both guards,
/// whether some readers substitution makes the two ground and equal
/// ([_decideGroundEquality], for ground_equal (0x45) and the generic guard call
/// alike), and [_groundEqualityGuard] reads its answer for each.
enum _GroundEquality {
  /// Both are ground and equal.  `=?=` succeeds.  `=?\=` fails: a readers
  /// substitution leaves ground terms as they are, so its every instance is the
  /// guard itself, which the empty substitution makes ground and equal.
  equal,

  /// Not both ground, and some readers substitution makes them ground and
  /// equal: no unbound writer stands in either, and the two unify with readers
  /// alone assigned.  Neither guard succeeds, and each is decided on the
  /// unbound readers of the two by whose readers they are ([_undecidedMember]):
  /// `=?=`'s instance under that substitution succeeds, where it binds only
  /// readers of the goal; `=?\=`'s instance under a substitution assigning one
  /// of the goal's readers a term with a fresh writer in it, which no readers
  /// substitution grounds, does.
  unifiable,

  /// No readers substitution makes them ground and equal: an unbound writer
  /// stands in one or the other, which no readers substitution grounds, or the
  /// two do not unify with readers alone assigned --- two constants that
  /// differ, a clash of functor or arity, a reader that would have to stand
  /// for two different terms or for a term containing itself --- whatever
  /// stands elsewhere in either.  `=?=` fails, no instance of it succeeding.
  /// `=?\=` succeeds.
  never,
}

/// Decide whether some readers substitution makes [left] and [right] ground
/// and equal ([_GroundEquality]), and give the unbound readers of the two, on
/// which each guard suspends where it does.
///
/// The two are unified with readers alone assigned, traversed jointly as term
/// matching traverses a goal and a head (GLP-Spec appendix-term-matching.tex),
/// the assignments kept here and never applied: two compounds of one functor
/// and arity are descended into, two constants compared, an unbound reader
/// assigned the value it meets or aliased to the reader it meets, and anything
/// else is a clash.  A clash, or an unbound writer met, decides `never`
/// whatever stands elsewhere in either; so does a mutual reference, which holds
/// the writer of a stream tail and is "neither ground nor a constant type"
/// (TGLP typed-glp.tex).  Where the two unify, the values the readers were
/// assigned are scanned for the variables in them: a writer decides `never`,
/// and so does a reader that would stand for a term containing itself (the
/// occurs check).  Then no unbound reader met is `equal`, and some is
/// `unifiable`.  A variable that stands for an unknown variable
/// ([RunnerContext.unknownKeys]) stands for any term, and is assigned as a
/// reader is, whatever its polarity: so `X? =?= g(W)`, X unknown, is `never`,
/// no term X stands for making the two ground and equal (GLP #3 Cowork,
/// 2026-10-02 15:31 UTC, B).
(_GroundEquality, Set<HeapCell>) _decideGroundEquality(
    Term left, Term right, RunnerContext cx) {
  final never = (_GroundEquality.never, <HeapCell>{});

  // Whether [v] may be assigned a term: a reader, or a variable that stands
  // for an unknown variable, any term, of either polarity
  // ([RunnerContext.unknownKeys]).
  bool assignable(VarRef v) => v.isReader || cx.unknownKeys.contains(v.addr);

  // Two constants, or a constant and an unbound variable: decided at once.
  {
    final x = _resolve(cx, left);
    final y = _resolve(cx, right);
    if (x is ConstTerm && y is ConstTerm) {
      return x.value == y.value ? (_GroundEquality.equal, <HeapCell>{}) : never;
    }
    if (x is VarRef && y is ConstTerm || x is ConstTerm && y is VarRef) {
      final v = (x is VarRef ? x : y) as VarRef;
      return assignable(v)
          ? (_GroundEquality.unifiable, <HeapCell>{}..add(v.addr))
          : never;
    }
  }

  // The unbound readers met, by their writers, each as it is suspended on.
  final readers = <HeapCell, HeapCell>{};
  // The assignments to readers that make the two equal: a reader's writer to
  // the value it stands for, or to the unbound reader it is aliased to.
  final assigned = <HeapCell, Term>{};
  // An assigned reader's key to the keys of the readers in what it was
  // assigned, for the occurs check.
  final contains = <HeapCell, Set<HeapCell>>{};
  // The compound values assigned to readers, scanned once the two unify.
  final assignedCompounds = <(HeapCell, StructTerm)>[];

  // [term] resolved ([_resolve]), and an unbound reader the assignments above
  // give a value or an alias followed to what it stands for.
  Term resolveAssigned(Term term) {
    var value = _resolve(cx, term);
    while (value is VarRef && value.isReader) {
      final stands = assigned[value.writer];
      if (stands == null) break;
      value = _resolve(cx, stands);
    }
    return value;
  }

  void noteReader(VarRef v) => readers.putIfAbsent(v.writer, () => v.addr);

  // Unify [a] with [b], readers alone assigned: false at a clash, an unbound
  // writer or a mutual reference, which decide `never`.
  bool unify(Term a, Term b) {
    final pairs = <(Term, Term)>[(a, b)];
    final walked = <(Term, Term)>{};
    while (pairs.isNotEmpty) {
      final (x, y) = pairs.removeLast();
      final vx = resolveAssigned(x);
      final vy = resolveAssigned(y);
      if (vx is MutualRefTerm || vy is MutualRefTerm) return false;
      if (vx is VarRef || vy is VarRef) {
        for (final v in [vx, vy]) {
          if (v is! VarRef) continue;
          if (!assignable(v)) return false;
          noteReader(v);
        }
        if (vx is VarRef && vy is VarRef) {
          if (vx.writer != vy.writer) {
            assigned[vx.writer] = vy;
            contains[vx.writer] = {vy.writer};
          }
          continue;
        }
        final (reader, value) = vx is VarRef ? (vx, vy) : (vy as VarRef, vx);
        assigned[reader.writer] = value;
        if (value is StructTerm) assignedCompounds.add((reader.writer, value));
        continue;
      }
      if (!_sameFunctor(vx, vy)) return false;
      if (vx is! StructTerm || !walked.add((vx, vy))) continue;
      final argsY = (vy as StructTerm).args;
      for (var i = argsY.length - 1; i >= 0; i--) {
        pairs.add((vx.args[i], argsY[i]));
      }
    }
    return true;
  }

  // The variables in [value], assigned to the reader [key]: false at an
  // unbound writer or a mutual reference; each reader met is noted, as
  // contained in what [key] stands for.
  bool scan(HeapCell key, Term value) {
    final terms = <Term>[value];
    final visited = <Term>{};
    while (terms.isNotEmpty) {
      final v = _resolve(cx, terms.removeLast());
      if (v is MutualRefTerm) return false;
      if (v is VarRef) {
        if (!assignable(v)) return false;
        noteReader(v);
        (contains[key] ??= <HeapCell>{}).add(v.writer);
      } else if (v is StructTerm && visited.add(v)) {
        terms.addAll(v.args);
      }
    }
    return true;
  }

  // Whether some assigned reader stands, through the assignments, for a term
  // containing itself: a cycle in [contains].
  bool occurs() {
    final state = <HeapCell, bool>{}; // false: on the path; true: done
    for (final start in contains.keys) {
      if (state[start] == true) continue;
      state[start] = false;
      final path = <(HeapCell, Iterator<HeapCell>)>[(start, contains[start]!.iterator)];
      while (path.isNotEmpty) {
        final (node, next) = path.last;
        if (!next.moveNext()) {
          state[node] = true;
          path.removeLast();
          continue;
        }
        final k = next.current;
        final s = state[k];
        if (s == false) return true;
        if (s == null) {
          state[k] = false;
          path.add((k, (contains[k] ?? const <HeapCell>{}).iterator));
        }
      }
    }
    return false;
  }

  if (!unify(left, right)) return never;
  for (final (key, value) in assignedCompounds) {
    if (!scan(key, value)) return never;
  }
  if (readers.isEmpty) return (_GroundEquality.equal, const <HeapCell>{});
  if (occurs()) return never;
  return (_GroundEquality.unifiable, readers.values.toSet());
}

/// [guard], `=?=` or `=?\=`, on [left] and [right], as [_decideGroundEquality]
/// decides them: success, failure, or, where neither, as [_undecidedMember]
/// decides the member on their unbound readers --- suspension on the goal's,
/// which it adds to the clause's suspension set Si, the next member tried
/// ([_guardUndecided]), or failure.
GuardResult _groundEqualityGuard(
    String guard, Term left, Term right, RunnerContext cx) {
  final (decision, readers) = _decideGroundEquality(left, right, cx);
  final negated = guard == '=?\\=';
  switch (decision) {
    case _GroundEquality.equal:
      return negated ? GuardResult.failure : GuardResult.success;
    case _GroundEquality.never:
      return negated ? GuardResult.success : GuardResult.failure;
    case _GroundEquality.unifiable:
      return _undecidedMember(cx, readers, negated: negated);
  }
}

/// The opcode semantics, PC-agnostic: the byte loop (`ByteRunner`,
/// `engine_v2/interp.dart`) decodes an instruction's operands and calls the
/// method for its opcode, which returns a [StepOutcome] the loop maps to a
/// byte-offset PC.  Each method holds one opcode's semantics once, or that of
/// the opcodes that differ in the phase alone.
mixin OpExecutors {
  /// `clause_try` (0x01): reset clause-local state for a fresh clause attempt.
  StepOutcome execClauseTry(RunnerContext cx) {
    cx.clearClause();
    return StepOutcome.advance;
  }

  /// `halt` (0x06): terminate the goal.
  StepOutcome execHalt() => StepOutcome.halt;

  /// `proceed` (0x05): the clause body has been launched (or the goal is a
  /// fact); fire the reduction trace callback, then terminate this goal run.
  StepOutcome execProceed(RunnerContext cx) {
    cx.reductions++;
    if (cx.tracing) {
      final body = cx.spawnedGoals.isEmpty ? 'true' : cx.spawnedGoals.join(', ');
      cx.onReduction!(cx.goalId, cx.reformatHead(), body);
    }
    return StepOutcome.proceed;
  }

  /// `otherwise` (0x46): succeeds only if all previous clauses definitely
  /// failed; if any suspended (U non-empty) this clause suspends too.
  StepOutcome execOtherwise(RunnerContext cx) =>
      cx.U.isNotEmpty ? StepOutcome.nextClause : StepOutcome.advance;

  // ===== Head =====

  /// `head_constant` (0x10) and `head_nil` (0x11).
  StepOutcome execHeadConstant(RunnerContext cx, Object? value, int argSlot) =>
      _matchConstant(cx, cx.env.arg(argSlot)!, value);

  /// `head_structure` (0x12), and `head_list` (0x13) for `'.'/2`: "Lists are
  /// structures: a cell is the structure '.'/2" (IGLP code-format-fragment.tex).
  StepOutcome execHeadStructure(
          RunnerContext cx, String functor, int arity, int argSlot) =>
      _matchStructure(cx, cx.env.arg(argSlot)!, functor, arity);

  /// `get_variable` and `get_value`: a variable at an argument, its first
  /// occurrence among the arguments or a later one.
  StepOutcome execGetVariable(
          RunnerContext cx, int varIndex, int argSlot, bool isReader) =>
      _matchVariable(cx, cx.env.arg(argSlot)!, varIndex, isReader);

  /// `push` (0x24): keep the structure being traversed, before a nested one is.
  StepOutcome execPush(RunnerContext cx) {
    cx.parents.add((cx.currentStructure, cx.S, cx.building));
    return StepOutcome.advance;
  }

  /// `pop` (0x25): the nested structure into the register, to be placed in the
  /// one [execPush] kept, which the traversal returns to.
  StepOutcome execPop(RunnerContext cx, int regIndex) {
    cx.clauseVars[regIndex] = cx.currentStructure;
    final (struct, s, building) = cx.parents.removeLast();
    _enter(cx, struct, s, building);
    return StepOutcome.advance;
  }

  // ===== The next position of a structure, matched or built =====

  /// `unify_constant` and `set_constant`.
  StepOutcome execUnifyConstant(RunnerContext cx, Object? value) {
    if (cx.building) {
      _place(cx, ConstTerm(value));
      return StepOutcome.advance;
    }
    final goal = _nextSubterm(cx);
    return goal == null
        ? StepOutcome.advance
        : _matchConstant(cx, goal, value);
  }

  /// `unify_structure`: a nested structure.
  StepOutcome execUnifyStructure(RunnerContext cx, String functor, int arity) {
    if (cx.building) {
      _build(cx, functor, arity);
      return StepOutcome.advance;
    }
    final goal = _nextSubterm(cx);
    return goal == null
        ? StepOutcome.advance
        : _matchStructure(cx, goal, functor, arity);
  }

  /// `unify_variable`, `head_variable` and `set_variable`.  A variable with no
  /// value yet whose writer lies under a goal reader the clause suspended on is
  /// unknown ([RunnerContext.unknownKeys]).
  StepOutcome execUnifyVariable(
      RunnerContext cx, int varIndex, bool isReader) {
    if (cx.building) {
      _place(cx, _occurrence(cx, varIndex, isReader));
      return StepOutcome.advance;
    }
    final goal = _nextSubterm(cx);
    if (goal != null) return _matchVariable(cx, goal, varIndex, isReader);
    if (isReader) return StepOutcome.advance;
    final held = cx.clauseVars[varIndex];
    if (cx.repeatedHeadWriters.contains(varIndex) && held != null) {
      if (!identical(held, _skipped)) _markUnknown(cx, held);
    } else if (held == null ||
        _isGoalWriter(cx, held) && !_isUnknown(cx, held)) {
      cx.clauseVars[varIndex] = _skipped;
    }
    return StepOutcome.advance;
  }

  /// `unify_void` (0x22): [count] occurrences of `_`, each "a fresh writer with
  /// no paired reader" (TGLP typed-glp.tex, "Anonymous variables"), which as a
  /// head writer a goal writer fails.
  StepOutcome execUnifyVoid(RunnerContext cx, int count) {
    for (var i = 0; i < count; i++) {
      if (cx.building) {
        _place(cx, cx.rt.heap.allocateVariable().$1.ref);
        continue;
      }
      final goal = _nextSubterm(cx);
      if (goal != null && _isGoalWriter(cx, _goalTerm(cx, goal))) {
        return StepOutcome.nextClause;
      }
    }
    return StepOutcome.advance;
  }

  // ===== Commit, and the end of the clauses =====

  /// `commit` (0x04): a clause whose suspension set Si is non-empty cannot
  /// commit: its readers go to U.  Otherwise the writer bindings are applied to
  /// the heap, waking suspended goals, and the body is entered.  Si holds the
  /// readers the head suspended on and those of the guard members that
  /// suspended, no member having failed ([_guardUndecided]): "the writer mgu is
  /// the union of all writer assignments if no fail was encountered and the
  /// suspension set is empty" (GLP-Spec appendix-term-matching.tex, Definition
  /// "Term Matching").
  StepOutcome execCommit(RunnerContext cx) {
    // Two unbound writers the occurrences of a repeated head writer met at
    // one position, neither assigned by the head ([RunnerContext.writerPairs]):
    // the writer mgu has no term for them and no readers substitution gives
    // one, so the clause fails, whatever it suspended on, unless they are
    // unknown.
    if (cx.writerPairs.any((pair) =>
        !cx.unknownKeys.contains(pair.$1) &&
        !cx.unknownKeys.contains(pair.$2))) {
      return StepOutcome.nextClause;
    }
    if (cx.Si.isNotEmpty) {
      cx.U.addAll(cx.Si);
      cx.Si.clear();
      return StepOutcome.nextClause;
    }

    // The clause commits: a wait the goal began under a guard of another
    // clause is over ([Runtime.releaseWait]).  A wait under this clause's own
    // guard was cleared when the guard succeeded.
    cx.rt.releaseWait(cx.goalId);
    CommitOps.applySigmaHatFCP(heap: cx.rt.heap, sigmaHat: cx.sigmaHat)
        .forEach(cx.rt.enqueueReactivatedGoal);
    cx.sigmaHat.clear();
    cx.argSlots.clear();
    cx.inBody = true;
    return StepOutcome.advance;
  }

  /// `no_more_clauses` (0x03): all clauses exhausted. If U is non-empty the goal
  /// suspends on those readers; otherwise it fails definitively. Performs the
  /// suspension side effect itself (loop-agnostic: uses cx.goalId/kappa/U).
  StepOutcome execNoMoreClauses(RunnerContext cx) {
    if (cx.U.isNotEmpty) {
      cx.rt.suspendGoalFCP(
          goalId: cx.goalId, kappa: cx.kappa, readerVarIds: cx.U);
      cx.U.clear();
      cx.inBody = false;
      return StepOutcome.suspended;
    }
    cx.inBody = false;
    return StepOutcome.failed;
  }

  // ===== The arguments of a body goal or a guard =====

  /// `put_variable`.
  StepOutcome execPutVariable(
      RunnerContext cx, int varIndex, int argSlot, bool isReader) {
    _put(cx, argSlot, _occurrence(cx, varIndex, isReader));
    return StepOutcome.advance;
  }

  /// `put_constant` (0x31), `put_nil` (0x32), `put_bound_const` (0x39) and
  /// `put_bound_nil` (0x3A).
  StepOutcome execPutConstant(RunnerContext cx, Object? value, int argSlot) {
    _put(cx, argSlot, ConstTerm(value));
    return StepOutcome.advance;
  }

  /// `put_structure` (0x34): begin the structure of argument [argSlot], or,
  /// within one, a structure nested in it at the next position, whatever
  /// [argSlot].  The set_* and unify_* instructions that follow fill it
  /// ([_place]).
  StepOutcome execPutStructure(
      RunnerContext cx, String functor, int arity, int argSlot) {
    if (cx.targetSlot == null) {
      cx.targetSlot = argSlot;
    } else {
      execPush(cx);
    }
    _build(cx, functor, arity);
    if (arity == 0) _complete(cx);
    return StepOutcome.advance;
  }

  /// `put_list` (0x33): begin a list cell `'.'/2` for the writer that is the
  /// goal's argument [argSlot].  No compiler of this tree emits it; an artefact
  /// may carry it.
  StepOutcome execPutList(RunnerContext cx, int argSlot) {
    final arg = cx.env.arg(argSlot);
    if (arg is! VarRef || arg.isReader) {
      throw StateError('put_list: argument slot $argSlot holds no writer');
    }
    cx.argSlots[argSlot] = arg;
    return execPutStructure(cx, '.', 2, argSlot);
  }

  /// `allocate` (0x37): push an environment frame of [slots] permanent vars.
  /// [nextPc] is the continuation address (instruction index in the object
  /// loop, byte offset in the byte loop).
  StepOutcome execAllocate(RunnerContext cx, int slots, int nextPc) {
    if (!cx.inBody) {
      throw StateError('Allocate must be in BODY phase (after commit)');
    }
    cx.E = EnvironmentFrame(
      parent: cx.E,
      continuationPointer: cx.CP ?? nextPc,
      size: slots,
    );
    cx.CP = nextPc;
    return StepOutcome.advance;
  }

  /// `deallocate` (0x38): pop the current environment frame.
  StepOutcome execDeallocate(RunnerContext cx) {
    if (cx.E == null) {
      throw StateError('Deallocate with no environment frame');
    }
    final frame = cx.E!;
    cx.CP = frame.continuationPointer;
    cx.E = frame.parent;
    return StepOutcome.advance;
  }

  // ===== Guards =====
  //
  // An instruction that names a variable alone is decided on its reader
  // occurrence, as a generic call of the guard is: "Guard arguments are readers
  // paired to head writers" (GLP-Spec glp.tex, Definition "Guarded Clause").

  /// Whether the clause's variable [varIndex] has no value, and no readers
  /// substitution gives it one: it is a writer that the match has not assigned.
  /// `ground` and `known` fail on it.
  bool _hasNoValue(RunnerContext cx, int varIndex) {
    final held = cx.clauseVars[varIndex];
    return held == null ||
        held is VarRef &&
            !held.isReader &&
            !cx.sigmaHat.containsKey(held.addr) &&
            !cx.unknownKeys.contains(held.addr);
  }

  /// `ground` (0x41).
  StepOutcome execGround(RunnerContext cx, int varIndex) =>
      _hasNoValue(cx, varIndex)
          ? StepOutcome.nextClause
          : _guardStep(_groundGuard(cx, _occurrence(cx, varIndex, true)));

  /// `known` (0x42): only X itself is inspected, not its sub-terms.
  StepOutcome execKnown(RunnerContext cx, int varIndex) {
    if (_hasNoValue(cx, varIndex)) return StepOutcome.nextClause;
    final value = _resolve(cx, _occurrence(cx, varIndex, true));
    return value is VarRef
        ? _guardUndecided(cx, <HeapCell>{}..add(value.addr))
        : StepOutcome.advance;
  }

  /// `no_readers` (0x44).
  StepOutcome execNoReaders(RunnerContext cx, int varIndex) =>
      _guardStep(_noReadersGuard(cx, _occurrence(cx, varIndex, true)));

  /// `ground_equal` (0x45): X? =?= Y? ([_decideGroundEquality]).
  StepOutcome execGroundEqual(
          RunnerContext cx, int leftVarIndex, int rightVarIndex) =>
      _guardStep(_groundEqualityGuard('=?=', _occurrence(cx, leftVarIndex, true),
          _occurrence(cx, rightVarIndex, true), cx));

  /// `unknown` (0x43): the variable is unbound.  Codegen emits a generic guard
  /// call for it; it is reached from artefacts and hand-assembled tests.
  StepOutcome execUnknown(RunnerContext cx, int varIndex) =>
      _resolve(cx, _occurrence(cx, varIndex, true)) is VarRef
          ? StepOutcome.advance
          : StepOutcome.nextClause;

  /// `guard` (0x40): a generic guard-predicate call on the argument registers.
  /// If an argument is an unbound reader the guard is undecided on it
  /// ([_guardUndecided]), except where the guard's own decision counts them.
  /// success→advance; suspension→advance, its readers in Si;
  /// failure→nextClause.
  StepOutcome execGuard(RunnerContext cx, String predicateName, int arity) {
    // A generic guard call of `otherwise` --- hand-assembled bytecode, or an
    // artefact whose encoder did not use 0x46 --- takes 0x46's rule and no
    // other: it succeeds if all previous clauses for this procedure fail
    // (GLP-Spec appendix-guards.tex), so it waits while any of them suspends.
    if (predicateName == 'otherwise' && arity == 0) {
      return execOtherwise(cx);
    }
    final args = [
      for (var i = 0; i < arity; i++) _resolve(cx, cx.argSlots[i]!)
    ];
    // The ground equality guards decide their unbound readers themselves, as
    // ground_equal (0x45) does ([_groundEqualityGuard]): a clash, or an unbound
    // writer, decides them whatever readers stand beside it.  So do the
    // arithmetic comparisons, which evaluate both operands before they wait on
    // one: `X? > 1 / 0` fails, its right operand having no value whatever X?
    // becomes.  So does @<, which fails on an argument that is no constant
    // whatever readers stand beside it: f(a) @< X? has no instance that
    // succeeds.
    if (args.any((arg) => arg is VarRef && arg.isReader) &&
        !_decidesItsReaders.contains(predicateName)) {
      final readers = <HeapCell>{};
      for (final arg in args) {
        if (arg is VarRef && arg.isReader) readers.add(arg.addr);
      }
      return _guardUndecided(cx, readers);
    }
    return _guardStep(_evaluateGuard(predicateName, args, cx));
  }
}
