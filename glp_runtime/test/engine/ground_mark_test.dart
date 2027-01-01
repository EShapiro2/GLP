/// The ground mark (IGLP appendix-implementation-notes.tex, "Ground mark", IGLP
/// 9c605b3): "when a ground test finds a list cell or a compound term ground,
/// the engine marks the term, and a later ground test of it succeeds at once.
/// The mark changes the result of no construct".
///
/// Each test counts the structures every ground test examined
/// ([groundTestObserver]): a ground test of a marked term examines one.
///
/// 1. A ground guard on a list of 10,000 elements, run three times, succeeds
///    each time; the first examines the 10,000 list cells and marks them, and
///    each later test examines one.
/// 2. A term not yet ground is not marked: a ground guard on [1, 2 | Xs?]
///    waits, examining two cells, and once Xs is assigned [3] the later test
///    examines the first cell and the one Xs is assigned, finds the list
///    ground, marks the two cells that have no mark, and succeeds.
/// 3. A structure found ground through a binding the clause tried makes
///    tentatively (σ̂) is not marked: the clause fails, its binding is
///    abandoned, and the next clause's ground guard on the same structure
///    waits on its unassigned variable.
/// 4. A ground term in which a variable occurs twice is marked, and so is
///    what holds it: a second ground test of a list of 1,000 elements
///    pr(X?, X?), and of one such element, examines one structure (audit
///    issue 339).
/// 5. A ground test that waits does not repeat its work (audit issue 339, item
///    5): a list of N elements written one at a time, and tested by a waiting
///    goal, has its cells examined three times each at most in all, at N = 50
///    and 200, and each cell is marked at the end, so a test of each of its
///    tails examines one structure.
/// 6. A term with two open places, filled in either order, is tested ground
///    once both are filled.
/// 7. A ground test that meets an unassigned writer fails and keeps nothing,
///    and one that waits keeps nothing it found through a binding a clause
///    tried and abandoned.
/// 8. A goal that waits until a list that grows is ground is not searched
///    whole for the readers it waits on ([goalSearchObserver]): each search
///    examines two structures at most, whatever the length of the list (IVMAT
///    T3, 2026-12-30 05:09 UTC).
/// 9. A goal that a ground test left waiting on a term, and another goal that
///    compares the term, both wait on the reader deep in it, and both go on
///    when it is assigned.
library;

import 'dart:io';

import 'package:glp_runtime/bytecode/runner.dart'
    show CallEnv, goalSearchObserver, groundTestObserver;
import 'package:glp_runtime/compiler/compiler.dart';
import 'package:glp_runtime/engine/glp_engine.dart';
import 'package:glp_runtime/engine_v2/code_image.dart';
import 'package:glp_runtime/engine_v2/interp.dart';
import 'package:glp_runtime/runtime/heap_fcp.dart' show HeapCell;
import 'package:glp_runtime/runtime/machine_state.dart';
import 'package:glp_runtime/runtime/runtime.dart';
import 'package:glp_runtime/runtime/scheduler.dart';
import 'package:glp_runtime/runtime/terms.dart';
import 'package:test/test.dart';

const String _source = r'''
procedure gen(Integer?, Stream(Integer), Done).
gen(0, [], done).
gen(N, [N?|Xs?], D?) :- N? > 0 | N1 := N? - 1, gen(N1?, Xs, D).

procedure g_ground(Stream(Integer)?, Integer).
g_ground(Xs, 1) :- ground(Xs?) | true.

exported procedure thrice(Integer?, Integer, Integer, Integer).
thrice(N, R1?, R2?, R3?) :- gen(N?, Xs, D), thrice_done(D?, Xs?, R1, R2, R3).
procedure thrice_done(Done?, Stream(Integer)?, Integer, Integer, Integer).
thrice_done(done, Xs, R1?, R2?, R3?) :- g3(Xs?, R1, R2, R3).
procedure g3(Stream(Integer)?, Integer, Integer, Integer).
g3(Xs, 1, R2?, R3?) :- ground(Xs?) | g_ground(Xs?, R2), g_ground(Xs?, R3).

procedure delay(Integer?, Stream(Integer)).
delay(0, [3]).
delay(N, Xs?) :- N? > 0 | N1 := N? - 1, delay(N1?, Xs).

exported procedure later(Integer).
later(R?) :- g_ground([1, 2 | Xs?], R), delay(5, Xs).

Box ::= f(Integer).

procedure q(Box?, Integer, Constant).
q(T, 5, yes) :- ground(T?), 1 > 2 | true.
q(T, W?, no) :- ground(T?) | five(W).

procedure five(Integer).
five(5).

exported procedure tq(Constant).
tq(R?) :- q(f(W?), W, R).

procedure q2(Box?, Integer, Integer?, Constant).
q2(T, 5, _, yes) :- ground(T?), 1 > 2 | true.
q2(T, W?, N, no) :- ground(N?) | five(W), box(T?).

exported procedure wait_grow(Integer?, Integer).
wait_grow(N, R?) :- grow(N?, Xs), g_ground(Xs?, R).
procedure grow(Integer?, Stream(Integer)).
grow(0, []).
grow(N, [N?|Xs?]) :- N? > 0 | N1 := N? - 1, grow(N1?, Xs).

procedure box(Box?).
box(T) :- ground(T?) | true.

exported procedure tq2(Constant).
tq2(R?) :- q2(f(W?), W, 1, R).
''';

GlpEngine _engine() {
  final e =
      GlpEngine(rootSelfGlpPath: File('../programs/self.glp').absolute.path);
  expect(e.loadSource(_source, filename: 'ground_mark.glp'), isTrue);
  e.maxCycles = 10000000;
  return e;
}

/// Runs [goal], returning its result and the structures each ground test
/// examined, in order.
Future<(ExecutionResult, List<int>)> _run(String goal) async {
  final e = _engine();
  final counts = <int>[];
  groundTestObserver = counts.add;
  try {
    return (await e.runGoal(goal), counts);
  } finally {
    groundTestObserver = null;
  }
}

void main() {
  test('a ground guard on a long list, run three times: one result, and a '
      'later test examines one structure', () async {
    final (r, counts) = await _run('thrice(10000, R1, R2, R3)');
    expect(r.error, isNull);
    expect(r.status, ExecutionStatus.succeeded);
    for (final v in ['R1', 'R2', 'R3']) {
      expect('${r.bindings[v]}', 'Const(1)', reason: v);
    }
    expect(counts, [10000, 1, 1]);
  });

  test('a term not yet ground is not marked, and is tested again once its '
      'variables are assigned', () async {
    final (r, counts) = await _run('later(R)');
    expect(r.error, isNull);
    expect(r.status, ExecutionStatus.succeeded);
    expect('${r.bindings['R']}', 'Const(1)');
    expect(counts, [2, 4]);
  });

  test('a structure ground through a tentative binding is not marked',
      () async {
    final (r, counts) = await _run('tq(R)');
    expect(r.status, ExecutionStatus.suspended);
    expect(counts, [1, 1]);
  });

  test('a ground term in which a variable occurs twice is marked, and so is '
      'the list that holds it', () {
    // Two ground tests of one list of [n] elements pr(X?, X?), X bound to 1,
    // made on the heap: the compiler gives each occurrence of a variable in a
    // body a variable of its own.
    for (final n in [1, 1000]) {
      final rt = GlpRuntime();
      final image = codeImageFromProgram(
          GlpCompiler().compile('g(T) :- ground(T?) | true.\n'));
      final sched = Scheduler(rt: rt, runner: ByteRunner(image));
      VarRef bound(Term value) {
        final (writer, reader) = rt.heap.allocateVariable();
        rt.heap.bindWriter(writer, value);
        return VarRef(reader);
      }

      Term list = ConstTerm(nil);
      for (var i = 0; i < n; i++) {
        final x = bound(ConstTerm(1));
        list = StructTerm('.', [
          StructTerm('pr', [x, VarRef(x.addr)]),
          list,
        ]);
      }
      final term = bound(list);
      final counts = <int>[];
      groundTestObserver = counts.add;
      try {
        for (var i = 0; i < 2; i++) {
          final id = rt.nextGoalId++;
          rt.setGoalEnv(id, CallEnv(args: {0: term}));
          rt.gq.enqueue(GoalRef(id, image.entryOffsetOf('g/1')!));
        }
        expect(sched.drainWithStatus().status, ExecutionStatus.succeeded);
      } finally {
        groundTestObserver = null;
      }
      expect(counts, [2 * n, 1], reason: 'the list cells and their elements');
    }
  });

  // A ground test of [term] made on [rt] by a goal g/1, which waits where the
  // term is not yet ground.
  (GlpRuntime, void Function(Term), Scheduler) tester() {
    final rt = GlpRuntime();
    final image = codeImageFromProgram(
        GlpCompiler().compile('g(T) :- ground(T?) | true.\n'));
    final sched = Scheduler(rt: rt, runner: ByteRunner(image));
    void test(Term term) {
      final id = rt.nextGoalId++;
      var arg = term;
      if (arg is! VarRef) {
        final (writer, reader) = rt.heap.allocateVariable();
        rt.heap.bindWriter(writer, term);
        arg = VarRef(reader);
      }
      rt.setGoalEnv(id, CallEnv(args: {0: arg}));
      rt.gq.enqueue(GoalRef(id, image.entryOffsetOf('g/1')!));
    }

    return (rt, test, sched);
  }

  // Runs [body] with the structures each ground test examined added to the
  // list it is given.
  void counting(void Function(List<int>) body) {
    final counts = <int>[];
    groundTestObserver = counts.add;
    try {
      body(counts);
    } finally {
      groundTestObserver = null;
    }
  }

  test('a list written one element at a time and tested by a waiting goal is '
      'not walked again at each element, and each of its cells is marked', () {
    for (final n in [50, 200]) {
      final (rt, test, sched) = tester();
      final cells = <StructTerm>[];
      var (tail, reader) = rt.heap.allocateVariable();
      final list = VarRef(reader);
      counting((counts) {
        test(list);
        expect(sched.drainWithStatus().status, ExecutionStatus.suspended);
        for (var i = 0; i <= n; i++) {
          final (next, nextReader) = rt.heap.allocateVariable();
          final cell = StructTerm('.', [ConstTerm(i), VarRef(nextReader)]);
          final woken =
              rt.heap.bindWriter(tail, i < n ? cell : ConstTerm(nil));
          if (i < n) cells.add(cell);
          expect(woken, hasLength(1), reason: 'the goal waits on the tail');
          woken.forEach(rt.enqueueReactivatedGoal);
          tail = next;
          final status = sched.drainWithStatus().status;
          expect(status,
              i < n ? ExecutionStatus.suspended : ExecutionStatus.succeeded);
        }
        expect(counts.fold<int>(0, (a, b) => a + b), lessThanOrEqualTo(3 * n + 1));
        counts.clear();
        for (final cell in cells) {
          test(cell);
        }
        expect(sched.drainWithStatus().status, ExecutionStatus.succeeded);
        expect(counts, List.filled(n, 1));
      });
    }
  });

  test('a term with two open places, filled in either order', () {
    for (final order in [
      [0, 1],
      [1, 0]
    ]) {
      final (rt, test, sched) = tester();
      final vars = [rt.heap.allocateVariable(), rt.heap.allocateVariable()];
      test(StructTerm('pr', [
        for (final v in vars) StructTerm('f', [VarRef(v.$2)])
      ]));
      expect(sched.drainWithStatus().status, ExecutionStatus.suspended);
      final inner = rt.heap.allocateVariable();
      void assign(HeapVar v, Term t, ExecutionStatus then) {
        rt.heap.bindWriter(v.$1, t).forEach(rt.enqueueReactivatedGoal);
        expect(sched.drainWithStatus().status, then, reason: '$order');
      }

      assign(vars[order[0]], StructTerm('h', [VarRef(inner.$2)]),
          ExecutionStatus.suspended);
      assign(vars[order[1]], ConstTerm(1), ExecutionStatus.suspended);
      assign(inner, ConstTerm(2), ExecutionStatus.succeeded);
    }
  });

  test('a ground test that meets an unassigned writer fails and keeps nothing; '
      'once the writer is assigned the term is walked from its start', () {
    final (rt, test, sched) = tester();
    final (writer, _) = rt.heap.allocateVariable();
    final (open, openReader) = rt.heap.allocateVariable();
    final term = StructTerm('pr', [VarRef(openReader), VarRef(writer)]);
    test(term);
    expect(sched.drainWithStatus().status, ExecutionStatus.failed);
    expect(term.groundWait, isNull);
    rt.heap.bindWriter(writer, ConstTerm(1));
    rt.heap.bindWriter(open, ConstTerm(2));
    test(term);
    expect(sched.drainWithStatus().status, isNot(ExecutionStatus.suspended));
    expect(term.groundMark, isTrue);
  });

  test('a ground test keeps nothing it found through a tentative binding',
      () async {
    // The first clause's head assigns W tentatively, its ground test succeeds
    // and it fails; the second's test waits, and the goal is then reduced once
    // W is assigned.
    final (r, _) = await _run('tq2(R)');
    expect(r.error, isNull);
    expect(r.status, ExecutionStatus.succeeded);
    expect('${r.bindings['R']}', 'Const(no)');
  });

  test('a goal that waits until a list that grows is ground is not searched '
      'whole at each new element', () async {
    for (final n in [50, 2000]) {
      final searches = <int>[];
      goalSearchObserver = searches.add;
      try {
        final (r, counts) = await _run('wait_grow($n, R)');
        expect(r.error, isNull);
        expect(r.status, ExecutionStatus.succeeded);
        expect('${r.bindings['R']}', 'Const(1)');
        expect(counts.length, greaterThan(n ~/ 2),
            reason: 'the goal is tried as the list grows');
        expect(searches, everyElement(lessThanOrEqualTo(2)));
      } finally {
        goalSearchObserver = null;
      }
    }
  });

  test('two goals wait on a reader deep in one term, one by a ground test and '
      'one by a comparison', () {
    final rt = GlpRuntime();
    final image = codeImageFromProgram(GlpCompiler().compile(
        'g(T) :- ground(T?) | true.\n'
        'e(T, U) :- T? =?= U? | true.\n'));
    final sched = Scheduler(rt: rt, runner: ByteRunner(image));
    VarRef bound(Term value) {
      final (writer, reader) = rt.heap.allocateVariable();
      rt.heap.bindWriter(writer, value);
      return VarRef(reader);
    }

    void goal(String name, List<Term> args) {
      final id = rt.nextGoalId++;
      rt.setGoalEnv(id, CallEnv(args: {
        for (var i = 0; i < args.length; i++) i: args[i],
      }));
      rt.gq.enqueue(GoalRef(id, image.entryOffsetOf(name)!));
    }

    Term list(Term tail) {
      for (var i = 0; i < 100; i++) {
        tail = StructTerm('.', [ConstTerm(i), tail]);
      }
      return tail;
    }

    final (open, openReader) = rt.heap.allocateVariable();
    final term = list(VarRef(openReader));
    final arg = bound(term);
    goal('g/1', [arg]);
    expect(sched.drainWithStatus().status, ExecutionStatus.suspended);
    expect((term as StructTerm).groundWait!.readers, [openReader]);
    // The comparison finds the reader through what the ground test kept.
    goal('e/2', [VarRef(arg.addr), bound(list(ConstTerm(nil)))]);
    expect(sched.drainWithStatus().status, ExecutionStatus.suspended);
    final woken = rt.heap.bindWriter(open, ConstTerm(nil));
    expect(woken, hasLength(2));
    woken.forEach(rt.enqueueReactivatedGoal);
    expect(sched.drainWithStatus().status, ExecutionStatus.succeeded);
  });
}

/// A variable, its writer's cell and its reader's.
typedef HeapVar = (HeapCell, HeapCell);
