// glp_runtime/test/compiler/srsw_head_writer_test.dart
//
// A writer occurring more than once in a clause, in the head or in the body,
// is refused, whatever the guards; and the programs that compare two arguments
// by =?=, which a repeated head writer stood for, run as the guard says.
//
// Spec: GLP-Spec sections/glp.tex, Definition "SRSW of a Guarded Clause": a
// guard whose success implies that X? is bound to a ground term lets the
// reader X? occur more than once.  "Every variable occurs in it at most once"
// (Definition "Single-Occurrence (SO) Invariant") holds of the writer X.
//
// The guard licensed a repeated writer from 2026-10-12 (831f315) to the
// revision of 2026-12-30: with p(X, r(X)) :- number(X?) | true, p a procedure
// of (Number?, Rn), a well-typed program gave a real at an Integer (GLP #24
// and Lean T4, 2026-12-30).

import 'dart:io';

import 'package:test/test.dart';
import 'package:glp_runtime/bytecode/runner.dart'
    show BytecodeProgram, CallEnv;
import 'package:glp_runtime/compiler/compiler.dart';
import 'package:glp_runtime/engine/glp_engine.dart';
import 'package:glp_runtime/engine_v2/interp.dart'
    show ByteRunner, codeImageFromProgram;
import 'package:glp_runtime/runtime/machine_state.dart' show GoalRef;
import 'package:glp_runtime/runtime/runtime.dart' show GlpRuntime;
import 'package:glp_runtime/runtime/scheduler.dart'
    show ExecutionStatus, Scheduler;
import 'package:glp_runtime/runtime/terms.dart' as rt;

/// The compiler's diagnostic for [source], or '' if it compiles.
String _compileError(String source) {
  try {
    GlpCompiler().compile(source);
  } catch (e) {
    return e.toString();
  }
  return '';
}

/// An engine over the root self.glp with [source] loaded as [filename].
GlpEngine _engineWith(String source, String filename) {
  final engine =
      GlpEngine(rootSelfGlpPath: File('../programs/self.glp').absolute.path);
  expect(engine.loadSource(source, filename: filename), isTrue);
  return engine;
}

/// [term], dereferenced, printed.
String _show(GlpEngine engine, rt.Term? term) => _shown(engine.runtime, term);

/// [term], dereferenced on [runtime]'s heap, printed; an unbound variable as
/// `_`.
String _shown(GlpRuntime runtime, rt.Term? term) {
  final heap = runtime.heap;
  final t = term == null ? null : heap.dereference(term);
  if (t is rt.ConstTerm) return '${t.value}';
  if (t is rt.StructTerm) {
    return '${t.functor}(${t.args.map((a) => _shown(runtime, a)).join(', ')})';
  }
  if (t is rt.VarRef) return '_';
  return '$t';
}

/// Post [proc] of [program] with the arguments [argsOf] makes to a scheduler
/// over the byte runner, run it, and give its status and the arguments as
/// they stand after the run.  A goal writer at a consumed argument is
/// ill-moded (TGLP well-typing.tex: a writer is consistent only at a produced
/// position), so the REPL's goal check refuses such a goal, and it is posted
/// here directly, as goal_writer_head_writer_test.dart posts its own.
(ExecutionStatus, List<rt.Term>, GlpRuntime) _post(BytecodeProgram program,
    String proc, List<rt.Term> Function(GlpRuntime runtime) argsOf) {
  final runtime = GlpRuntime();
  final image = codeImageFromProgram(program);
  final sched = Scheduler(rt: runtime, runner: ByteRunner(image));
  final args = argsOf(runtime);
  final id = runtime.nextGoalId++;
  runtime.setGoalEnv(
    id,
    CallEnv(args: {for (var i = 0; i < args.length; i++) i: args[i]}),
  );
  runtime.gq.enqueue(GoalRef(id, image.entryOffsetOf(proc)!));
  return (sched.drainWithStatus().status, args, runtime);
}

/// A goal term as the REPL passes one: the reader of a writer bound to it.
rt.Term _term(GlpRuntime runtime, rt.Term t) {
  final (w, r) = runtime.heap.allocateVariable();
  runtime.heap.bindWriter(w, t);
  return rt.VarRef(r);
}

/// The writer of a fresh unbound variable.
rt.Term _writer(GlpRuntime runtime) =>
    rt.VarRef(runtime.heap.allocateVariable().$1);

rt.Term _c(Object v) => rt.ConstTerm(v);
rt.Term _s(String f, List<rt.Term> args) => rt.StructTerm(f, args);

void main() {
  group('a writer twice in the head is refused under a groundness-implying '
      'guard', () {
    final refused = [
      'h1(same(To), To) :- ground(To?) | true.\n',
      'two(R, R) :- ground(R?) | true.\n',
      // Twice nested.
      'p(f(X), g(X)) :- integer(X?) | true.\n',
      // In a list, under an arithmetic comparison.
      'p([X, X]) :- X? > 0 | true.\n',
      'p(X, X, Y) :- X? =?= Y? | true.\n',
      // Three times.
      'p(X, f(X), [X]) :- ground(X?) | true.\n',
      // The reader first.
      'rfirst(R?, R, R) :- ground(R?) | true.\n',
    ];
    for (final clause in refused) {
      test(clause.trim(), () {
        final e = _compileError(clause);
        expect(e, contains('SRSW violation'), reason: e);
        expect(e, contains('times in the head of the clause'), reason: e);
        expect(e, contains('a writer occurs at most once'), reason: e);
      });
    }
  });

  group('a writer twice in the head is refused without such a guard', () {
    final refused = {
      // The case of b4cd4191 without its guard.
      'h1(same(To), To) :- true.\n':
          'Writer variable "To" occurs 2 times in the head of the clause '
              'h1(same(To), To); a writer occurs at most once',
      'h1(same(To), To).\n':
          'Writer variable "To" occurs 2 times in the head of the clause '
              'h1(same(To), To); a writer occurs at most once',
      // GLP's test, without the guard.
      'two(R, R) :- true.\n':
          'Writer variable "R" occurs 2 times in the head of the clause '
              'two(R, R); a writer occurs at most once',
      // Under known/1, "Ground: no".
      'two(R, R) :- known(R?) | true.\n':
          'Writer variable "R" occurs 2 times in the head of the clause '
              'two(R, R); a writer occurs at most once',
      // Under =?\=, "Ground: no".
      'p(X, X, Y) :- X? =?\\= Y? | true.\n':
          'Writer variable "X" occurs 2 times in the head',
      'p(X, X).\n':
          'Writer variable "X" occurs 2 times in the head of the clause p(X, X)',
      'p(X, f(X), [X]).\n': 'Writer variable "X" occurs 3 times in the head',
    };

    for (final MapEntry(key: clause, value: diagnostic) in refused.entries) {
      test(clause.trim(), () {
        final e = _compileError(clause);
        expect(e, contains('SRSW violation'), reason: e);
        expect(e, contains(diagnostic), reason: e);
      });
    }

    test('the diagnostic names the procedure and the line', () {
      final e = _compileError('q(a).\n\nh1(same(To), To) :- true.\n');
      expect(e, contains('h1/2: Line 3: Writer variable "To"'), reason: e);
    });

    test('the engine refuses to load the case of b4cd4191 without its guard',
        () {
      final engine =
          GlpEngine(rootSelfGlpPath: File('../programs/self.glp').absolute.path);
      const source = '''
Same ::= same(Integer).
procedure h1(Same?, Integer?).
h1(same(To), To) :- true.
''';
      Object? error;
      bool? loaded;
      try {
        loaded = engine.loadSource(source, filename: 'h1.glp');
      } catch (e) {
        error = e;
      }
      expect(loaded, isNot(isTrue));
      expect('$error', contains('occurs 2 times in the head'), reason: '$error');
    });
  });

  group('a writer in the head and again in the body is refused', () {
    final refused = [
      // Under a groundness-implying guard.
      'p(X, Y?) :- integer(X?) | Y = s(X).\n',
      'p(X, Y?) :- ground(X?) | q(X, Y).\nq(A?, b) :- A = c.\n',
      'p(X, Z, Y?) :- X? =?= Z? | Y = s(X).\n',
      'p(X, Y?) :- X? > 0 | Y = s(X).\n',
      // Twice in the body.
      'p(X, Y?, Z?) :- ground(X?) | Y = s(X), Z = s(X).\n',
      'p(X?) :- ground(X?) | X = a, X = b.\n',
      // Without such a guard.
      'p(X, Y?) :- Y = s(X).\n',
      'p(X, Y?, Z?) :- Y = s(X), Z = s(X).\n',
      'p(X, Y?) :- known(X?) | Y = s(X).\n',
      // In the head and again as a guard's argument, which is a reader's
      // place: "Guard arguments are readers paired to head writers" (glp.tex,
      // Definition "Guarded Clause").
      'p(X, Y?) :- ground(X) | Y = s(X?).\n',
    ];
    for (final clause in refused) {
      test(clause.trim().replaceAll('\n', ' '), () {
        final e = _compileError(clause);
        expect(e, contains('SRSW violation'), reason: e);
        expect(e, contains('Writer variable "X" occurs '), reason: e);
        expect(e, contains('a writer occurs at most once'), reason: e);
      });
    }

    test('by the general count, not the head\'s', () {
      final e = _compileError('p(X) :- q(X).\n');
      expect(e, contains('a writer occurs at most once'), reason: e);
      expect(e, isNot(contains('in the head')), reason: e);
    });
  });

  group('what the rule leaves as it was', () {
    test('a reader twice under a groundness-implying guard, its writer once',
        () {
      expect(_compileError('p(X, Y?) :- integer(X?) | Y = s(X?, X?).\n'),
          isEmpty);
    });

    test('a writer and its reader in the head', () {
      expect(_compileError('p(X, X?).\n'), isEmpty);
    });

    test('anonymous variables, each a writer of its own', () {
      expect(_compileError('p(_, _, f(_)).\n'), isEmpty);
    });
  });

  // Two arguments that have to be one ground term are compared by =?=
  // (GLP-Spec appendix-guards.tex): it succeeds if they are ground and equal,
  // fails if they are ground and differ, and else the goal suspends.
  group('two arguments compared by =?= '
      'run as the guard says', () {
    late GlpEngine two;
    setUpAll(() {
      two = _engineWith('''
procedure two(Term?, Term?).
two(R, S) :- R? =?= S? | true.
''', 'two.glp');
    });

    final outcomes = {
      'two(3, 3)': ExecutionStatus.succeeded,
      'two(3, 4)': ExecutionStatus.failed,
      'two(f(1), f(1))': ExecutionStatus.succeeded,
      'two(f(1), f(2))': ExecutionStatus.failed,
      'two(f(1, 2), f(1, 3))': ExecutionStatus.failed,
      'two([1, 2], [1, 2])': ExecutionStatus.succeeded,
      'two([1, 2], [1, 3])': ExecutionStatus.failed,
      'two(3, f(3))': ExecutionStatus.failed,
      // An unbound reader: the goal suspends.
      'two(X?, 3)': ExecutionStatus.suspended,
      'two(3, X?)': ExecutionStatus.suspended,
      'two(f(Z?), f(1))': ExecutionStatus.suspended,
      // And resumes when the reader is assigned.
      'two(X?, 3), X = 3': ExecutionStatus.succeeded,
      'two(X?, 3), X = 4': ExecutionStatus.failed,
      'two(3, X?), X = 3': ExecutionStatus.succeeded,
      'two(3, X?), X = 4': ExecutionStatus.failed,
      'two(f(Z?), f(1)), Z = 1': ExecutionStatus.succeeded,
      'two(f(Z?), f(1)), Z = 2': ExecutionStatus.failed,
      'two(X?, Y?), X = a, Y = a': ExecutionStatus.succeeded,
      'two(X?, Y?), X = a, Y = b': ExecutionStatus.failed,
    };
    for (final MapEntry(key: goal, value: status) in outcomes.entries) {
      test('$goal ${status.name}', () async {
        final r = await two.runGoal(goal);
        expect(r.status, status, reason: '${r.error}');
      });
    }

    test('the case of b4cd4191: h1(same(4), 3) fails, h1(same(3), 3) succeeds',
        () async {
      final h1 = _engineWith('''
Same ::= same(Integer).
procedure h1(Same?, Integer?).
h1(same(To), T1) :- To? =?= T1? | true.
''', 'h1.glp');
      expect((await h1.runGoal('h1(same(4), 3)')).status,
          ExecutionStatus.failed);
      expect((await h1.runGoal('h1(same(3), 3)')).status,
          ExecutionStatus.succeeded);
      expect((await h1.runGoal('h1(same(X?), 3), X = 4')).status,
          ExecutionStatus.failed);
      expect((await h1.runGoal('h1(same(X?), 3), X = 3')).status,
          ExecutionStatus.succeeded);
    });

    test('nested twice, and in a list', () async {
      final e = _engineWith('''
F ::= f(Integer).
G ::= g(Integer).
Two ::= [Integer|One].
One ::= [Integer|None].
None ::= [].
procedure p(F?, G?).
p(f(X), g(Y)) :- X? =?= Y? | true.
procedure q(Two?).
q([X, Y]) :- X? =?= Y?, X? > 0 | true.
''', 'nested.glp');
      expect((await e.runGoal('p(f(1), g(1))')).status,
          ExecutionStatus.succeeded);
      expect(
          (await e.runGoal('p(f(1), g(2))')).status, ExecutionStatus.failed);
      expect((await e.runGoal('q([3, 3])')).status, ExecutionStatus.succeeded);
      expect((await e.runGoal('q([3, 4])')).status, ExecutionStatus.failed);
    });
  });

  // Under a groundness-implying guard each body occurrence of the reader is the
  // term the head gave its writer.
  group('a reader twice in the body runs, given the head\'s term', () {
    late GlpEngine e;
    setUpAll(() {
      e = _engineWith('''
Asked ::= s(Term).
procedure dups(Term?, Asked, Asked).
dups(X, Y?, Z?) :- ground(X?) | Y = s(X?), Z = s(X?).
''', 'dup.glp');
    });

    final program = GlpCompiler().compile('''
dupt(X, Y?, Z?) :- ground(X?) | eq(Y, X?), eq(Z, X?).
eq(A?, A).
later(Y?, Z?) :- dupt(X?, Y, Z), eq(X, 7).
''');

    test('in a structure', () async {
      final r = await e.runGoal('dups(f(1, [a]), Y, Z)');
      expect(r.succeeded, isTrue, reason: '${r.error}');
      expect(_show(e, r.bindings['Y']), 's(f(1, .(a, [])))');
      expect(_show(e, r.bindings['Z']), 's(f(1, .(a, [])))');
    });

    test('at a goal\'s argument', () async {
      final (status, args, runtime) = _post(
          program,
          'dupt/3',
          (r) => [
                _term(r, _s('g', [_c('h')])),
                _writer(r),
                _writer(r)
              ]);
      expect(status, ExecutionStatus.succeeded);
      expect(_shown(runtime, args[1]), 'g(h)');
      expect(_shown(runtime, args[2]), 'g(h)');
    });

    test('after the goal\'s reader is assigned', () async {
      final (status, args, runtime) =
          _post(program, 'later/2', (r) => [_writer(r), _writer(r)]);
      expect(status, ExecutionStatus.succeeded);
      expect(_shown(runtime, args[0]), '7');
      expect(_shown(runtime, args[1]), '7');
    });
  });

  // "Writer X1 / Writer X2: fail" (GLP-Spec appendix-term-matching.tex,
  // Definition "Term Matching").
  test('a head writer fails a goal writer, under a groundness-implying guard',
      () {
    final program =
        GlpCompiler().compile('once(R) :- ground(R?) | true.\n');
    expect(_post(program, 'once/1', (r) => [_writer(r)]).$1,
        ExecutionStatus.failed);
  });
}
