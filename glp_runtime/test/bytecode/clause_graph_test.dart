/// The clause a goal is reduced with is chosen by its procedure's graph of
/// tests ([ClauseGraph]), made from the procedure's instructions.  IGLP's
/// Implementation Notes, "Clause try", define the choice: the first clause
/// whose head matches with an empty suspension set and whose guards hold; and
/// where there is none the goal suspends on the readers of the clauses that
/// suspended, or fails where there are none.
///
/// These tests hold the graph to what trying each clause in turn by its
/// instructions gives ([ByteRunner.clauseGraphs] false): for goals of every
/// form, well moded and not, one run of the goal ends alike, spawns the same
/// goals, assigns the goal's writers the same terms, and suspends on the same
/// readers in the same order.
library;

import 'dart:io';
import 'dart:math';

import 'package:glp_runtime/bytecode/runner.dart';
import 'package:glp_runtime/engine/glp_engine.dart';
import 'package:glp_runtime/engine_v2/interp.dart';
import 'package:glp_runtime/runtime/heap_fcp.dart';
import 'package:glp_runtime/runtime/runtime.dart';
import 'package:glp_runtime/runtime/scheduler.dart';
import 'package:glp_runtime/runtime/terms.dart';
import 'package:test/test.dart';

final _root = File('../programs/self.glp').absolute.path;

const String _source = r'''
T ::= Constant ; f(T) ; g(T, T) ; [] ; [T|T].

F ::= f(T) ; g(T, T).

procedure part(Stream(T)?, T?, Stream(T), Stream(T)).
part([X|Xs], A, Smaller?, [X?|Larger?]) :-
  A? < X? | part(Xs?, A?, Smaller, Larger).
part([X|Xs], A, [X?|Smaller?], Larger?) :-
  A? >= X? | part(Xs?, A?, Smaller, Larger).
part([], _, [], []).

procedure dispatch(T?, T?, T).
dispatch(1, _, one).
dispatch(2.5, _, two).
dispatch(a, b, ab).
dispatch(a, c, ac).
dispatch(f(1), _, f1).
dispatch(f(f(X)), _, X?).
dispatch(g(X, f(Y)), Z, g(Y?, g(Z?, X?))).
dispatch(g([], X), _, X?).
dispatch([], [], nil).
dispatch([a, X|_], _, [X?]).
dispatch(_, d, any).

procedure types(T?, T).
types(X, integer) :- integer(X?) | true.
types(X, real) :- real(X?) | true.
types(X, string) :- string(X?) | true.
types(X, list) :- list(X?) | true.
types(X, compound) :- compound(X?) | true.

procedure rest(T?, T?, T).
rest(a, X, X?) :- known(X?) | true.
rest(f(X), Y, g(X?, Y?)) :- ground(X?), no_readers(Y?) | true.
rest(X, _, waits) :- number(X?), X? > 5 | true.
rest(_, _, other) :- otherwise | true.

procedure equal(T?, T?, T).
equal(X, Y, same) :- X? =?= Y? | true.
equal(f(X), Y, inner) :- X? =?= Y? | true.
equal(X, _, one) :- X? =?= f(1) | true.
equal(X, Y, not) :- X? =?\= Y? | true.

procedure sums(T?, T?, T).
sums(X, Y, big) :- X? + Y? * 2 > 10 | true.
sums(X, Y, quotient) :- Y? // X? =:= 2 | true.
sums(X, Y, root) :- sqrt(X?) >= Y? | true.
sums(X, Y, order) :- X? @< Y? | true.
sums(X, X1, differ) :- X? =\= X1? | true.

procedure under(F?, T?, T).
under(f(X), Y, f(X?)) :- X? > 5, Y? < 3 | true.
under(g(X, Y), f(Z), g(Y?, X?)) :- X? =?= Z?, ground(Y?) | true.
under(g(_, X), f(Y), low) :- X? + Y? < 3 | true.
under(f(X), f(Y), equal) :- X? =:= Y? | true.

% A reader and its writer both of the head, in either order.
procedure through(T, T?, T?, T).
through(X?, X, 1, f(X?)) :- ground(X?) | true.
through(f(X?), f(X), 2, X?) :- ground(X?) | true.
through(X?, g(X, Y), 3, Y?).
through(g(X?, Y?), g(Y, X), _, done).

% Clauses their own instructions decide, among clauses the graph does.
procedure mixed(T?, T?, T).
mixed(a, X, first) :- X? > 5 | true.
mixed(R, R, twice) :- ground(R?) | true.
mixed(f(X), _, slow) :- X? > 1, wait(0) | true.
mixed(f(X), Y, last) :- X? < Y? | true.
mixed(_, _, other) :- otherwise | true.
''';

/// A term of the goal, made alike in every runtime: [depth] deep at most.
class _Goals {
  final Random random;
  final HeapFCP heap;
  _Goals(int seed, this.heap) : random = Random(seed);

  static final List<Object> _constants = [
    1, 2, 2, 3, 7, 8, 9, 2.5, 1.0, 'a', 'a', 'b', 'c', 'd', 'x', nil, nil, //
  ];

  /// The writers left unbound whose readers the goal has.
  final List<HeapCell> open = [];

  Term term(int depth, {bool writer = false}) {
    if (writer) {
      final n = random.nextInt(10);
      if (n < 7) return VarRef(heap.allocateVariable().$1);
      if (n < 9) return term(depth);
      // A writer already bound.
      final (w, _) = heap.allocateVariable();
      heap.bindVariableConst(w, _constants[random.nextInt(_constants.length)]);
      return VarRef(w);
    }
    final n = random.nextInt(20);
    if (n < 3) {
      final (w, r) = heap.allocateVariable();
      open.add(w);
      return VarRef(r);
    }
    if (n < 4 && open.isNotEmpty) {
      return VarRef(heap.pairedReaderAddr(open[random.nextInt(open.length)]));
    }
    if (n < 5) return VarRef(heap.allocateVariable().$1);
    if (n < 11 || depth == 0) {
      return _held(
          ConstTerm(_constants[random.nextInt(_constants.length)]));
    }
    final functor = ['f', 'f', 'g', '.', '.', 'g', 'h'][random.nextInt(7)];
    final arity = functor == 'f' || functor == 'h' ? 1 : 2;
    return _held(StructTerm(
        functor, [for (var i = 0; i < arity; i++) term(depth - 1)]));
  }

  /// [t] itself, or a reader or two before it, or its value cell.
  Term _held(Term t) {
    final n = random.nextInt(6);
    if (n < 3) return t;
    final (w, r) = heap.allocateVariable();
    if (t is ConstTerm) {
      heap.bindVariableConst(w, t.value);
    } else {
      t as StructTerm;
      heap.bindVariableStruct(w, t.functor, t.args);
    }
    if (n < 5) return VarRef(r);
    final (w1, r1) = heap.allocateVariable();
    heap.bindWriterToReader(w1, r);
    return VarRef(r1);
  }

  /// An argument of a goal: a variable, as argument registers hold.
  Term argument(bool writer) {
    final t = term(2, writer: writer);
    return t is VarRef ? t : VarRef(heap.storeTermOnHeap(t));
  }
}

/// [t] written out, its variables numbered in the order they are met where
/// they are not the goal's ([mark]).
String _text(HeapFCP heap, Object? t, int mark, Map<int, int> names) {
  if (t is VarRef) {
    final v = heap.derefAddr(t.addr);
    if (v is! VarRef) return _text(heap, v, mark, names);
    final id = v.addr.id;
    final name = id < mark ? '#$id' : '_${names[id] ??= names.length}';
    return identical(v.addr, t.addr) ? name : '$name?';
  }
  if (t is ConstTerm) return '${t.value.runtimeType}:${t.value}';
  if (t is StructTerm) {
    return '${t.functor}(${[for (final a in t.args) _text(heap, a, mark, names)].join(',')})';
  }
  return '$t';
}

/// One run of a goal of [entry]: how it ends, and what it leaves.
String _run(ByteRunner runner, int entry, List<bool> writers, int seed) {
  final rt = GlpRuntime();
  final heap = rt.heap;
  final goals = _Goals(seed, heap);
  final args = [for (final w in writers) goals.argument(w)];
  final given = [for (final a in args) _text(heap, a, 1 << 60, {})];
  final mark = heap.HP;
  final goal = rt.addGoal(CallEnv.ofList(List<Term?>.of(args)), entry);
  final cx = RunnerContext(rt: rt, goal: goal, kappa: entry, env: goal.env);
  String result;
  try {
    result = '${runner.runWithStatus(cx)}, ${cx.reductions}';
  } catch (e) {
    result = 'throws ${e.runtimeType}';
  }
  final names = <int, int>{};
  final after = [for (final a in args) _text(heap, a, mark, names)];
  final waits = <String>[];
  for (var n = goal.suspension?.readers; n != null; n = n.sibling) {
    waits.add('#${n.reader?.id}');
  }
  final spawned = rt.gq.length;
  rt.releaseWait(goal);
  return '${given.join(', ')} => $result: ${after.join(', ')}; '
      'waits $waits; spawned $spawned';
}

void main() {
  final engine = GlpEngine(rootSelfGlpPath: _root);
  setUpAll(() => expect(engine.loadSource(_source), isTrue));
  tearDown(() => ByteRunner.clauseGraphs = true);

  const procedures = {
    'part/4': [false, false, true, true],
    'dispatch/3': [false, false, true],
    'types/2': [false, true],
    'rest/3': [false, false, true],
    'equal/3': [false, false, true],
    'sums/3': [false, false, true],
    'under/3': [false, false, true],
    'through/4': [true, false, false, true],
    'mixed/3': [false, false, true],
  };
  for (final MapEntry(key: name, value: writers) in procedures.entries) {
    test('$name: the graph and the instructions choose alike', () {
      final image = codeImageFromProgram(engine.combinedProgram);
      final entry = image.symbols
          .firstWhere((s) => s.compiled && s.signature == name)
          .codeOffset;
      final runner = ByteRunner(image);
      final ends = <String, int>{};
      for (var seed = 0; seed < 3000; seed++) {
        ByteRunner.clauseGraphs = false;
        final want = _run(runner, entry, writers, seed);
        ByteRunner.clauseGraphs = true;
        final got = _run(runner, entry, writers, seed);
        expect(got, want, reason: '$name, goal $seed');
        final end = RegExp('=> ([^:]*):').firstMatch(want)![1]!;
        ends[end] = (ends[end] ?? 0) + 1;
      }
      printOnFailure('$ends');
      // Goals that reduce and goals that suspend are both among them.
      expect(ends.keys.where((e) => e.endsWith(', 1')), isNotEmpty);
      expect(ends.keys.where((e) => e.contains('suspended')), isNotEmpty);
    });
  }

  test('a goal is run alike to its end', () async {
    for (final (goal, status) in [
      ('part([3, 1, 2, 5], 2, S, L)', ExecutionStatus.succeeded),
      ('part([3, 1|Xs?], 2, S, L)', ExecutionStatus.suspended),
      ('part([3, a], 2, S, L)', ExecutionStatus.failed),
    ]) {
      final results = <String>[];
      for (final graphs in [false, true]) {
        ByteRunner.clauseGraphs = graphs;
        final fresh = GlpEngine(rootSelfGlpPath: _root)..loadSource(_source);
        final r = await fresh.runGoal(goal);
        expect(r.status, status, reason: goal);
        final names = <int, int>{};
        results.add([
          for (final e in r.bindings.entries)
            '${e.key} = ${_text(fresh.runtime.heap, e.value, 0, names)}'
        ].join(', '));
      }
      expect(results[1], results[0], reason: goal);
    }
  });
}
