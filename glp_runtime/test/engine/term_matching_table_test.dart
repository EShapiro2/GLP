/// The engine against the paper: every head of two arguments, and of three over
/// fewer terms, with every goal over small terms, under no guard, ground(X?)
/// and known(X?).  What a goal does --- it reduces, and with which assignments
/// to its writers, it suspends or it fails --- is computed here from GLP-Spec
/// itself: Definition "Term Matching" (appendix-term-matching.tex), the writer
/// mgu of a head whose writer is repeated under a ground guard (glp.tex,
/// Remark "Guards and SRSW"), and the guards ground and known
/// (appendix-guards.tex).  A goal that does not reduce suspends if some readers
/// substitution makes it reduce, and otherwise fails (glp.tex).
///
/// Four faults of the engine until 2026-12-30 are among the cases.  Optimisation
/// Grassroots reported three: p(X?, X?, X) :- ground(X?) on p(W1, W2, a), p(a) on
/// a module, and p(X?, X) :- known(X?) on p(W, R?).  This test found the fourth:
/// p(X, X) :- ground(X?) failed p(f(W), R?), and suspended p(R?, f(W)).
library;

import 'package:glp_runtime/bytecode/runner.dart';
import 'package:glp_runtime/compiler/compiler.dart';
import 'package:glp_runtime/engine_v2/code_image.dart';
import 'package:glp_runtime/engine_v2/interp.dart';
import 'package:glp_runtime/runtime/heap_fcp.dart' show HeapCell;
import 'package:glp_runtime/runtime/machine_state.dart';
import 'package:glp_runtime/runtime/runtime.dart';
import 'package:glp_runtime/runtime/scheduler.dart';
import 'package:glp_runtime/runtime/terms.dart';
import 'package:test/test.dart';

/// A term of a head or of a goal.  A head has `X`, `X?`, `_` and constants, a
/// goal has `W`, a writer, `R`, an unassigned reader, and constants, `m` being
/// a module; `f(T)` is a compound of either.  In a goal each argument has
/// variables of its own, numbered by the argument: W1, R2.  `V`, in one argument,
/// is the reader of the writer of another: with W1 it is R1.
typedef T = String;

bool _isF(T t) => t.startsWith('f(');
T _arg(T t) => t.substring(2, t.length - 1);
bool _isW(T t) => t.startsWith('W');
bool _isR(T t) => t.startsWith('R');

/// The module `m`.
final Term _module = ModuleTerm(Object(), name: 'm');

/// The outcome of the goal [goal] with p([head]) :- [guard] | true, by the
/// paper; null where the writer mgu is cyclic, of which the paper says that an
/// implementation may build a circular term (glp.tex, after Definition cGLP).
String? _paper(List<T> head, String guard, List<T> goal) {
  final assigned = <T, T>{}; // the goal's writers
  final values = <T>[]; // what the occurrences of the writer X meet
  // Whether the head repeats the writer X, and so has a writer mgu with the
  // goal where a goal writer meets X.
  final repeated = RegExp(r'X(?!\?)').allMatches(head.join(',')).length > 1;
  var unknown = false; // whether X occurs under a goal reader
  var suspends = false;
  var fails = false;

  void match(T g, T h) {
    if (h == '_' || h == 'X') {
      if (_isW(g) && !(h == 'X' && repeated)) {
        fails = true;
      } else if (h == 'X') {
        values.add(g);
      }
    } else if (h == 'X?') {
      if (_isW(g)) {
        assigned[g] = h;
      } else {
        fails = true;
      }
    } else if (_isW(g)) {
      assigned[g] = h;
    } else if (_isR(g)) {
      suspends = true;
      if (h.contains('X') && !h.contains('X?')) unknown = true;
    } else if (_isF(g) && _isF(h)) {
      match(_arg(g), _arg(h));
    } else if (g != h) {
      fails = true;
    }
  }

  for (var i = 0; i < head.length; i++) {
    match(goal[i], head[i]);
  }

  // The terms that X meets are made one: [solved] has what each variable of the
  // goal is then, a reader's value being what a readers substitution gives it.
  final solved = <T, T>{};
  final given = <T>[]; // the terms that a readers substitution gives a reader
  T walk(T t) {
    while (solved.containsKey(t)) {
      t = solved[t]!;
    }
    return t;
  }

  void unify(T a, T b) {
    a = walk(a);
    b = walk(b);
    if (a == b) return;
    if (_isW(a)) {
      solved[a] = b;
    } else if (_isW(b)) {
      solved[b] = a;
    } else if (_isR(a) || _isR(b)) {
      suspends = true;
      _isR(a) ? solved[a] = b : solved[b] = a;
      given.add(_isR(a) ? b : a);
    } else if (_isF(a) && _isF(b)) {
      unify(_arg(a), _arg(b));
    } else {
      fails = true;
    }
  }

  for (var i = 1; i < values.length; i++) {
    unify(values[0], values[i]);
  }

  // The value of a term under the writer mgu and its readers counterpart, to
  // which a guard and the goal's writers are taken.
  var depth = 0;
  T resolve(T t) {
    if (depth > 50) return 'cyclic';
    depth++;
    try {
      if (_isF(t)) return 'f(${resolve(_arg(t))})';
      if (t == '_') return 'x';
      if (t == 'X' || t == 'X?') {
        return values.isEmpty ? 'x' : resolve(values[0]);
      }
      final v = walk(t);
      if (v != t) return resolve(v);
      final w = _isR(t) ? t.replaceFirst('R', 'W') : t;
      if (assigned.containsKey(w)) return resolve(assigned[w]!);
      return solved.containsKey(w) ? resolve(w) : t;
    } finally {
      depth--;
    }
  }

  if (guard != 'true' && !unknown) {
    final x = resolve('X');
    if (!fails && x.contains('cyclic')) return null;
    if (x == 'x') {
      fails = true;
    } else if (guard.startsWith('ground')) {
      if (x.contains('x')) fails = true; // the writer of a head's `_`
      // Where a reader is given X, or a part of it, it is given a ground term,
      // and the writers in it are assigned what the term has in their places.
      final w = RegExp(r'W\d').stringMatch(x);
      if (w != null && !given.any((g) => resolve(g).contains(w))) fails = true;
      if (x.contains('R')) suspends = true;
    } else if (_isR(x)) {
      suspends = true;
    }
  }
  if (fails) return 'fails';
  if (suspends || unknown) return 'suspends';
  final outcome = [
    for (final g in goal)
      if (RegExp(r'W\d').stringMatch(g) case final w?)
        () {
          final v = resolve(w);
          return '$w = ${v == w ? '-' : v}';
        }(),
  ].join(', ');
  return outcome.contains('cyclic') ? null : outcome;
}

/// The outcome of [goal] with the program of [image], by the engine.
String _engine(CodeImage image, List<T> goal, {required bool inCells}) {
  final rt = GlpRuntime();
  final heap = rt.heap;
  final names = <HeapCell, String>{};
  final variables = <String, (HeapCell, HeapCell)>{};
  final writers = <String, HeapCell>{};
  Term term(T t) {
    if (_isF(t)) return StructTerm('f', [term(_arg(t))]);
    if (_isW(t) || _isR(t)) {
      final n = t.substring(1);
      final (w, r) = variables[n] ??= heap.allocateVariable();
      names[w] = n;
      if (_isW(t)) writers[t] = w;
      return VarRef(_isW(t) ? w : r);
    }
    return t == 'm' ? _module : ConstTerm(t == '[]' ? nil : t);
  }

  VarRef argument(T t) {
    final x = term(t);
    if (x is VarRef) return x;
    if (inCells) return VarRef(heap.allocateValue(x));
    final (w, r) = heap.allocateVariable();
    heap.bindWriter(w, x);
    return VarRef(r);
  }

  final id = rt.nextGoalId++;
  rt.setGoalEnv(
    id,
    CallEnv(args: {for (var i = 0; i < goal.length; i++) i: argument(goal[i])}),
  );
  rt.gq.enqueue(GoalRef(id, image.entryOffsetOf('p/${goal.length}')!));
  final status = Scheduler(
    rt: rt,
    runner: ByteRunner(image),
  ).drainWithStatus().status;
  if (status == ExecutionStatus.suspended) return 'suspends';
  if (status == ExecutionStatus.failed) return 'fails';

  String show(Object? t) {
    if (t is VarRef) {
      final end = heap.derefAddr(t.addr);
      if (end is! VarRef) return show(end);
      final n = names[end.addr];
      if (n == null) return 'x';
      return end.addr == t.addr ? 'W$n' : 'R$n';
    }
    if (t is StructTerm) return '${t.functor}(${t.args.map(show).join(', ')})';
    if (t is ConstTerm) return t.value == nil ? '[]' : '${t.value}';
    return identical(t, _module) ? 'm' : '$t';
  }

  return [
    for (final MapEntry(key: w, value: cell) in writers.entries)
      () {
        final v = show(VarRef(cell));
        return '$w = ${v == w ? '-' : v}';
      }(),
  ].join(', ');
}

/// The lists of [n] elements of [of].
Iterable<List<T>> _lists(List<T> of, int n) sync* {
  if (n == 0) {
    yield const [];
    return;
  }
  for (final rest in _lists(of, n - 1)) {
    for (final t in of) {
      yield [...rest, t];
    }
  }
}

/// Every head of [n] arguments of [heads] with every goal of [goals]; the
/// number of cases, and those in which the engine differs from the paper.
(int, List<String>) _compare(int n, List<T> heads, List<T> goals) {
  final differ = <String>[];
  var cases = 0;
  final numbered = <List<T>>[];
  for (final g in _lists(goals, n)) {
    final ofV = g.where((t) => t.contains('V')).length;
    final w = g.indexWhere((t) => t.contains('W')) + 1;
    if (ofV > 1 || ofV == 1 && w == 0) continue;
    numbered.add([
      for (var i = 0; i < n; i++)
        g[i]
            .replaceAll('W', 'W${i + 1}')
            .replaceAll('R', 'R${i + 1}')
            .replaceAll('V', 'R$w'),
    ]);
  }
  for (final head in _lists(heads, n)) {
    for (final guard in ['true', 'ground(X?)', 'known(X?)']) {
      final clause = 'p(${head.join(', ')}) :- $guard | true.';
      final CodeImage image;
      try {
        image = codeImageFromProgram(GlpCompiler().compile('$clause\n'));
      } on Object {
        continue; // SRSW refuses the clause
      }
      for (final goal in numbered) {
        final paper = _paper(head, guard, goal);
        if (paper == null) continue;
        for (final inCells in [false, true]) {
          cases++;
          final engine = _engine(image, goal, inCells: inCells);
          if (engine != paper) {
            differ.add(
              '$clause  p(${goal.join(', ')})'
              '${inCells ? ' in value cells' : ''}: $engine, and by the '
              'paper $paper',
            );
          }
        }
      }
    }
  }
  return (cases, differ);
}

void main() {
  test('every head of two arguments', () {
    final (cases, differ) = _compare(
      2,
      ['X', 'X?', '_', 'a', '[]', 'f(X)', 'f(X?)', 'f(a)', 'f(_)'],
      [
        'W',
        'R',
        'V',
        'a',
        'b',
        'm',
        '[]',
        'f(W)',
        'f(R)',
        'f(V)',
        'f(a)',
        'f(b)',
      ],
    );
    print('$cases cases, ${differ.length} differ');
    expect(differ.take(40), isEmpty);
  });

  test('every head of three arguments, over fewer terms', () {
    final (cases, differ) = _compare(
      3,
      ['X', 'X?', 'a', 'f(X)', 'f(X?)'],
      ['W', 'R', 'V', 'a', 'b', 'f(W)', 'f(R)', 'f(V)', 'f(a)'],
    );
    print('$cases cases, ${differ.length} differ');
    expect(differ.take(40), isEmpty);
  });
}
