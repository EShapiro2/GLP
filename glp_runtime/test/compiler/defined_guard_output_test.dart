/// The value of a variable of a defined guard.
///
/// GLP-Spec appendix-guards.tex, "Defined guard predicates": "the call
/// p(S1,...,Sn) in guard position is unfolded to the term matching of T1 with
/// S1, ..., Tn with Sn"; appendix-term-matching.tex, Definition "Term
/// Matching": "The writer mgu is the union of all writer assignments".
///
/// Two faults, both corrected on 2026-12-30 (GLP T24).
///
/// 1. A writer of the call was made to stand for the unit clause's writer, also
///    where that writer had been matched: second(pair(X?, Y?), B), with
///    second(pair(_, A), A?), lost Y?, and B stayed unbound with no error.
/// 2. A reader of the call that occurs again in the clause was replaced there
///    by the unit clause's argument, its writers included, and the clause was
///    refused as not well-typed.  The clause of the first test of group 2 is
///    legal: its X is ground-guarded (GLP-Spec glp.tex, Remark "Guards and
///    SRSW").
library;

import 'dart:io';

import 'package:glp_runtime/engine/glp_engine.dart';
import 'package:glp_runtime/runtime/scheduler.dart';
import 'package:glp_runtime/runtime/terms.dart' as rt;
import 'package:test/test.dart';

const _pairs = '''
P ::= pair(Integer, Integer).

procedure split(P?, Integer, Integer).
split(pair(A, B), A?, B?).

procedure first(P?, Integer).
first(pair(A, _), A?).

procedure second(P?, Integer).
second(pair(_, A), A?).

procedure dnoces(Integer, P?).
dnoces(A?, pair(_, A)).

procedure copy(P?, P).
copy(X, X?).
''';

void main() {
  late GlpEngine engine;

  setUp(() {
    engine =
        GlpEngine(rootSelfGlpPath: File('../programs/self.glp').absolute.path);
  });

  String show(rt.Term? term) {
    if (term == null) return '_';
    final t = engine.runtime.heap.dereference(term);
    if (t is rt.ConstTerm) return t.value == rt.nil ? '[]' : '${t.value}';
    if (t is rt.StructTerm) {
      return '${t.functor}(${t.args.map(show).join(',')})';
    }
    return '_';
  }

  /// The answers of [goal] on [source], by the names of its variables.
  Future<Map<String, String>> answers(String source, String goal) async {
    engine.loadSource(source, filename: 'defined_guard_output.glp');
    final r = await engine.runGoal(goal);
    expect(r.status, ExecutionStatus.succeeded, reason: '${r.error}');
    return {for (final b in r.bindings.entries) b.key: show(b.value)};
  }

  Matcher refusal(List<String> texts) => throwsA(
      predicate((e) => texts.every('$e'.contains), 'says ${texts.join(', ')}'));

  group('the output of a defined guard', () {
    test('has the part of a structure of the call that it is matched with',
        () async {
      expect(await answers('''
$_pairs
procedure use(Integer?, Integer?, Integer).
use(X, Y, B?) :- second(pair(X?, Y?), B) | true.
''', 'use(1, 2, B)'), {'B': '2'});
    });

    test('also where the output comes before the structure', () async {
      expect(await answers('''
$_pairs
procedure use(Integer?, Integer?, Integer).
use(X, Y, B?) :- dnoces(B, pair(X?, Y?)) | true.
''', 'use(1, 2, B)'), {'B': '2'});
    });

    test('and where the part is a constant, in both orders', () async {
      expect(await answers('''
$_pairs
procedure use(Integer, Integer).
use(B?, C?) :- second(pair(1, 2), B), dnoces(C, pair(3, 4)) | true.
''', 'use(B, C)'), {'B': '2', 'C': '4'});
    });

    test('has a structure of the call', () async {
      expect(await answers('''
$_pairs
Q ::= q(P).
procedure inner(Q?, P).
inner(q(A), A?).
procedure use(Integer?, Integer?, P).
use(X, Y, B?) :- inner(q(pair(X?, Y?)), B) | true.
''', 'use(1, 2, B)'), {'B': 'pair(1,2)'});
    });

    test('goes to the next defined guard: dl_append and dl_to_list', () async {
      expect(await answers(r'''
procedure(X) join(DiffList(X)?, DiffList(X)?, Stream(X)).
join(D1, D2, L?) :-
    dl_append(D1?, D2?, D3),
    dl_to_list(D3?, L)
    | true.
''', r'join([1,2|T?]\T, [3|U?]\U, L)'),
          containsPair('L', '.(1,.(2,.(3,[])))'));
    });
  });

  group('a reader in a defined guard and again in the clause', () {
    test('ground: it has the whole value in the body', () async {
      const source = '''
$_pairs
procedure use(P?, Integer, P).
use(X, A?, R?) :- ground(X?), split(X?, A, _) | copy(X?, R).
''';
      expect(await answers(source, 'use(pair(1, 2), A, R)'),
          {'A': '1', 'R': 'pair(1,2)'});
    });

    test('ground: the goal waits until the value is ground', () async {
      final a = await answers('''
$_pairs
procedure use(P?, Integer, P).
use(X, A?, R?) :- ground(X?), split(X?, A, _) | copy(X?, R).
''', 'use(pair(1, Y?), A, R), Y := 1 + 2');
      expect(a['A'], '1');
      expect(a['R'], 'pair(1,3)');
    });

    test('ground: in two defined guards and in the head', () async {
      expect(await answers('''
$_pairs
procedure use(P?, Integer, Integer, P).
use(X, A?, B?, X?) :- ground(X?), first(X?, A), second(X?, B) | true.
''', 'use(pair(1, 2), A, B, R)'), {'A': '1', 'B': '2', 'R': 'pair(1,2)'});
    });

    test('ground: twice in one defined guard, its guard after it', () async {
      expect(await answers('''
$_pairs
procedure both(P?, P?, Integer, Integer).
both(pair(A, _), pair(_, B), A?, B?).
procedure use(P?, Integer, Integer, P).
use(X, A?, B?, X?) :- both(X?, X?, A, B), ground(X?) | true.
''', 'use(pair(1, 2), A, B, R)'), {'A': '1', 'B': '2', 'R': 'pair(1,2)'});
    });

    test('ground by a guard on a structure that has it', () async {
      expect(await answers('''
$_pairs
Q ::= q(P).
procedure use(P?, Integer, P).
use(X, A?, R?) :- ground(q(X?)), split(X?, A, _) | copy(X?, R).
''', 'use(pair(1, 2), A, R)'), {'A': '1', 'R': 'pair(1,2)'});
    });

    test('matched with a constant: the defined guard implies it ground', () async {
      expect(await answers('''
M ::= on.
procedure is_on(M?).
is_on(on).
procedure same(M?, M).
same(X, X?).
procedure use(M?, M).
use(X, R?) :- is_on(X?) | same(X?, R).
''', 'use(on, R)'), {'R': 'on'});
    });

    test('not ground: refused, with the reader and the guard named', () {
      expect(
          () => engine.loadSource('''
$_pairs
procedure use(P?, Integer, P).
use(X, A?, R?) :- split(X?, A, _) | copy(X?, R).
''', filename: 'not_ground.glp'),
          refusal([
            'X? occurs in the defined guard "split(X?, A, _)" and again in the clause',
            'no guard makes it ground',
          ]));
    });

    // GLP-Spec glp.tex, Remark "Guards and SRSW": "if X? occurs in a guard,
    // its paired writer X must occur in the head and X? may additionally occur
    // once in the body, but where the guard is a defined guard only if X is
    // ground-guarded"; Definition "SRSW of a Guarded Clause": SO holds of the
    // head, the defined guards and the body.
    final alias = '''
$_pairs
procedure alias(P?, P).
alias(X, X?).
''';

    test('a whole variable, not ground: refused in the body', () {
      expect(
          () => engine.loadSource('''
$alias
procedure use(P?, P, P).
use(X, A?, R?) :- alias(X?, A) | copy(X?, R).
''', filename: 'whole_variable.glp'),
          refusal(['Reader variable "X?" occurs 2 times']));
    });

    test('a whole variable, not ground: refused in two defined guards', () {
      expect(
          () => engine.loadSource('''
$alias
procedure use(P?, P, P).
use(X, A?, R?) :- alias(X?, A), alias(X?, R) | true.
''', filename: 'two_guards.glp'),
          refusal(['Reader variable "X?" occurs 2 times']));
    });

    test('a whole variable, not ground: refused in the head', () {
      expect(
          () => engine.loadSource('''
$alias
procedure use(P?, P, P).
use(X, A?, X?) :- alias(X?, A) | true.
''', filename: 'and_head.glp'),
          refusal(['Reader variable "X?" occurs 2 times']));
    });

    test('a whole variable, ground: it may occur again', () async {
      expect(await answers('''
$alias
procedure use(P?, P, P).
use(X, A?, R?) :- ground(X?), alias(X?, A) | copy(X?, R).
''', 'use(pair(1, 2), A, R)'), {'A': 'pair(1,2)', 'R': 'pair(1,2)'});
    });

    test('of a constant type: it may occur again where a guard implies it '
        'ground', () async {
      const decls = '''
procedure alias(Integer?, Integer).
alias(X, X?).
procedure copy(Integer?, Integer).
copy(X, X?).
procedure use(Integer?, Integer, Integer).
''';
      expect(
          () => engine.loadSource('''
$decls
use(X, A?, R?) :- alias(X?, A) | copy(X?, R).
''', filename: 'constant_twice.glp'),
          refusal(['Reader variable "X?" occurs 2 times']));
      expect(await answers('''
$decls
use(X, A?, R?) :- integer(X?), alias(X?, A) | copy(X?, R).
''', 'use(1, A, R)'), {'A': '1', 'R': '1'});
    });

    test('in a guard of the runtime and in a defined guard: legal', () async {
      expect(await answers('''
$alias
procedure use(P?, P).
use(X, A?) :- known(X?), alias(X?, A) | true.
''', 'use(pair(1, 2), A)'), {'A': 'pair(1,2)'});
    });
  });
}
