// glp_runtime/test/vglp/answers_test.dart
//
// The volitional procedures whose type T, in `procedure (T)*q(...)`, is an answer type.
// Spec: IVMAT, Section 7, Definitions "Volitional Procedure, Clause of a Volitional Procedure", "Question, Total" and "Answer", and Appendix B, "The questions in GLP".
//
// Program: programs/tests/vglp/answers, of two vGLP modules and a goal in place of the app.

import 'dart:io';

import 'package:test/test.dart';
import 'package:glp_runtime/compiler/error.dart';
import 'package:glp_runtime/engine/glp_engine.dart';
import 'package:glp_runtime/runtime/scheduler.dart';
import 'package:glp_runtime/runtime/terms.dart' as rt;
import 'package:glp_runtime/vglp/canonical.dart';

const _programs = '../programs';

const _types = '''
YesNo ::= yes ; no.
Agent ::= String.
About ::= greeting(Agent) ; attempt(Integer).
Input ::= approval(About, YesNo).
Inputs ::= [] ; [Input | Inputs].
''';

Matcher _refused(String why) =>
    throwsA(isA<CompileError>().having((e) => e.message, 'message',
        contains(why)));

void main() {
  test('the three procedures of the example of Appendix B', () {
    final s = compileCanonical('''
$_types
procedure (YesNo)*approve(Agent?, About?, Inputs).
(B)*approve(_, Q, [approval(Q?, B?)]).
''').source;
    for (final line in [
      'Question ::= approve(Agent, About, YesNo?).',
      'procedure approve(Agent?, About?, Inputs, Stream(Question)).',
      'approve(X1, X2, X3?, [approve(X1?, X2?, A) | Qs?]) :- ground(X1?), '
          'ground(X2?) | approve1(X1?, X2?, X3, A?, Qs).',
      'procedure approve1(Agent?, About?, Inputs, YesNo?, Stream(Question)).',
      'approve1(X1, X2, X3?, A, Qs?) :- ground(A?) | '
          'approve2(X1?, X2?, X3, A?, Qs).',
      'procedure approve2(Agent?, About?, Inputs, YesNo?, Stream(Question)).',
      'approve2(_, Q, [approval(Q?, B?)], B, []).',
    ]) {
      expect(s, contains('$line\n'));
    }
  });

  test('a procedure that asks has the merge of the streams of its goals', () {
    final s = compileCanonical('''
$_types
procedure (YesNo)*ask.
(_)*ask.
procedure two.
two :- ask, ask.
procedure none.
none.
''').source;
    expect(s, contains('ask([ask(A) | Qs?]) :- ask1(A?, Qs).'));
    expect(s, contains('two(D?) :- ask(D1), ask(D2), merge(D1?, D2?, D).'));
    expect(s, contains('none.'));
  });

  // Each case is a procedure that is total.
  for (final (why, declared, clauses) in [
    (
      'each alternative of its types has a clause',
      '(YesNo)*ask(About?, Integer)',
      '(yes)*ask(greeting(_), 1).\n(yes)*ask(attempt(_), 2).\n(no)*ask(_, 3).'
    ),
    (
      'otherwise takes what a guard leaves',
      '(YesNo)*ask(Integer?)',
      '(_)*ask(N) :- N? > 0 | true.\n(_)*ask(_) :- otherwise | true.'
    ),
    (
      'the guard ground holds of each input and answer',
      '(YesNo)*ask(About?, YesNo, YesNo)',
      '(B)*ask(_, B?, B?) :- ground(B?) | true.'
    ),
    (
      'a list, by its first cells',
      '(YesNo)*ask(Inputs?)',
      '(_)*ask([]).\n(_)*ask([_]).\n(_)*ask([_, _ | _]).'
    ),
    (
      'a type with a parameter, and an alternative that is a type',
      '(Several)*ask(List(YesNo)?)',
      '(yes)*ask(_).\n(no)*ask([yes | _]).\n(no)*ask([no | _]).\n'
          '(no)*ask([]).\n(some(_))*ask(_).'
    ),
  ]) {
    test('a total procedure: $why', () {
      expect(
          compileCanonical('''
$_types
Several ::= YesNo ; some(Integer).
List(X) ::= [] ; [X | List(X)].
procedure $declared.
$clauses
''').volitional.single.name,
          'ask');
    });
  }

  group('refused', () {
    test('a type of the answers with recursion or a parameter', () {
      expect(
          () => compileCanonical('''
Tree ::= leaf ; node(Tree, Tree).
procedure (Tree)*grow.
(_)*grow.
'''),
          _refused('The type Tree of the answers of a volitional procedure is '
              'no answer type: Tree is recursive'));
      expect(
          () => compileCanonical('''
procedure (List(Integer))*pick.
(_)*pick.
'''),
          _refused('is no answer type: List(Integer) has a parameter'));
    });

    test('an input whose terms have writers', () {
      expect(
          () => compileCanonical('''
YesNo ::= yes ; no.
Card ::= card(YesNo?).
procedure (YesNo)*ask(Card?).
(_)*ask(_).
'''),
          _refused('The input 1 of the volitional procedure ask/1 has the type '
              'Card?, whose terms have writers'));
    });

    // Each case is a procedure that is not total, with the question and the
    // answer that no clause reduces.
    for (final (why, clauses, question, answer) in [
      ('an answer', '(yes)*ask(_, _).', 'ask(About, Integer)', 'no'),
      (
        'a tuple of inputs, each of which some clause takes',
        '(_)*ask(greeting(_), 0).\n(_)*ask(attempt(_), _).',
        'ask(greeting(Agent), Integer)',
        'YesNo'
      ),
      (
        'an input with an answer',
        '(yes)*ask(greeting(_), _).\n(no)*ask(_, _).\n'
            '(yes)*ask(attempt(3), _).',
        'ask(attempt(Integer), Integer)',
        'yes'
      ),
      (
        'a guard that may fail',
        '(_)*ask(_, N) :- N? > 0 | true.',
        'ask(About, Integer)',
        'YesNo'
      ),
      (
        'otherwise, whose head does not match',
        '(_)*ask(_, N) :- N? > 0 | true.\n(no)*ask(_, _) :- otherwise | true.',
        'ask(About, Integer)',
        'yes'
      ),
      (
        'otherwise after a clause that waits',
        '(_)*ask(_, _) :- wait(9) | true.\n(_)*ask(_, _) :- otherwise | true.',
        'ask(About, Integer)',
        'YesNo'
      ),
    ]) {
      test('a procedure that is not total: $why', () {
        expect(
            () => compileCanonical('''
$_types
procedure (YesNo)*ask(About?, Integer?).
$clauses
'''),
            _refused('The volitional procedure ask/2 is not total: no clause '
                'reduces the question $question with the answer $answer, by '));
      });
    }

    test('a program with an answer type and an interactive type', () {
      expect(
          () => compileCanonical('''
YesNo ::= yes ; no.
procedure (YesNo)*ask.
(_)*ask.
procedure (YesNo?)*reply(YesNo).
(A)*reply(A?).
'''),
          _refused('The volitional procedure ask has an answer type, and reply '
              'has none'));
    });
  });

  group('a program of two modules, each with a volitional procedure ask', () {
    Future<(ExecutionStatus, Map<String, String>)> play(String goal) async {
      final engine = GlpEngine(
          rootSelfGlpPath: File('$_programs/self.glp').absolute.path)
        ..loadProgram(Directory('$_programs/tests/vglp/answers').absolute.path);
      final result = await engine.runGoal(goal);
      String show(rt.Term? t) {
        if (t == null) return '_';
        if (t is rt.VarRef) {
          final d = engine.runtime.heap.dereference(t);
          return d is rt.VarRef ? '_' : show(d);
        }
        if (t is rt.StructTerm) {
          return '${t.functor}(${t.args.map(show).join(', ')})';
        }
        if (t is rt.ConstTerm) {
          return t.value == null || t.value == rt.nil ? '[]' : '${t.value}';
        }
        return '$t';
      }

      return (
        result.status,
        {for (final e in result.bindings.entries) e.key: show(e.value)}
      );
    }

    // Each case is one goal of play_two: the answers, and the two results.
    for (final (answers, a, b) in [
      ('[yes, yes]', '10', '11'),
      ('[no, yes]', '0', '10'),
      ('[yes, no]', '10', '0'),
    ]) {
      test('$answers: the first clause that reduces with each answer, and the '
          'second question once its input has a value', () async {
        final (status, r) = await play('play_two($answers, A, B, S)');
        expect(status, isNot(ExecutionStatus.failed));
        expect((r['A'], r['B']), (a, b));
        expect(r['S'], '.(one(0), .(one($a), []))');
      });
    }

    test('a question that has no answer stops no other question', () async {
      final (_, r) = await play('play_open(C?, [yes, yes], N, A, B)');
      expect((r['N'], r['A'], r['B']), ('_', '10', '11'));
    });

    test('an answer with a value in it, of the other module', () async {
      final (_, red) = await play('play_colour(red, N, S)');
      final (_, shade) = await play('play_colour(shade(7), N, S)');
      expect((red['N'], shade['N']), ('1', '7'));
    });
  });
}
