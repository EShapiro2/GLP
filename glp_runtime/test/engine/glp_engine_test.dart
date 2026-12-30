/// Tests for GlpEngine - the unified GLP execution core
import 'dart:io';
import 'package:test/test.dart';
import 'package:glp_runtime/engine/glp_engine.dart';
import 'package:glp_runtime/runtime/scheduler.dart';

void main() {
  group('GlpEngine', () {
    late GlpEngine engine;

    setUp(() {
      engine = GlpEngine(rootSelfGlpPath: File('../programs/self.glp').absolute.path);
    });

    test('runs simple goal with binding', () async {
      engine.loadSource('''
L ::= a ; b.
M ::= b ; c.
procedure test(L?, M).
test(a, b).
test(b, c).
''');

      final result = await engine.runGoal('test(a, X)');

      print('Status: ${result.status}, error: ${result.error}');
      expect(result.succeeded, isTrue, reason: 'Error: ${result.error}');
      expect(result.bindings['X'], isNotNull);
      print('X = ${result.bindings['X']}');
    });

    test('clause selection by constant matching', () async {
      engine.loadSource('''
Person ::= alice ; bob ; charlie.
procedure pick(Person?, Constant).
pick(alice, picked_alice).
pick(bob, picked_bob).
pick(charlie, picked_charlie).
''');

      // Test alice
      var result = await engine.runGoal('pick(alice, X)');
      expect(result.succeeded, isTrue);
      print('pick(alice, X) -> X = ${result.bindings['X']}');

      // Test bob - need fresh engine for clean state
      final engine2 = GlpEngine(rootSelfGlpPath: File('../programs/self.glp').absolute.path);
      engine2.loadSource('''
Person ::= alice ; bob ; charlie.
procedure pick(Person?, Constant).
pick(alice, picked_alice).
pick(bob, picked_bob).
pick(charlie, picked_charlie).
''');
      result = await engine2.runGoal('pick(bob, X)');
      expect(result.succeeded, isTrue);
      print('pick(bob, X) -> X = ${result.bindings['X']}');
    });

    test('loads and runs actor-style clauses', () async {
      engine.loadSource('''
Person ::= alice ; bob ; charlie.
procedure actor(Person?, Term?).
actor(alice, Ch) :- ground(Ch?) | alice_done.
actor(bob, Ch) :- ground(Ch?) | bob_done.
actor(charlie, Ch) :- ground(Ch?) | charlie_done.

procedure alice_done.
alice_done.

procedure bob_done.
bob_done.

procedure charlie_done.
charlie_done.
''');

      final result = await engine.runGoal('actor(alice, some_channel)');
      expect(result.succeeded, isTrue);
      print('actor(alice, some_channel) succeeded');
    });

    test('rejects unknown predicate as ill-typed (undeclared procedure)', () async {
      // The initial goal is type-checked as a body goal (def:well-typed-clause)
      // before execution (TGLP modules.tex sec:runtime-boundary). Calling an
      // undeclared procedure is a type error, so the goal is rejected before it
      // can reach the runtime entry-point lookup.
      final result = await engine.runGoal('unknown_predicate(x)');
      expect(result.failed, isTrue);
      expect(result.error, contains('not well-typed'));
      expect(result.error, contains('Undefined procedure: unknown_predicate/1'));
    });

    test('runs conjunction', () async {
      engine.loadSource('''
Key2 ::= a ; b.
procedure set(Key2?, Integer).
set(a, X?) :- X := 1.
set(b, X?) :- X := 2.
''');

      final result = await engine.runGoal('set(a, X), set(b, Y)');
      expect(result.status, isNot(ExecutionStatus.failed));
      print('X = ${result.bindings['X']}, Y = ${result.bindings['Y']}');
    });

    test('a goal that does not parse as a body is refused by the goal check',
        () async {
      // The initial goal "is type-checked before execution as a body goal"
      // (TGLP modules.tex, Type-Compatible Attestation Between Agents), so a
      // goal that is not one is refused there; until 2026-10-02 the check was
      // skipped for it.
      final result = await engine.runGoal('p(');
      expect(result.failed, isTrue);
      expect(result.error, contains('does not parse as a clause body'));
    });

    test('a later load of a loaded procedure name is an error', () {
      const source = 'procedure q(Term?).\nq(_).\n';
      expect(engine.loadSource(source, filename: 'first_load'), isTrue);
      expect(
          () => engine.loadSource(source, filename: 'second_load'),
          throwsA(predicate((e) => e.toString().contains(
              'a later load of a same-named procedure is an error'))));
      // A load under the name of an earlier one replaces it.
      expect(engine.loadSource(source, filename: 'first_load'), isTrue);
    });
  });
}
