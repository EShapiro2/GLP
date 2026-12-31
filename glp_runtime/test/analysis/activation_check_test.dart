/// A goal of `run/3` and the goal that it activates.
///
/// TGLP (Moded-Types cd66dd7), modules.tex, "Dynamic Activation": "A goal
/// run(Goal, Type?, Module) is well-typed only if its clause has a goal
/// find_type(P/N, Type) or find_type(P/N, Hs, Type), P/N being the predicate
/// of Goal, and Goal is well-typed by the declaration of P/N in scope, or by
/// its opaque instance at Hs."  Until 2026-12-31 a goal with no such find_type
/// was read at the wildcard of run's declaration, and nothing was asked of it.
/// The programs are in programs/tests/activation_check; the opaque instances
/// are in test/module/opaque_activation_test.dart.
library;

import 'dart:io';

import 'package:test/test.dart';
import 'package:glp_runtime/engine/glp_engine.dart';

void main() {
  final root = File('../programs/self.glp').absolute.path;
  String at(String name) =>
      File('../programs/tests/activation_check/$name.glp').absolute.path;

  String refusal(void Function() act) {
    try {
      act();
    } catch (e) {
      return '$e';
    }
    return '';
  }

  test('the goal with its find_type goal loads', () {
    GlpEngine(rootSelfGlpPath: root).loadFile(at('ok'));
  });

  const noFindType = 'its clause has no goal find_type(P/N, Type)';
  for (final (name, why) in [
    ('bad_no_find_type', noFindType),
    ('bad_other_predicate', noFindType),
    ('bad_type_from_caller', noFindType),
    ('bad_goal_a_variable', noFindType),
    ('bad_ill_typed_goal', 'in the goal run/3 activates'),
    ('bad_not_declared', 'nosuch/1, the predicate of the goal that it '
        'activates, is not declared in scope'),
    ('bad_run_2', 'Undefined procedure: run/2'),
  ]) {
    test('$name is refused', () {
      expect(
          refusal(() => GlpEngine(rootSelfGlpPath: root).loadFile(at(name))),
          contains(why));
    });
  }

  test('a goal typed at the prompt is checked in the same way', () async {
    final engine = GlpEngine(rootSelfGlpPath: root)..loadFile(at('ok'));
    Future<String> posted(String goal) async {
      try {
        engine.postGoal(goal);
      } catch (e) {
        return '$e';
      }
      return 'posted';
    }

    expect(
        await posted(
            'self_module(M), find_type(hello/1, T), run(hello(Z), T?, M?)'),
        'posted');
    expect(await posted('self_module(M), run(hello(Z), "0000", M?)'),
        contains(noFindType));
    expect(
        await posted(
            'self_module(M), find_type(hello/1, T), run(hello(3), T?, M?)'),
        contains('not well-typed'));
  });
}
