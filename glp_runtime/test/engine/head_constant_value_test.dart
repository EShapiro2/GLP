/// A constant in the head of a clause matches that constant only.  Until
/// 2026-12-31 a module value and a mutual reference matched every constant
/// there, so a clause for `error` took a module from load_file/2 (the GLP
/// paper, Definition "Term Matching": two constants match where they are the
/// same).
library;

import 'dart:io';

import 'package:test/test.dart';
import 'package:glp_runtime/engine/glp_engine.dart';
import 'package:glp_runtime/runtime/terms.dart';

const _program = r'''
Held ::= Nothing ; Module ; MutualRef(Integer).
Nothing ::= nothing.

procedure module_is(Constant).
module_is(K?) :- self_module(M), held(M?, K).

procedure ref_is(Constant).
ref_is(K?) :- allocate_mutual_reference(R, S), drain(S?), held(R?, K).

procedure nothing_is(Constant).
nothing_is(K?) :- held(nothing, K).

procedure drain(Stream(Integer)?).
drain(_).

procedure held(Held?, Constant).
held(nothing, constant).
held(H, module) :- module(H?) | true.
held(H, reference) :- is_mutual_ref(H?) | true.

procedure module_list(Constant).
module_list(K?) :- self_module(M), listed(M?, K).

ModuleOrNil ::= [] ; Module.
procedure listed(ModuleOrNil?, Constant).
listed([], empty).
listed(H, module) :- module(H?) | true.
''';

void main() {
  late GlpEngine engine;
  late Directory dir;
  setUpAll(() {
    // A file under the root, since self_module/1 gives a loaded module.
    dir = Directory('../programs/tests').createTempSync('glp_head_constant_');
    final file = File('${dir.path}/head_constant.glp')
      ..writeAsStringSync(_program);
    engine = GlpEngine(
        rootSelfGlpPath: File('../programs/self.glp').absolute.path)
      ..loadFile(file.absolute.path);
  });
  tearDownAll(() => dir.deleteSync(recursive: true));

  for (final (goal, kind) in const [
    ('nothing_is(K)', 'constant'),
    ('module_is(K)', 'module'),
    ('ref_is(K)', 'reference'),
    ('module_list(K)', 'module'),
  ]) {
    test('$goal gives K = $kind', () async {
      final r = await engine.runGoal(goal);
      expect(r.succeeded, isTrue, reason: '${r.error}');
      final k = engine.runtime.heap.dereference(r.bindings['K']!);
      expect((k as ConstTerm).value, kind);
    });
  }
}
