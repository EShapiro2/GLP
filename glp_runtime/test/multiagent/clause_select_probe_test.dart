/// Does a committable later clause fire when an earlier clause's head suspends
/// on an unbound argument?
import 'dart:io';
import 'package:test/test.dart';
import 'package:glp_runtime/engine/glp_engine.dart';

void main() {
  test('NetIn clause commits while UserIn unbound (clause selection)', () async {
    final path =
        File('../programs/tests/clause_select_probe.glp').absolute.path;
    final engine = GlpEngine(
        rootSelfGlpPath: File('../programs/self.glp').absolute.path);
    final out = <String>[];
    engine.runtime.outputCallback = out.add;
    expect(engine.loadSource(File(path).readAsStringSync(), filename: path),
        isTrue);

    await engine.runGoal('go');

    expect(out, contains(contains('got_intro(charlie, bob, alice)')),
        reason: 'committable NetIn clause should fire despite unbound UserIn');
  });
}
