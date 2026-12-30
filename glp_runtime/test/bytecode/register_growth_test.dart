/// The registers of a clause take time in proportion to their number.
///
/// Until 2026-12-30 each of the two register files grew by a constant, so N
/// registers written in order were copied N/8 or N/16 times over: a clause
/// that the vGLP compiler prints for the app of Digital Organisation has about
/// 490,000 registers, and its scene took 178 s, against 26 s (IVMAT T3,
/// 2026-12-30 03:00 UTC).  The clause's variables are in a [RegisterFile] too
/// since then, and an anonymous variable takes no register.
library;

import 'package:glp_runtime/bytecode/opcodes.dart' as op;
import 'package:glp_runtime/bytecode/runner.dart';
import 'package:glp_runtime/engine_v2/interp.dart'
    show ByteRunner, codeImageFromProgram;
import 'package:glp_runtime/runtime/runtime.dart';
import 'package:glp_runtime/runtime/terms.dart';
import 'package:test/test.dart';

void main() {
  // The bound is loose: a million registers take a small part of a second,
  // and took minutes.
  const n = 1000000;
  const bound = Duration(seconds: 4);

  void within(String what, void Function() run) {
    final sw = Stopwatch()..start();
    run();
    expect(sw.elapsed, lessThan(bound), reason: what);
  }

  test('a million clause registers, from 0 upwards', () {
    final vars = RegisterFile();
    within('clause registers', () {
      for (var i = 0; i < n; i++) {
        vars[i] = ConstTerm(i);
      }
    });
    expect([
      for (final i in [0, 16, n - 1]) (vars[i] as ConstTerm).value
    ], [0, 16, n - 1]);
    expect(vars[n], null);
    vars.clear();
    expect([vars[0], vars[n - 1]], [null, null]);
  });

  test('a million anonymous variables of one clause', () {
    // p(f(_, ..., _)).
    final image = codeImageFromProgram(BytecodeProgram([
      op.Label('p/1'),
      op.ClauseTry(),
      op.HeadStructure('f', n, 0),
      op.UnifyVoid(count: n),
      op.Commit(),
      op.Proceed(),
      op.NoMoreClauses(),
    ]));
    final rt = GlpRuntime();
    final (w, r) = rt.heap.allocateVariable();
    final id = rt.nextGoalId++;
    final goal = rt.addGoal(id, CallEnv.ofList([VarRef(w)]));
    within('anonymous variables', () {
      ByteRunner(image).runWithStatus(RunnerContext(
          rt: rt,
          goalId: id,
          kappa: image.entryOffsetOf('p/1')!,
          env: goal.env));
    });
    final args = (rt.heap.getReaderValue(r) as StructTerm).args;
    expect(args.toSet(), hasLength(n));
  });

  test('a goal of a million arguments', () {
    final regs = RegisterFile();
    within('argument registers', () {
      for (var i = 0; i < n; i++) {
        regs[i] = ConstTerm(i);
      }
    });
    expect(regs.toList(), hasLength(n));
    regs[2] = null;
    regs.clear();
    expect([regs[0], regs[n - 1]], [null, null]);
    expect(regs.toList(), isEmpty);
  });
}
