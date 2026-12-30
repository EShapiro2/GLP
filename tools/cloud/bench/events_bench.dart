// events_bench.dart: an agent's shape of work: many goals wait, and many short drains run, one an event.
//   events_bench <root self.glp> <events.glp> <waiting goals> <events>
// Each event extends an input stream by one integer, and the drain that follows reduces the few goals it
// wakes.  Prints the microseconds an event takes, in five rounds.
import 'dart:io';
import 'package:glp_runtime/engine/glp_engine.dart';
import 'package:glp_runtime/runtime/terms.dart';

void main(List<String> args) {
  final engine = GlpEngine(rootSelfGlpPath: File(args[0]).absolute.path);
  engine.loadFile(args[1]);
  final n = int.parse(args[3]);
  final p = engine.postGoal('start(${args[2]}, In?).', inputs: ['In']);
  p.scheduler.drainToQuiescence(maxCycles: 100000000);
  final rounds = <String>[];
  for (var r = 0; r < 5; r++) {
    final t = Stopwatch()..start();
    for (var i = 0; i < n; i++) {
      p.inputs['In']!.inject(ConstTerm(i)).forEach(engine.runtime.enqueueReactivatedGoal);
      p.scheduler.drainToQuiescence(maxCycles: 100000000);
    }
    rounds.add((t.elapsedMicroseconds / n).toStringAsFixed(2));
  }
  print('waiting ${args[2]}, held ${engine.runtime.goalsHeld}: us an event ${rounds.join(' ')}');
}
