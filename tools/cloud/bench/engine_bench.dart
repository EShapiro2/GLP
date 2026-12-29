// engine_bench.dart: one measured run of the GLP engine in one process.  Loads the program, posts the
// goal and runs it, each timed alone, and prints one line of JSON.
//   engine_bench <root self.glp> <limit> <goal file> <file or directory> ...
import 'dart:convert';
import 'dart:io';
import 'package:glp_runtime/engine/glp_engine.dart';

/// The processor time of this process so far, in ms, all threads: user and system, of /proc/self/stat
/// (ticks of 10 ms).
int cpuMs() {
  final f = File('/proc/self/stat').readAsStringSync();
  final a = f.substring(f.lastIndexOf(')') + 2).split(' ');
  return (int.parse(a[11]) + int.parse(a[12])) * 10;
}

/// The processor time of the thread that asks, in ms: the engine's own, without the collector's helpers.
double threadMs() =>
    int.parse(File('/proc/thread-self/schedstat').readAsStringSync().split(' ')[0]) / 1e6;

/// The seconds since the machine started, by which profile_cases.py finds the run's samples.
double upS() => double.parse(File('/proc/uptime').readAsStringSync().split(' ')[0]);

Future<void> main(List<String> args) async {
  final engine = GlpEngine(rootSelfGlpPath: File(args[0]).absolute.path);
  engine.maxCycles = int.parse(args[1]);
  final goal = File(args[2]).readAsStringSync();
  final sw = Stopwatch()..start();
  for (final p in args.skip(3)) {
    if (p.endsWith('.glp')) {
      engine.loadFile(p);
    } else {
      engine.loadProgram(p);
    }
  }
  final loadUs = sw.elapsedMicroseconds;
  final posted = engine.postGoal(goal);
  final postUs = sw.elapsedMicroseconds - loadUs;
  final rssBefore = ProcessInfo.currentRss;
  final cells = engine.runtime.heap.HP;
  print('run begins');
  final t0 = upS();
  final cpu = cpuMs(), own = threadMs(), t = sw.elapsedMicroseconds;
  final r = await posted.scheduler.drainAsyncWithStatus(maxCycles: engine.maxCycles);
  final runUs = sw.elapsedMicroseconds - t;
  final t1 = upS();
  print(jsonEncode({
    'load_ms': loadUs / 1000,
    'post_ms': postUs / 1000,
    'run_ms': runUs / 1000,
    'run_cpu_ms': cpuMs() - cpu,
    'thread_ms': threadMs() - own,
    'reductions': r.reductions,
    'tries': r.goalsRun,
    'status': r.status.name,
    'cells': engine.runtime.heap.HP - cells,
    'goals_left': engine.runtime.goalsHeld,
    't0': t0,
    't1': t1,
    'rss_before_mb': rssBefore / 1048576,
    'max_rss_mb': ProcessInfo.maxRss / 1048576,
  }));
  exit(0);
}
