// alloc_bench.dart: what the engine allocates, by class.  Loads the program, posts the goal and runs it as
// engine_bench.dart does, to the limit; then runs <window> clause tries more, and prints the objects of each
// class made in them, and their bytes.  The window is so small that the collector does not run in it, so the
// allocation profile has the dead objects too.  Run by alloc_cases.py:
//   dart --enable-vm-service=0 ... alloc_bench.dart <window> <the arguments of engine_bench.dart>
import 'dart:convert';
import 'dart:developer';
import 'dart:io';
import 'dart:isolate';
import 'package:glp_runtime/engine/glp_engine.dart';

Future<Map<String, (int, int)>> profile({bool gc = false}) async {
  final uri = (await Service.getInfo()).serverUri!;
  final id = Service.getIsolateId(Isolate.current)!;
  final client = HttpClient()..findProxy = (_) => 'DIRECT';
  final q = await client.getUrl(uri.resolve('getAllocationProfile?isolateId=${Uri.encodeQueryComponent(id)}${gc ? '&gc=true' : ''}'));
  final body = await (await q.close()).transform(utf8.decoder).join();
  client.close();
  return {
    for (final m in (jsonDecode(body)['result']['members'] as List))
      '${m['class']['name']}#${m['class']['id']}': (m['instancesCurrent'] as int, m['bytesCurrent'] as int)
  };
}

Future<void> main(List<String> all) async {
  final window = int.parse(all[0]);
  final args = all.sublist(1);
  final engine = GlpEngine(rootSelfGlpPath: File(args[0]).absolute.path);
  engine.maxCycles = int.parse(args[1]);
  final goal = File(args[2]).readAsStringSync();
  for (final p in args.skip(3)) {
    p.endsWith('.glp') ? engine.loadFile(p) : engine.loadProgram(p);
  }
  final posted = engine.postGoal(goal);
  await posted.scheduler.drainAsyncWithStatus(maxCycles: engine.maxCycles);
  await profile();
  final before = await profile(gc: true);
  print('run begins');
  final r = await posted.scheduler.drainAsyncWithStatus(maxCycles: window);
  print('run ends');
  final after = await profile();
  final made = [
    for (final MapEntry(key: c, value: (n, b)) in after.entries)
      if (n > (before[c]?.$1 ?? 0)) [c.split('#').first, n - (before[c]?.$1 ?? 0), b - (before[c]?.$2 ?? 0)]
  ]..sort((x, y) => (y[2] as int).compareTo(x[2] as int));
  print(jsonEncode({'reductions': r.reductions, 'tries': r.goalsRun, 'made': made.take(40).toList()}));
  exit(0);
}
