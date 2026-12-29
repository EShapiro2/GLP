/// Tests for the body kernel '_info'/2, which info/2 calls: it assigns the reading of a measure of the running machine, and aborts on a term that is no measure.
import 'dart:io' show File, Platform, ProcessInfo;

import 'package:glp_runtime/runtime/body_kernels.dart';
import 'package:glp_runtime/runtime/processor_time.dart';
import 'package:glp_runtime/runtime/runtime.dart';
import 'package:glp_runtime/runtime/terms.dart';
import 'package:test/test.dart';

BodyKernelResult _call(GlpRuntime rt, List<Object?> args) =>
    rt.bodyKernels.lookup('_info', args.length)!(rt, args);

int _info(GlpRuntime rt, String measure) {
  final (w, _) = rt.heap.allocateVariable();
  expect(_call(rt, [ConstTerm(measure), VarRef(w)]), BodyKernelResult.success);
  return (rt.heap.getValue(w) as ConstTerm).value as int;
}

/// The user and the system time of this process in /proc, in microseconds.
int _statMicroseconds() {
  final stat = File('/proc/self/stat').readAsStringSync();
  final fields = stat.substring(stat.lastIndexOf(')') + 2).split(' ');
  return (int.parse(fields[11]) + int.parse(fields[12])) * 10000;
}

void main() {
  group('info/2', () {
    test('cpu_time grows with work', () {
      final rt = GlpRuntime();
      final t0 = _info(rt, 'cpu_time');
      final watch = Stopwatch()..start();
      var x = 0;
      while (watch.elapsedMilliseconds < 200) {
        x = (x * 25173 + 13849) % 65536;
      }
      // The loop has the processor for most of its 200 ms, except on a machine
      // under load.
      expect(_info(rt, 'cpu_time') - t0, greaterThan(20000));
    }, skip: Platform.isWindows ? 'no clock of the processor time' : false);

    test('cpu_time is the user and system time the kernel of Linux reports, in '
        'microseconds', () {
      final rt = GlpRuntime();
      final before = _statMicroseconds();
      final t = _info(rt, 'cpu_time');
      final after = _statMicroseconds();
      // /proc counts in ticks of 10 ms, the user and the system time each.
      expect(t, greaterThanOrEqualTo(before - 20000));
      expect(t, lessThanOrEqualTo(after + 40000));
    }, skip: Platform.isLinux ? false : 'reads /proc');

    test('processorTime() is null only where the platform has no such clock', () {
      expect(processorTime() == null, Platform.isWindows);
    });

    test('memory and peak_memory are bytes of the process', () {
      final rt = GlpRuntime();
      expect(_info(rt, 'memory'), greaterThan(1 << 20));
      final peak = _info(rt, 'peak_memory');
      expect(peak, greaterThan(1 << 20));
      expect(peak, lessThanOrEqualTo(ProcessInfo.maxRss));
    });

    test('heap is the cells the machine has allocated', () {
      final rt = GlpRuntime();
      final h = _info(rt, 'heap');
      for (var i = 0; i < 100; i++) {
        rt.heap.allocateVariable();
      }
      // The hundred pairs, and the pair the second reading is assigned to.
      expect(_info(rt, 'heap') - h, greaterThanOrEqualTo(200));
    });

    test('reductions is 0 on a machine that has reduced nothing', () {
      expect(_info(GlpRuntime(), 'reductions'), 0);
    });

    test('a term that is no measure aborts', () {
      final rt = GlpRuntime();
      for (final m in [ConstTerm('speed'), ConstTerm(1)]) {
        final (w, _) = rt.heap.allocateVariable();
        expect(_call(rt, [m, VarRef(w)]), BodyKernelResult.abort);
      }
    });
  });
}
