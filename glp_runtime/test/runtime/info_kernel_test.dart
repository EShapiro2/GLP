/// The body kernel '_info'/2, which info/2 calls.
import 'dart:io' show File, Platform;

import 'package:glp_runtime/runtime/body_kernels.dart';
import 'package:glp_runtime/runtime/runtime.dart';
import 'package:glp_runtime/runtime/terms.dart';
import 'package:test/test.dart';

/// The user and the system time of this process in /proc, in microseconds.
int _procTime() {
  final stat = File('/proc/self/stat').readAsStringSync();
  final fields = stat.substring(stat.lastIndexOf(')') + 2).split(' ');
  return (int.parse(fields[11]) + int.parse(fields[12])) * 10000;
}

void main() {
  test('cpu_time is the processor time that Linux reports', () {
    final rt = GlpRuntime();
    final (w, _) = rt.heap.allocateVariable();
    final before = _procTime();
    expect(infoKernel(rt, [ConstTerm('cpu_time'), VarRef(w)]), BodyKernelResult.success);
    // /proc counts the user and the system time each in ticks of 10 ms.
    expect((rt.heap.getValue(w) as ConstTerm).value,
        inInclusiveRange(before - 20000, _procTime() + 40000));
  }, skip: Platform.isLinux ? false : 'reads /proc');

  test('a term that is no measure aborts', () {
    final rt = GlpRuntime();
    final (w, _) = rt.heap.allocateVariable();
    expect(infoKernel(rt, [ConstTerm('speed'), VarRef(w)]), BodyKernelResult.abort);
  });
}
