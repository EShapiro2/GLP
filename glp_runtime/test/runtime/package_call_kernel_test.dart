/// Tests for the body kernel `'_package_call'`/4, behind package_call/4 of
/// root programs/self.glp: the VM's channel to the package host (GPM, the
/// tech report "GLP Package Manager").  The host is stood in for by a
/// caller of the test's own.
library;

import 'package:glp_runtime/runtime/body_kernels.dart';
import 'package:glp_runtime/runtime/runtime.dart';
import 'package:glp_runtime/runtime/terms.dart';
import 'package:test/test.dart';

Term list(List<Object> xs) {
  Term t = ConstTerm(nil);
  for (final x in xs.reversed) {
    t = StructTerm('.', [ConstTerm(x), t]);
  }
  return t;
}

/// '_package_call'/4 in a fresh runtime with [caller]: its result and what
/// it bound the output to.
(BodyKernelResult, Object?) call(PackageCaller? caller, Object p, Object f, Term args,
    {bool install = true}) {
  final rt = GlpRuntime();
  if (install) installPackageCaller(rt.bodyKernels, caller);
  final kernel = rt.bodyKernels.lookup('_package_call', 4);
  expect(kernel, isNotNull);
  final (w, _) = rt.heap.allocateVariable();
  final r = kernel!(rt, [ConstTerm(p), ConstTerm(f), args, VarRef(w)]);
  if (r != BodyKernelResult.success) return (r, null);
  return (r, rt.heap.getValue(w));
}

void main() {
  List<Object> echo(String p, String f, List<Object> a) => [
        if (a.isEmpty) '$p.$f' else ...a,
      ];

  test('with no host installed it aborts', () {
    final (r, _) = call(null, 'sinsq', 'sinsq', list([1.5]), install: false);
    expect(r, BodyKernelResult.abort);
  });

  test('binds the one value of a function of one result', () {
    final (r, v) = call(echo, 'pkg', 'fn', list([1.5]));
    expect(r, BodyKernelResult.success);
    expect((v as ConstTerm).value, 1.5);
  });

  test('passes integers, reals and strings, and names the package and function', () {
    final seen = <Object>[];
    List<Object> rec(String p, String f, List<Object> a) {
      seen.addAll([p, f, ...a]);
      return [0];
    }

    call(rec, 'vectors', 'scale', list(['1,2', 3, 0.5]));
    expect(seen, ['vectors', 'scale', '1,2', 3, 0.5]);
  });

  test('binds a list for several results', () {
    final (r, v) = call(echo, 'p', 'f', list([1, 2]));
    expect(r, BodyKernelResult.success);
    expect(v, isA<StructTerm>());
  });

  test('a call that throws aborts', () {
    final (r, _) = call((p, f, a) => throw StateError('trap'), 'p', 'f', list([1]));
    expect(r, BodyKernelResult.abort);
  });

  test('a package or function that is no string aborts', () {
    expect(call(echo, 7, 'f', list([1])).$1, BodyKernelResult.abort);
    expect(call(echo, 'p', 8, list([1])).$1, BodyKernelResult.abort);
  });

  test('arguments that are no list of constants abort', () {
    expect(call(echo, 'p', 'f', ConstTerm(1)).$1, BodyKernelResult.abort);
    expect(call(echo, 'p', 'f', StructTerm('.', [StructTerm('g', [ConstTerm(1)]), ConstTerm(nil)])).$1,
        BodyKernelResult.abort);
  });
}
