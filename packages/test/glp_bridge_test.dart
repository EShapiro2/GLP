// The package host as the GLP VM's third channel: a GLP program calls a
// logic package by package_call/4 (root programs/self.glp), and the kernel
// '_package_call'/4 hands the call to the host.
import 'package:glp_packages/glp_packages.dart';
import 'package:glp_runtime/engine/glp_engine.dart';
import 'package:glp_runtime/runtime/body_kernels.dart' show installPackageCaller;
import 'package:glp_runtime/runtime/terms.dart';
import 'package:test/test.dart';

import 'helpers.dart';

GlpEngine engineWith(List<Package> ps) {
  final store = tempStore();
  for (final p in ps) {
    store.put(p);
  }
  final host = PackageHost(
      store,
      PackageMap(PackageHost.coreVersion,
          [for (final p in ps) Pin(p.manifest.name, p.manifest.version, p.hash)]));
  final engine = GlpEngine(rootSelfGlpPath: '../programs/self.glp');
  installPackageCaller(engine.runtime.bodyKernels, host.call);
  return engine;
}

Object? valueOf(ExecutionResult r, String v) => (r.bindings[v] as ConstTerm?)?.value;

void main() {
  test('a GLP procedure computes sin(x²) by a WebAssembly logic package', () async {
    final e = engineWith([examplePackage('sinsq')]);
    expect(
        e.loadSource('''
procedure sinsq(Real?, Real).
sinsq(X, Y?) :- real(X?) | package_call('sinsq', 'sinsq', [X?], Y).
''', filename: 'sinsq_user.glp'),
        isTrue);
    final r = await e.runGoal('sinsq(1.5, Y)');
    expect(r.succeeded, isTrue, reason: r.error);
    expect(valueOf(r, 'Y'), 0.7780731968879212);
  });

  test('a value of a declared type travels as a string', () async {
    final e = engineWith([examplePackage('vectors')]);
    expect(
        e.loadSource('''
procedure sum(String?, String?, String).
sum(A, B, C?) :- string(A?), string(B?) | package_call('vectors', 'add', [A?, B?], C).
''', filename: 'vectors_user.glp'),
        isTrue);
    final r = await e.runGoal("sum('1,2,3', '10,20,30', C)");
    expect(r.succeeded, isTrue, reason: r.error);
    expect(valueOf(r, 'C'), '11,22,33');
  });

  test('a call with no value aborts the goal', () async {
    final e = engineWith([examplePackage('vectors')]);
    final r = await e.runGoal("package_call('vectors', 'dot', ['1,2', '1'], V)");
    expect(r.succeeded, isFalse);
  });

  test('a package not in the package map is not called', () async {
    final e = engineWith([examplePackage('vectors')]);
    final r = await e.runGoal("package_call('sinsq', 'sinsq', [1.5], V)");
    expect(r.succeeded, isFalse);
  });

  test('the device\'s host: a program names the package by name and hash', () async {
    final p = examplePackage('vectors');
    final store = tempStore()..put(p);
    final engine = GlpEngine(rootSelfGlpPath: '../programs/self.glp');
    installPackageCaller(engine.runtime.bodyKernels, PackageHost(store, null).call);
    final ref = PackageHost.ref('vectors', p.hash);
    expect(
        engine.loadSource('''
procedure sum(String?, String?, String).
sum(A, B, C?) :- string(A?), string(B?) | package_call('$ref', 'add', [A?, B?], C).
''', filename: 'vectors_device.glp'),
        isTrue);
    final r = await engine.runGoal("sum('1,2', '3,4', C)");
    expect(r.succeeded, isTrue, reason: r.error);
    expect(valueOf(r, 'C'), '4,6');
    final none = await engine.runGoal("package_call('vectors', 'add', ['1', '2'], V)");
    expect(none.succeeded, isFalse);
  });
}
