import 'dart:io';
import 'dart:math' as math;

import 'package:glp_packages/glp_packages.dart';
import 'package:test/test.dart';

import 'helpers.dart';

(PackageHost, PackageStore) hostWith(List<Package> ps, {CoreSettings? settings}) {
  final store = tempStore();
  for (final p in ps) {
    store.put(p);
  }
  final map = PackageMap(PackageHost.coreVersion, [
    for (final p in ps) Pin(p.manifest.name, p.manifest.version, p.hash),
  ]);
  return (PackageHost(store, map, settings: settings ?? CoreSettings.v1), store);
}

void main() {
  test('sin(x²) through the host', () {
    final (host, _) = hostWith([examplePackage('sinsq')]);
    for (final x in [0.0, 0.5, 1.0, 2.0, -3.25]) {
      final v = host.call('sinsq', 'sinsq', [x]).single as double;
      expect(v, closeTo(math.sin(x * x), 1e-15));
    }
    expect(host.lastFuel, greaterThan(0));
  });

  test('the same call spends the same fuel and gives the same bits', () {
    final (h1, _) = hostWith([examplePackage('sinsq')]);
    final (h2, _) = hostWith([examplePackage('sinsq')]);
    final a = h1.call('sinsq', 'sinsq', [1.2345]).single as double;
    final f1 = h1.lastFuel;
    final b = h2.call('sinsq', 'sinsq', [1.2345]).single as double;
    expect(b, a);
    expect(h2.lastFuel, f1);
  });

  test('a declared type travels as text', () {
    final (host, _) = hostWith([examplePackage('vectors')]);
    expect(host.call('vectors', 'norm', ['3,4']).single, 5.0);
    expect(host.call('vectors', 'dot', ['1,2,3', '4,5,6']).single, 32);
    expect(host.call('vectors', 'scale', ['1,-2,3', -2]).single, '-2,4,-6');
    expect(host.call('vectors', 'add', ['1,2', '10,20']).single, '11,22');
  });

  test('no state survives from one call to the next', () {
    final (host, _) = hostWith([examplePackage('vectors')]);
    final first = host.call('vectors', 'add', ['1,1', '2,2']).single;
    for (var i = 0; i < 5; i++) {
      expect(host.call('vectors', 'add', ['1,1', '2,2']).single, first);
    }
  });

  test('a package trap is a call with no value', () {
    final (host, _) = hostWith([examplePackage('vectors')]);
    expect(() => host.call('vectors', 'dot', ['1,2', '1,2,3']), throwsA(isA<PackageCallError>()));
    expect(() => host.call('vectors', 'norm', ['one,two']), throwsA(isA<PackageCallError>()));
  });

  test('arguments of the wrong type are refused before the package runs', () {
    final (host, _) = hostWith([examplePackage('vectors')]);
    expect(() => host.call('vectors', 'scale', ['1,2', 2.5]), throwsA(isA<PackageCallError>()));
    expect(() => host.call('vectors', 'norm', []), throwsA(isA<PackageCallError>()));
    expect(() => host.call('vectors', 'nothing', []), throwsA(isA<PackageCallError>()));
  });

  test('a call out of fuel has no value', () {
    final (host, _) = hostWith([
      examplePackage('sinsq'),
    ], settings: const CoreSettings(fuelPerCall: 50));
    expect(() => host.call('sinsq', 'sinsq', [1.0]), throwsA(isA<PackageCallError>()));
  });

  test('only packages in the package map are called', () {
    final (host, store) = hostWith([examplePackage('sinsq')]);
    store.put(examplePackage('vectors'));
    expect(() => host.call('vectors', 'norm', ['1']), throwsA(isA<PackageCallError>()));
  });

  test('a package map for another core is refused', () {
    final p = examplePackage('sinsq');
    final store = tempStore()..put(p);
    expect(
      () => PackageHost(store, PackageMap('0', [Pin('sinsq', p.manifest.version, p.hash)])),
      throwsA(isA<PackageCallError>()),
    );
  });

  test('a package changed on disk is refused', () {
    final (host, store) = hostWith([examplePackage('sinsq')]);
    final f = File('${store.root.path}/packages/${examplePackage('sinsq').hash}.gpkg');
    final bytes = f.readAsBytesSync();
    bytes[bytes.length - 1] ^= 1;
    f.writeAsBytesSync(bytes);
    expect(() => host.call('sinsq', 'sinsq', [1.0]), throwsA(isA<PackageCallError>()));
  });

  test('the profile refuses a module that does not export what the manifest declares', () {
    final wrong = Package.pack(
      Manifest.fromJson({
        'name': 'sinsq',
        'version': '1.0.0',
        'kind': 'logic',
        'language': 'wasm',
        'functions': [
          {
            'name': 'cos',
            'params': ['Real'],
            'results': ['Real'],
          },
        ],
      }),
      examplePackage('sinsq').code,
    );
    expect(() => checkProfile(wrong.manifest, wrong.code), throwsA(isA<ProfileError>()));
  });

  test('the profile refuses a module that imports', () {
    // (module (import "env" "clock" (func (result i64))) (func (export "f") (param f64) (result f64) local.get 0))
    final bytes = [
      0, 0x61, 0x73, 0x6d, 1, 0, 0, 0, //
      1, 10, 2, 0x60, 0, 1, 0x7e, 0x60, 1, 0x7c, 1, 0x7c, //
      2, 13, 1, 3, 0x65, 0x6e, 0x76, 5, 0x63, 0x6c, 0x6f, 0x63, 0x6b, 0, 0, //
      3, 2, 1, 1, //
      7, 5, 1, 1, 0x66, 0, 1, //
      10, 6, 1, 4, 0, 0x20, 0, 0x0b,
    ];
    final m = Manifest.fromJson({
      'name': 'clocked',
      'version': '1.0.0',
      'kind': 'logic',
      'language': 'wasm',
      'functions': [
        {
          'name': 'f',
          'params': ['Real'],
          'results': ['Real'],
        },
      ],
    });
    expect(
      () => checkProfile(m, bytes),
      throwsA(isA<ProfileError>().having((e) => e.message, 'message', contains('imports'))),
    );
  });

  test('a value once computed is kept, and a call with no value is not', () {
    final (host, _) = hostWith([examplePackage('vectors')]);
    host.call('vectors', 'add', ['1,2', '3,4']);
    expect(host.lastCached, isFalse);
    expect(host.call('vectors', 'add', ['1,2', '3,4']), ['4,6']);
    expect(host.lastCached, isTrue);
    expect(() => host.call('vectors', 'dot', ['1', '1,2']), throwsA(isA<PackageCallError>()));
    expect(() => host.call('vectors', 'dot', ['1', '1,2']), throwsA(isA<PackageCallError>()));
  });

  group('the device\'s host, no package map', () {
    test('calls a package by name@hash, refuses a name alone', () {
      final (_, store) = hostWith([examplePackage('vectors')]);
      final h = store.all().single.hash;
      final host = PackageHost(store, null);
      expect(host.call(PackageHost.ref('vectors', h), 'add', ['1,2', '3,4']), ['4,6']);
      expect(() => host.call('vectors', 'add', ['1,2', '3,4']), throwsA(isA<PackageCallError>()));
    });
    test('refuses a hash of another package, and one not installed', () {
      final (_, store) = hostWith([examplePackage('vectors')]);
      final h = store.all().single.hash;
      final host = PackageHost(store, null);
      expect(() => host.call(PackageHost.ref('sinsq', h), 'sinsq', [1.0]),
          throwsA(isA<PackageCallError>()));
      expect(() => host.call(PackageHost.ref('vectors', '0' * 64), 'add', ['1', '2']),
          throwsA(isA<PackageCallError>()));
    });
  });
}
