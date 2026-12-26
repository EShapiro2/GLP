import 'dart:convert';

import 'package:glp_packages/glp_packages.dart';
import 'package:test/test.dart';

import 'helpers.dart';

Manifest m(Map<String, Object?> j) => Manifest.fromJson(j);

void main() {
  group('manifest', () {
    test('canonical form sorts keys and drops whitespace', () {
      final man = m({
        'version': '1.2.3',
        'name': 'demo',
        'language': 'wasm',
        'kind': 'logic',
        'functions': [
          {
            'name': 'f',
            'params': ['Integer'],
            'results': ['Integer'],
          },
        ],
      });
      expect(
        man.toCanonical(),
        '{"functions":[{"name":"f","params":["Integer"],"results":["Integer"]}],'
        '"kind":"logic","language":"wasm","name":"demo","version":"1.2.3"}',
      );
    });

    test('refuses what a manifest may not say', () {
      Map<String, Object?> base() => {
        'name': 'demo',
        'version': '1.0.0',
        'kind': 'logic',
        'language': 'wasm',
        'types': ['Thing'],
      };
      expect(() => m({...base(), 'name': 'Demo'}), throwsA(isA<ManifestError>()));
      expect(() => m({...base(), 'version': '1.0'}), throwsA(isA<ManifestError>()));
      expect(() => m({...base(), 'version': '01.0.0'}), throwsA(isA<ManifestError>()));
      expect(
        () => m({
          ...base(),
          'types': ['thing'],
        }),
        throwsA(isA<ManifestError>()),
      );
      expect(
        () => m({
          ...base(),
          'types': ['Real'],
        }),
        throwsA(isA<ManifestError>()),
      );
      expect(
        () => m({
          ...base(),
          'interfaces': ['gpu'],
        }),
        throwsA(isA<ManifestError>()),
      );
      expect(() => m({...base(), 'extra': 1}), throwsA(isA<ManifestError>()));
      expect(
        () => m({
          ...base(),
          'functions': [
            {
              'name': 'f',
              'params': ['Other'],
              'results': ['Integer'],
            },
          ],
        }),
        throwsA(isA<ManifestError>()),
      );
      expect(
        () => m({
          ...base(),
          'requires': [
            {'name': 'demo', 'min': '1.0.0'},
          ],
        }),
        throwsA(isA<ManifestError>()),
      );
    });

    test('a view draws a kind of a package it requires and uses the canvas', () {
      Map<String, Object?> view() => {
        'name': 'board',
        'version': '1.0.0',
        'kind': 'ui',
        'language': 'wasm',
        'draws': 'chess.Position',
        'requires': [
          {'name': 'chess', 'min': '1.0.0'},
        ],
        'interfaces': ['canvas'],
      };
      expect(m(view()).draws, 'chess.Position');
      expect(() => m({...view(), 'requires': []}), throwsA(isA<ManifestError>()));
      expect(() => m({...view(), 'interfaces': []}), throwsA(isA<ManifestError>()));
      expect(() => m({...view(), 'language': 'glp'}), throwsA(isA<ManifestError>()));
      expect(() => m({...view(), 'picks': 'go.Move'}), throwsA(isA<ManifestError>()));
    });

    test('versions compare numerically', () {
      expect(Version.parse('1.10.0') > Version.parse('1.9.9'), isTrue);
      expect(Version.parse('2.0.0').compareTo(Version.parse('2.0.0')), 0);
    });
  });

  group('package file', () {
    test('packs and reads back to the same hash', () {
      final p = examplePackage('sinsq');
      final q = Package.read(p.bytes);
      expect(q.hash, p.hash);
      expect(q.manifest.toCanonical(), p.manifest.toCanonical());
      expect(q.code, p.code);
      expect(p.hash, matches(RegExp(r'^[0-9a-f]{64}$')));
    });

    test('every package is WebAssembly: a manifest of another language is refused', () {
      final p = examplePackage('chess');
      expect(p.manifest.language, PackageLanguage.wasm);
      final j = (jsonDecode(p.manifest.toCanonical()) as Map).cast<String, Object?>();
      expect(() => Manifest.fromJson({...j, 'language': 'glp'}), throwsA(isA<ManifestError>()));
    });

    test('refuses a manifest not in canonical form', () {
      final p = examplePackage('sinsq');
      final text = p.manifest.toCanonical().replaceFirst('{', '{ ');
      final bytes = [
        ...p.bytes.sublist(0, 5),
        ...[0, 0, 0, text.length],
        ...utf8.encode(text),
        ...p.bytes.sublist(9 + p.manifest.toCanonical().length),
      ];
      expect(() => Package.read(bytes), throwsA(isA<PackageFormatError>()));
    });

    test('refuses a truncated or extended file', () {
      final p = examplePackage('sinsq');
      expect(
        () => Package.read(p.bytes.sublist(0, p.bytes.length - 1)),
        throwsA(isA<PackageFormatError>()),
      );
      expect(() => Package.read([...p.bytes, 0]), throwsA(isA<PackageFormatError>()));
    });
  });

  group('release', () {
    test('a developer signs, anyone verifies', () {
      final p = examplePackage('vectors');
      final r = Release.sign(p, seed(1));
      expect(r.verifies(p), isTrue);
      final back = Release.fromJson(jsonDecode(r.toCanonical()) as Map<String, Object?>);
      expect(back.verifies(p), isTrue);
    });

    test('a release does not verify another package or a changed signature', () {
      final r = Release.sign(examplePackage('vectors'), seed(1));
      expect(r.verifies(examplePackage('sinsq')), isFalse);
      final bad = Release(
        r.name,
        r.version,
        r.hash,
        r.developer,
        '${r.signature.substring(0, 10)}${r.signature[10] == '0' ? '1' : '0'}${r.signature.substring(11)}',
      );
      expect(bad.verifies(examplePackage('vectors')), isFalse);
      final other = Release.sign(examplePackage('vectors'), seed(2));
      expect(other.developer, isNot(r.developer));
    });
  });

  group('store', () {
    test('keeps packages by hash and refuses one that is not what was asked', () {
      final s = tempStore();
      final p = examplePackage('sinsq');
      s.put(p);
      expect(s.get(p.hash).hash, p.hash);
      expect(() => s.receive(examplePackage('vectors').bytes, p.hash), throwsA(isA<StoreError>()));
    });

    test('keeps only releases that verify', () {
      final s = tempStore();
      final p = examplePackage('vectors');
      s.put(p);
      s.addRelease(Release.sign(p, seed(3)));
      expect(s.releases().single.name, 'vectors');
    });
  });
}
