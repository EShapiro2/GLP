import 'package:glp_packages/glp_packages.dart';
import 'package:test/test.dart';

/// A catalog of manifests written as `name@version: dep>=min, ...`.
Catalog catalogOf(Map<String, List<String>> deps, {String kind = 'logic'}) {
  return (String name, Version v) {
    final key = '$name@$v';
    final ds = deps[key];
    if (ds == null) return null;
    final m = Manifest(
      name: name,
      version: v,
      kind: PackageKind.values.byName(kind),
      language: PackageLanguage.wasm,
      types: kind == 'logic' ? const ['T'] : const [],
      requires: [
        for (final d in ds) Requirement(d.split('>=').first, Version.parse(d.split('>=').last)),
      ],
    );
    return (manifest: m, hash: 'h-$key');
  };
}

Requirement req(String s) => Requirement(s.split('>=').first, Version.parse(s.split('>=').last));

void main() {
  test('each package at the greatest of its least required versions', () {
    // The example of Cox's "Minimal Version Selection".
    final c = catalogOf({
      'a@1.0.0': ['b>=1.2.0', 'c>=1.2.0'],
      'b@1.2.0': ['d>=1.3.0'],
      'c@1.2.0': ['d>=1.4.0'],
      'd@1.3.0': ['e>=1.2.0'],
      'd@1.4.0': ['e>=1.2.0'],
      'e@1.2.0': [],
      'e@1.3.0': [],
      'b@1.3.0': [],
    });
    final r = resolve([req('a>=1.0.0')], c);
    expect(r.versions.map((k, v) => MapEntry(k, '$v')), {
      'a': '1.0.0',
      'b': '1.2.0',
      'c': '1.2.0',
      'd': '1.4.0',
      'e': '1.2.0',
    });
    expect(r.hashes['d'], 'h-d@1.4.0');
  });

  test('a newer version held but not required is not chosen', () {
    final c = catalogOf({
      'a@1.0.0': ['b>=1.0.0'],
      'b@1.0.0': [],
      'b@1.5.0': [],
    });
    expect(resolve([req('a>=1.0.0')], c).versions['b'], Version.parse('1.0.0'));
  });

  test('a diamond resolves to the greater requirement', () {
    final c = catalogOf({
      'app@1.0.0': ['left>=1.0.0', 'right>=1.0.0'],
      'left@1.0.0': ['base>=1.1.0'],
      'right@1.0.0': ['base>=1.3.0'],
      'base@1.1.0': [],
      'base@1.3.0': [],
    });
    expect(resolve([req('app>=1.0.0')], c).versions['base'], Version.parse('1.3.0'));
  });

  test('a required version not held is an error that says who required it', () {
    final c = catalogOf({
      'a@1.0.0': ['b>=2.0.0'],
    });
    expect(
      () => resolve([req('a>=1.0.0')], c),
      throwsA(isA<ResolveError>().having((e) => e.message, 'message', contains('by a@1.0.0'))),
    );
  });

  test('a package map pins logic packages, sorted, and its hash is stable', () {
    final c = catalogOf({
      'z@1.0.0': ['a>=1.0.0'],
      'a@1.0.0': [],
    });
    final l1 = packageMapFor('1', [req('z>=1.0.0')], c);
    final l2 = PackageMap.parse(l1.toCanonical());
    expect(l1.packages.map((p) => p.name), ['a', 'z']);
    expect(l2.hash, l1.hash);
    expect(
      l1.toCanonical(),
      '{"core":"1","packages":[{"hash":"h-a@1.0.0","name":"a","version":"1.0.0"},'
      '{"hash":"h-z@1.0.0","name":"z","version":"1.0.0"}]}',
    );
  });

  test('a package map refuses a UI package or a helper', () {
    final c = catalogOf({'v@1.0.0': []}, kind: 'helper');
    expect(() => packageMapFor('1', [req('v>=1.0.0')], c), throwsA(isA<ResolveError>()));
  });

  test("a person's view resolves against the program's pins", () {
    final pinned = PackageMap('1', [Pin('chess', Version.parse('1.1.0'), 'h-chess@1.1.0')]);
    final c = catalogOf({
      'board@1.0.0': ['chess>=1.0.0'],
      'board@2.0.0': ['chess>=1.2.0'],
    });
    final ok = resolve([req('board>=1.0.0')], c, pinned: pinned);
    expect(ok.hashes['chess'], 'h-chess@1.1.0');
    expect(
      () => resolve([req('board>=2.0.0')], c, pinned: pinned),
      throwsA(isA<ResolveError>().having((e) => e.message, 'message', contains('pins 1.1.0'))),
    );
  });
}
