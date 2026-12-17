// gpm: the command line of GLP packages.
//
//   gpm pack MANIFEST.json CODE OUT.gpkg       pack a package; prints its hash
//   gpm inspect FILE.gpkg                      its manifest and hash
//   gpm keygen SEED.hex                        a developer key (32 random bytes)
//   gpm sign FILE.gpkg SEED.hex                a release, on stdout
//   gpm verify FILE.gpkg RELEASE.json
//   gpm add STORE FILE.gpkg [RELEASE.json]     add to a store
//   gpm map STORE REQUIRES.json                a program's package map, on stdout
//   gpm call STORE MAP.json PKG FN ARG...         call a logic package's function
//   gpm functions FILE.gpkg OUT.glp           a logic package's GLP functions file
//   gpm draw VIEW.gpkg VALUE SEL W H OUT.svg   a UI package's drawing as SVG
//   gpm tap VIEW.gpkg VALUE SEL W H X Y        what a tap picks
import 'dart:convert';
import 'dart:io';
import 'dart:math';

import 'package:glp_packages/glp_packages.dart';

Never usage() {
  stderr.writeln(
    File.fromUri(Platform.script)
        .readAsLinesSync()
        .skip(2)
        .takeWhile((l) => l.startsWith('//'))
        .map((l) => l.substring(2))
        .join('\n'),
  );
  exit(64);
}

List<int> readSeed(String path) {
  final h = File(path).readAsStringSync().trim();
  return List.generate(h.length ~/ 2, (i) => int.parse(h.substring(2 * i, 2 * i + 2), radix: 16));
}

Object parseArg(ValueType t, String s) => switch (t.name) {
  'Integer' => int.parse(s),
  'Real' => double.parse(s),
  _ => s,
};

void main(List<String> a) {
  if (a.isEmpty) usage();
  try {
    switch (a[0]) {
      case 'pack':
        if (a.length != 4) usage();
        final m = Manifest.fromJson((jsonDecode(File(a[1]).readAsStringSync()) as Map).cast());
        final p = Package.pack(m, File(a[2]).readAsBytesSync());
        checkProfile(m, p.code);
        File(a[3]).writeAsBytesSync(p.bytes);
        print(p.hash);
      case 'inspect':
        final p = Package.read(File(a[1]).readAsBytesSync());
        print(const JsonEncoder.withIndent('  ').convert(p.manifest.toJson()));
        print('hash ${p.hash}');
      case 'keygen':
        final r = Random.secure();
        File(a[1]).writeAsStringSync(
          List.generate(32, (_) => r.nextInt(256).toRadixString(16).padLeft(2, '0')).join(),
        );
      case 'sign':
        final p = Package.read(File(a[1]).readAsBytesSync());
        print(Release.sign(p, readSeed(a[2])).toCanonical());
      case 'verify':
        final p = Package.read(File(a[1]).readAsBytesSync());
        final r = Release.fromJson((jsonDecode(File(a[2]).readAsStringSync()) as Map).cast());
        final ok = r.verifies(p);
        print(ok ? 'verified: ${r.name}@${r.version} by ${r.developer}' : 'NOT verified');
        if (!ok) exit(1);
      case 'add':
        final s = PackageStore(Directory(a[1]));
        final p = Package.read(File(a[2]).readAsBytesSync());
        s.put(p);
        if (a.length > 3) {
          s.addRelease(Release.fromJson((jsonDecode(File(a[3]).readAsStringSync()) as Map).cast()));
        }
        print(p.hash);
      case 'map':
        final s = PackageStore(Directory(a[1]));
        final reqs = (jsonDecode(File(a[2]).readAsStringSync()) as List)
            .map(
              (e) => Requirement((e as Map)['name'] as String, Version.parse(e['min'] as String)),
            )
            .toList();
        print(packageMapFor(PackageHost.coreVersion, reqs, s.catalog).toCanonical());
      case 'call':
        final s = PackageStore(Directory(a[1]));
        final map = PackageMap.parse(File(a[2]).readAsStringSync().trim());
        final host = PackageHost(s, map);
        final pin = map[a[3]];
        if (pin == null) throw PackageCallError('${a[3]} is not in the package map');
        final decl = s
            .get(pin.hash)
            .manifest
            .functions
            .firstWhere(
              (f) => f.name == a[4],
              orElse: () => throw PackageCallError('${a[3]} has no function ${a[4]}'),
            );
        final args = [
          for (var i = 0; i < decl.params.length; i++) parseArg(decl.params[i], a[5 + i]),
        ];
        print(host.call(a[3], a[4], args).join(' '));
        stderr.writeln('fuel ${host.lastFuel}');
      case 'functions':
        final p = Package.read(File(a[1]).readAsBytesSync());
        File(a[2]).writeAsStringSync(glpFunctionsFile(p.manifest, p.hash));
      case 'draw':
        final v = UiHost(Package.read(File(a[1]).readAsBytesSync()));
        final w = int.parse(a[4]), h = int.parse(a[5]);
        File(a[6]).writeAsStringSync(toSvg(v.draw(a[2], a[3], w, h), w, h));
      case 'tap':
        final v = UiHost(Package.read(File(a[1]).readAsBytesSync()));
        final r = v.tap(
          a[2],
          a[3],
          int.parse(a[4]),
          int.parse(a[5]),
          int.parse(a[6]),
          int.parse(a[7]),
        );
        print(switch (r) {
          TapNothing() => 'nothing',
          TapSelect(:final selection) => 'sel:$selection',
          TapPick(:final value) => 'pick:$value',
          TapSlot(:final index, :final x, :final y) => 'slot:$index:$x:$y',
        });
      default:
        usage();
    }
  } on Exception catch (e) {
    stderr.writeln(e);
    exit(1);
  }
}
