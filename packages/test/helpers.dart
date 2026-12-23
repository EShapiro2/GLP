import 'dart:convert';
import 'dart:io';

import 'package:glp_packages/glp_packages.dart';

/// The example package [name], packed from its fixture module and manifest.
Package examplePackage(String name) {
  final manifest = Manifest.fromJson(
    (jsonDecode(File('test/fixtures/packages/$name.json').readAsStringSync()) as Map).cast(),
  );
  final code = File('test/fixtures/packages/$name.wasm').readAsBytesSync();
  return Package.pack(manifest, code);
}

PackageStore tempStore() => PackageStore(Directory.systemTemp.createTempSync('gpm_store_'));

/// A developer's seed, fixed so that tests are reproducible.
List<int> seed(int n) => List<int>.generate(32, (i) => (i * 7 + n) & 0xFF);
