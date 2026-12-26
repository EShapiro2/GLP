import 'dart:io';

import 'package:glp_packages/wasm.dart';
import 'package:test/test.dart';

void main() {
  test('every valid fixture validates', () {
    for (final f in [
      'test/fixtures/numeric.wasm',
      ...Directory(
        'test/fixtures/programs',
      ).listSync().map((e) => e.path).where((p) => p.endsWith('.wasm')),
    ]) {
      validate(WasmModule.decode(File(f).readAsBytesSync()));
    }
  });

  for (final f in Directory('test/fixtures/invalid').listSync().map((e) => e.path)) {
    test('refuses ${f.split('/').last}', () {
      expect(
        () => validate(WasmModule.decode(File(f).readAsBytesSync())),
        throwsA(isA<WasmValidationError>()),
      );
    });
  }
}
