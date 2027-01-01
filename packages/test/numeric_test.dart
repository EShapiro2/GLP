// Every numeric instruction against wasmtime, the oracle: the fixtures are
// printed by tool/gen_numeric_fixtures.py.
import 'dart:convert';
import 'dart:io';

import 'package:glp_packages/wasm.dart';
import 'package:test/test.dart';

void main() {
  final bytes = File('test/fixtures/numeric.wasm').readAsBytesSync();
  final fixture =
      jsonDecode(File('test/fixtures/numeric.json').readAsStringSync()) as Map<String, dynamic>;
  final inst = WasmInstance.instantiate(WasmModule.decode(bytes));
  final byOp = <String, List<Map<String, dynamic>>>{};
  for (final c in (fixture['cases'] as List).cast<Map<String, dynamic>>()) {
    byOp.putIfAbsent(c['op'] as String, () => []).add(c);
  }
  for (final op in byOp.keys) {
    test(op, () {
      for (final c in byOp[op]!) {
        final args = (c['args'] as List).map((a) => int.parse(a as String)).toList();
        if (c['trap'] == true) {
          expect(
            () => inst.invoke(op, args),
            throwsA(isA<WasmTrap>()),
            reason: '$op $args should trap',
          );
        } else {
          expect(
            inst.invoke(op, args).single,
            int.parse(c['result'] as String),
            reason: '$op $args',
          );
        }
      }
    });
  }
}
