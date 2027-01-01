// Whole programs against wasmtime, the oracle (tool/gen_program_fixtures.py),
// and the interpreter's own guarantees: fuel, call depth, memory limit.
import 'dart:convert';
import 'dart:io';

import 'package:glp_packages/wasm.dart';
import 'package:test/test.dart';

WasmInstance load(String name, {int maxPages = 256}) => WasmInstance.instantiate(
  WasmModule.decode(File('test/fixtures/programs/$name.wasm').readAsBytesSync()),
  maxPages: maxPages,
);

void main() {
  group('against wasmtime', () {
    for (final name in ['control', 'sinsq']) {
      final cases =
          (jsonDecode(File('test/fixtures/programs/$name.json').readAsStringSync()) as List)
              .cast<Map<String, dynamic>>();
      for (final c in cases) {
        test('$name ${c['fn']} ${c['args']}', () {
          final inst = load(name);
          final args = (c['args'] as List)
              .map((a) => a is int ? a : int.parse(a as String))
              .toList();
          if (c['trap'] == true) {
            expect(() => inst.invoke(c['fn'] as String, args), throwsA(isA<WasmTrap>()));
          } else {
            expect(
              inst.invoke(c['fn'] as String, args),
              (c['result'] as List).map((r) => int.parse(r as String)).toList(),
            );
          }
        });
      }
    }
  });

  group('guarantees', () {
    test('state persists across calls of one instance', () {
      final inst = load('control');
      expect(inst.invoke('tick', []), [1]);
      expect(inst.invoke('tick', []), [2]);
    });

    test('an endless loop runs out of fuel', () {
      final inst = load('control');
      expect(() => inst.invoke('spin', [], fuel: 10000), throwsA(isA<OutOfFuel>()));
      expect(inst.fuelUsed, 10000);
    });

    test('fuel used is the same on every run', () {
      final a = load('control')..invoke('fib', [15]);
      final b = load('control')..invoke('fib', [15]);
      expect(a.fuelUsed, b.fuelUsed);
      expect(a.fuelUsed, greaterThan(0));
    });

    test('a call that needs more fuel than given traps, with less it succeeds', () {
      final probe = load('control')..invoke('fib', [12]);
      final need = probe.fuelUsed;
      expect(load('control').invoke('fib', [12], fuel: need), [144]);
      expect(() => load('control').invoke('fib', [12], fuel: need - 1), throwsA(isA<OutOfFuel>()));
    });

    test('endless recursion exhausts the call stack', () {
      expect(() => load('control').invoke('deep', [1]), throwsA(isA<WasmTrap>()));
    });

    test('memory grows up to the module maximum and no further', () {
      final inst = load('control');
      expect(inst.invoke('grow', [2]), [1]);
      expect(inst.invoke('size', []), [3]);
      expect(inst.invoke('grow', [2]), [-1]);
      expect(inst.invoke('grow', [1]), [3]);
    });

    test('memory grows up to the host limit when it is lower', () {
      final inst = load('control', maxPages: 2);
      expect(inst.invoke('grow', [2]), [-1]);
      expect(inst.invoke('grow', [1]), [1]);
    });
  });
}
