/// The package profile: what a WebAssembly package of each kind may contain
/// and must export, checked once, when the package is admitted to the store
/// for use, so that a call never meets a surprise.
///
/// The ABI between the package host and a package:
///  * `Integer` is an `i64`, `Real` an `f64`;
///  * `String` and every declared type are UTF-8 text in the package's memory: a
///    parameter is two `i32`s, its address and its length; a result is one
///    `i64`, its address times 2^32 plus its length;
///  * a package that takes or returns text exports its memory as `memory`
///    and `gpm_alloc(len: i32) -> i32`, which the host calls to place a
///    parameter's text;
///  * each declared function is exported under its own name.
/// A UI package exports `ui_draw` and `ui_tap`, both returning text (ui.dart).
library;

import 'dart:typed_data';

import 'manifest.dart';
import 'wasm/module.dart';
import 'wasm/validate.dart';

class ProfileError implements Exception {
  final String message;
  ProfileError(this.message);
  @override
  String toString() => 'ProfileError: $message';
}

/// The WebAssembly parameter types of a declared type.
List<ValType> abiParams(ValueType t) => switch (t.name) {
  'Integer' => const [ValType.i64],
  'Real' => const [ValType.f64],
  _ => const [ValType.i32, ValType.i32],
};

ValType abiResult(ValueType t) => switch (t.name) {
  'Real' => ValType.f64,
  _ => ValType.i64,
};

/// `ui_draw(value, selection, settings, width, height)` and
/// `ui_tap(value, selection, settings, width, height, x, y)`: three texts, the
/// value drawn, the selection so far and the package's settings (the app's UI
/// style), then the canvas and the point tapped.
const uiDraw = FuncType([
  ValType.i32, ValType.i32, ValType.i32, ValType.i32, ValType.i32, ValType.i32, //
  ValType.i32, ValType.i32,
], [ValType.i64]);
const uiTap = FuncType([
  ValType.i32, ValType.i32, ValType.i32, ValType.i32, ValType.i32, ValType.i32, //
  ValType.i32, ValType.i32, ValType.i32, ValType.i32,
], [ValType.i64]);

/// Checks [code], a WebAssembly module, against [m]'s kind; returns the
/// decoded module.
WasmModule checkProfile(Manifest m, List<int> code) {
  if (m.language != PackageLanguage.wasm) {
    throw ProfileError('${m.name} is not WebAssembly');
  }
  final WasmModule mod;
  try {
    mod = WasmModule.decode(Uint8List.fromList(code));
    validate(mod);
  } on WasmDecodeError catch (e) {
    throw ProfileError('${m.name}: ${e.message}');
  } on WasmValidationError catch (e) {
    throw ProfileError('${m.name}: ${e.message}');
  }
  void fail(String s) => throw ProfileError('${m.name}: $s');

  // No package imports anything: a logic package must compute the same
  // everywhere, and a UI package or helper reaches its interfaces only through
  // what it returns to the host (a display list, a result).
  if (mod.imports.isNotEmpty) {
    final i = mod.imports.first;
    fail('imports ${i.module}.${i.name}; a package imports nothing');
  }
  if (mod.start != null) fail('has a start function');

  bool needsText = false;
  void expectExport(String name, FuncType want) {
    final e = mod.export(name);
    if (e == null || e.kind != 0) fail('does not export function $name');
    final have = mod.functionType(e!.index);
    if (!_same(have.params, want.params) || !_same(have.results, want.results)) {
      fail('exports $name as $have, not $want');
    }
  }

  switch (m.kind) {
    case PackageKind.logic:
    case PackageKind.helper:
      for (final f in m.functions) {
        final params = [for (final p in f.params) ...abiParams(p)];
        final results = [for (final r in f.results) abiResult(r)];
        if (f.params.any((t) => t.name != 'Integer' && t.name != 'Real') ||
            f.results.any((t) => t.name != 'Integer' && t.name != 'Real')) {
          needsText = true;
        }
        expectExport(f.name, FuncType(params, results));
      }
      break;
    case PackageKind.ui:
      needsText = true;
      expectExport('ui_draw', uiDraw);
      expectExport('ui_tap', uiTap);
      break;
  }
  if (needsText) {
    final mem = mod.export('memory');
    if (mem == null || mem.kind != 2) fail('does not export its memory as memory');
    expectExport('gpm_alloc', const FuncType([ValType.i32], [ValType.i32]));
  }
  return mod;
}

bool _same(List<ValType> a, List<ValType> b) {
  if (a.length != b.length) return false;
  for (var i = 0; i < a.length; i++) {
    if (a[i] != b[i]) return false;
  }
  return true;
}
