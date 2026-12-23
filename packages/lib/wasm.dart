/// The deterministic WebAssembly interpreter of GLP packages.
library;

export 'src/wasm/module.dart';
export 'src/wasm/interpreter.dart';
export 'src/wasm/validate.dart';
export 'src/wasm/numeric.dart'
    show f32Value, f32Bits, f64Value, f64Bits, canonicalNaN32, canonicalNaN64;
