/// 64-bit integers in a [ByteData] on every platform the layer runs on.
///
/// The web's JavaScript build (dart2js) has no 64-bit accessors on
/// [ByteData] ("Unsupported operation: Uint64 accessor not supported by
/// dart2js", plan 4 Task 4's run of the browser layer in Chrome: the Noise
/// nonce), and its integers are JavaScript's numbers, exact to 53 bits.
/// There a 64-bit integer is written and read as its two 32-bit halves; on
/// the VM and under dart2wasm, whose integers are 64 bits, [ByteData]'s own
/// accessors are used, as before.
///
/// Nimrod Talmon's split, from his web build (`glp_runtime/lib/wire/codec.dart`
/// at `549153f09`: `_jsNumbers`, `_setI64`, `_getI64`), taken as he wrote it
/// for the unsigned accessors the layer uses.  Read back, a value with the top
/// bit set is negative on every platform, as [ByteData.getUint64] gives it on
/// the VM, so a check for a value of 2^63 or more holds on each.
library;

import 'dart:typed_data';

/// Whether integers are JavaScript's numbers (the web's JavaScript build).
const bool _jsNumbers = identical(0, 0.0);

/// [ByteData.setUint64] of [value] at [at] in [data].
void writeUint64(ByteData data, int at, int value,
    [Endian endian = Endian.big]) {
  if (!_jsNumbers) return data.setUint64(at, value, endian);
  final lo = value % 4294967296, hi = (value - lo) ~/ 4294967296;
  final little = endian == Endian.little;
  data.setUint32(at + (little ? 0 : 4), lo, endian);
  data.setInt32(at + (little ? 4 : 0), hi, endian);
}

/// [ByteData.getUint64] at [at] in [data].
int readUint64(ByteData data, int at, [Endian endian = Endian.big]) {
  if (!_jsNumbers) return data.getUint64(at, endian);
  final little = endian == Endian.little;
  return data.getInt32(at + (little ? 4 : 0), endian) * 4294967296 +
      data.getUint32(at + (little ? 0 : 4), endian);
}
