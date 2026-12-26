/// The numeric operations of WebAssembly, on values as the interpreter holds
/// them: an i32 as a Dart int in the signed 32-bit range, an i64 as a Dart
/// int, and an f32 or an f64 as its bit pattern (an int), so that a NaN's
/// bits are never lost or changed by the host.
///
/// Every arithmetic operation that yields a NaN yields the canonical NaN, as
/// the deterministic profile of WebAssembly 3.0 requires; operations that only
/// move bits (abs, neg, copysign, reinterpret, load, store) keep them.
library;

import 'dart:math' as math;
import 'dart:typed_data';

final ByteData _bd = ByteData(8);

const int canonicalNaN32 = 0x7FC00000;
const int canonicalNaN64 = 0x7FF8000000000000;

const int _minInt64 = -0x8000000000000000;

int i32(int x) => x.toSigned(32);
int u32(int x) => x & 0xFFFFFFFF;

double f32Value(int bits) {
  _bd.setUint32(0, bits & 0xFFFFFFFF);
  return _bd.getFloat32(0);
}

int f32Bits(double v) {
  if (v.isNaN) return canonicalNaN32;
  _bd.setFloat32(0, v);
  return _bd.getUint32(0);
}

double f64Value(int bits) {
  _bd.setInt64(0, bits);
  return _bd.getFloat64(0);
}

int f64Bits(double v) {
  if (v.isNaN) return canonicalNaN64;
  _bd.setFloat64(0, v);
  return _bd.getInt64(0);
}

/// The bits of [v] kept exactly, NaN payload included (for moves only).
int f64RawBits(double v) {
  _bd.setFloat64(0, v);
  return _bd.getInt64(0);
}

// ---------------------------------------------------------------- integers

bool ltU64(int a, int b) => (a ^ _minInt64) < (b ^ _minInt64);

BigInt toU64Big(int x) => BigInt.from(x).toUnsigned(64);

int clz32(int x) {
  var u = u32(x);
  if (u == 0) return 32;
  var n = 0;
  while (u & 0x80000000 == 0) {
    n++;
    u <<= 1;
  }
  return n;
}

int ctz32(int x) {
  var u = u32(x);
  if (u == 0) return 32;
  var n = 0;
  while (u & 1 == 0) {
    n++;
    u >>= 1;
  }
  return n;
}

int popcnt32(int x) {
  var u = u32(x);
  var n = 0;
  while (u != 0) {
    n += u & 1;
    u >>= 1;
  }
  return n;
}

int clz64(int x) {
  if (x == 0) return 64;
  var n = 0;
  var u = x;
  while (u >= 0) {
    n++;
    u <<= 1;
  }
  return n;
}

int ctz64(int x) {
  if (x == 0) return 64;
  var n = 0;
  var u = x;
  while (u & 1 == 0) {
    n++;
    u = u >>> 1;
  }
  return n;
}

int popcnt64(int x) {
  var n = 0;
  var u = x;
  while (u != 0) {
    n += u & 1;
    u = u >>> 1;
  }
  return n;
}

int rotl32(int x, int k) {
  final u = u32(x);
  final s = k & 31;
  return i32(((u << s) | (u >> ((32 - s) & 31))) & 0xFFFFFFFF);
}

int rotr32(int x, int k) {
  final u = u32(x);
  final s = k & 31;
  return i32(((u >> s) | (u << ((32 - s) & 31))) & 0xFFFFFFFF);
}

int rotl64(int x, int k) {
  final s = k & 63;
  if (s == 0) return x;
  return (x << s) | (x >>> (64 - s));
}

int rotr64(int x, int k) {
  final s = k & 63;
  if (s == 0) return x;
  return (x >>> s) | (x << (64 - s));
}

int divU64(int a, int b) {
  if (a >= 0 && b > 0) return a ~/ b;
  return (toU64Big(a) ~/ toU64Big(b)).toSigned(64).toInt();
}

int remU64(int a, int b) {
  if (a >= 0 && b > 0) return a.remainder(b);
  return (toU64Big(a).remainder(toU64Big(b))).toSigned(64).toInt();
}

// ------------------------------------------------------------------ floats

/// The f64 result of an arithmetic operation, NaN canonical.
int f64Op(double v) => f64Bits(v);

/// The f32 result of an arithmetic operation on f32 operands computed in
/// double precision: exact for +, -, *, / and sqrt, since a double holds more
/// than twice the precision of a float and so rounds once correctly.
int f32Op(double v) => f32Bits(v);

double _zeroSignOf(double r, double x) {
  if (r == 0.0) return x.isNegative ? -0.0 : 0.0;
  return r;
}

double fCeil(double x) {
  if (x.isNaN || x.isInfinite) return x;
  return _zeroSignOf(x.ceilToDouble(), x);
}

double fFloor(double x) {
  if (x.isNaN || x.isInfinite) return x;
  return _zeroSignOf(x.floorToDouble(), x);
}

double fTrunc(double x) {
  if (x.isNaN || x.isInfinite) return x;
  return _zeroSignOf(x.truncateToDouble(), x);
}

/// Round to nearest, ties to even.
double fNearest(double x) {
  if (x.isNaN || x.isInfinite) return x;
  final f = x.floorToDouble();
  final d = x - f;
  double r;
  if (d < 0.5) {
    r = f;
  } else if (d > 0.5) {
    r = f + 1.0;
  } else {
    r = (f / 2.0).floorToDouble() * 2.0 == f ? f : f + 1.0;
  }
  return _zeroSignOf(r, x);
}

double fMin(double a, double b) {
  if (a.isNaN || b.isNaN) return double.nan;
  if (a == 0.0 && b == 0.0) return (a.isNegative || b.isNegative) ? -0.0 : 0.0;
  return a < b ? a : b;
}

double fMax(double a, double b) {
  if (a.isNaN || b.isNaN) return double.nan;
  if (a == 0.0 && b == 0.0) return (a.isNegative && b.isNegative) ? -0.0 : 0.0;
  return a > b ? a : b;
}

double fSqrt(double x) => math.sqrt(x);

// bit-level f32 and f64 moves
int f32Abs(int bits) => bits & 0x7FFFFFFF;
int f32Neg(int bits) => (bits ^ 0x80000000) & 0xFFFFFFFF;
int f32Copysign(int a, int b) => (a & 0x7FFFFFFF) | (b & 0x80000000);
int f64Abs(int bits) => bits & 0x7FFFFFFFFFFFFFFF;
int f64Neg(int bits) => bits ^ _minInt64;
int f64Copysign(int a, int b) => (a & 0x7FFFFFFFFFFFFFFF) | (b & _minInt64);

// ------------------------------------------------------------- conversions

class TruncTrap implements Exception {
  final String message;
  TruncTrap(this.message);
}

/// Truncate [x] toward zero to a signed integer of [bits] bits, trapping
/// on a NaN or a value out of range.
int truncS(double x, int bits) {
  if (x.isNaN) throw TruncTrap('invalid conversion to integer');
  final t = x.truncateToDouble();
  if (bits == 32) {
    if (t < -2147483648.0 || t > 2147483647.0) {
      throw TruncTrap('integer overflow');
    }
    return t.toInt();
  }
  if (t < -9223372036854775808.0 || t >= 9223372036854775808.0) {
    throw TruncTrap('integer overflow');
  }
  return t.toInt();
}

int truncU(double x, int bits) {
  if (x.isNaN) throw TruncTrap('invalid conversion to integer');
  final t = x.truncateToDouble();
  if (bits == 32) {
    if (t <= -1.0 || t >= 4294967296.0) throw TruncTrap('integer overflow');
    return i32(t.toInt());
  }
  if (t <= -1.0 || t >= 18446744073709551616.0) {
    throw TruncTrap('integer overflow');
  }
  if (t < 9223372036854775808.0) return t.toInt();
  return BigInt.from(t).toSigned(64).toInt();
}

int truncSatS(double x, int bits) {
  if (x.isNaN) return 0;
  final t = x.truncateToDouble();
  if (bits == 32) {
    if (t < -2147483648.0) return -2147483648;
    if (t > 2147483647.0) return 2147483647;
    return t.toInt();
  }
  if (t < -9223372036854775808.0) return _minInt64;
  if (t >= 9223372036854775808.0) return 0x7FFFFFFFFFFFFFFF;
  return t.toInt();
}

int truncSatU(double x, int bits) {
  if (x.isNaN) return 0;
  final t = x.truncateToDouble();
  if (t <= -1.0) return 0;
  if (bits == 32) {
    if (t >= 4294967296.0) return -1;
    return i32(t.toInt());
  }
  if (t >= 18446744073709551616.0) return -1;
  if (t < 9223372036854775808.0) return t.toInt();
  return BigInt.from(t).toSigned(64).toInt();
}

/// The f64 nearest the unsigned 64-bit integer [x].
double u64ToDouble(int x) {
  if (x >= 0) return x.toDouble();
  return _bigToDouble(toU64Big(x));
}

/// The f64 nearest [v], ties to even.
double _bigToDouble(BigInt v) => _roundBig(v, 53, 1023);

/// The f32 nearest the signed 64-bit integer [x], rounded once.
double i64ToFloat32(int x) {
  if (x.abs() < (1 << 53) && x != _minInt64) return f32Value(f32Bits(x.toDouble()));
  return _roundBig(BigInt.from(x), 24, 127);
}

/// The f32 nearest the unsigned 64-bit integer [x], rounded once.
double u64ToFloat32(int x) {
  if (x >= 0 && x < (1 << 53)) return f32Value(f32Bits(x.toDouble()));
  return _roundBig(toU64Big(x), 24, 127);
}

/// [v] rounded to [precision] significant bits, ties to even, as a double;
/// [v] is an integer far below the overflow of the format.
double _roundBig(BigInt v, int precision, int maxExp) {
  if (v == BigInt.zero) return 0.0;
  final neg = v.isNegative;
  var m = v.abs();
  final len = m.bitLength;
  if (len <= precision) {
    final d = m.toDouble();
    return neg ? -d : d;
  }
  final shift = len - precision;
  final kept = m >> shift;
  final rest = m - (kept << shift);
  final half = BigInt.one << (shift - 1);
  var r = kept;
  if (rest > half || (rest == half && kept.isOdd)) r = kept + BigInt.one;
  // r * 2^shift is exact in double since r has at most precision+1 bits.
  final d = r.toDouble() * math.pow(2.0, shift);
  return neg ? -d : d;
}
