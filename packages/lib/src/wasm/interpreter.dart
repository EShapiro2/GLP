/// A deterministic interpreter of WebAssembly, written in Dart so that it
/// runs wherever the GLP virtual machine runs, phones included.
///
/// Every value is held as a Dart int: an i32 in the signed 32-bit range, an
/// i64 as itself, and an f32 or an f64 as its bit pattern.  Execution is
/// deterministic: NaN results are canonical (numeric.dart), memory grows only
/// up to a fixed limit, and every instruction executed spends one unit of
/// fuel, so that a computation that runs out of fuel runs out at the same
/// instruction on every device.
library;

import 'dart:typed_data';

import 'module.dart';
import 'numeric.dart';

/// A trap: the computation stops, with no result, on every device alike.
class WasmTrap implements Exception {
  final String message;
  WasmTrap(this.message);
  @override
  String toString() => 'WasmTrap: $message';
}

/// The trap raised when the fuel given to a call is spent.
class OutOfFuel extends WasmTrap {
  OutOfFuel() : super('out of fuel');
}

/// A function the host gives a module for one of its imports.
typedef HostFunction = List<int> Function(WasmInstance instance, List<int> args);

const int pageSize = 65536;

class WasmInstance {
  final WasmModule module;

  /// The most pages the memory may have, the smaller of the module's own
  /// maximum and the host's limit.
  final int maxPages;

  /// The deepest nesting of calls; deeper is a trap.
  final int maxCallDepth;

  Uint8List memory = Uint8List(0);
  ByteData _view = ByteData(0);
  final List<int> globals = [];
  final List<int?> table = [];
  late final List<bool> _dataDropped;
  late final List<bool> _elemDropped;
  final List<HostFunction> _hostFunctions = [];
  late final int _imported;

  /// The fuel left.
  int fuel = 0;

  /// The fuel spent by the last [invoke].
  int fuelUsed = 0;

  int _depth = 0;

  final Int64List _stack;
  int _sp = 0;

  WasmInstance._(this.module, this.maxPages, this.maxCallDepth, int stackSize)
    : _stack = Int64List(stackSize);

  /// Instantiates [module]: allocates its memory, globals and table, copies
  /// its active segments, and runs its start function with [fuel].
  static WasmInstance instantiate(
    WasmModule module, {
    Map<String, HostFunction> imports = const {},
    int maxPages = 256,
    int maxCallDepth = 1000,
    int stackSize = 1 << 16,
    int fuel = 100000000,
  }) {
    final memMax = module.memories.isEmpty
        ? 0
        : (module.memories.first.max == null
              ? maxPages
              : (module.memories.first.max! < maxPages ? module.memories.first.max! : maxPages));
    final inst = WasmInstance._(module, memMax, maxCallDepth, stackSize);
    for (final imp in module.imports) {
      if (imp.kind != 0) {
        throw WasmTrap('import ${imp.module}.${imp.name}: only functions may be imported');
      }
      final f = imports['${imp.module}.${imp.name}'];
      if (f == null) throw WasmTrap('unresolved import ${imp.module}.${imp.name}');
      inst._hostFunctions.add(f);
    }
    inst._imported = inst._hostFunctions.length;
    if (module.memories.length > 1) throw WasmTrap('more than one memory');
    if (module.memories.isNotEmpty) {
      final min = module.memories.first.min;
      if (min > memMax) throw WasmTrap('memory of $min pages exceeds the limit');
      inst.memory = Uint8List(min * pageSize);
      inst._view = ByteData.sublistView(inst.memory);
    }
    for (final g in module.globals) {
      inst.globals.add(inst._constExpr(g.init));
    }
    if (module.tables.length > 1) throw WasmTrap('more than one table');
    if (module.tables.isNotEmpty) {
      inst.table.addAll(List<int?>.filled(module.tables.first.min, null));
    }
    inst._dataDropped = List<bool>.filled(module.data.length, false);
    inst._elemDropped = List<bool>.filled(module.elements.length, false);
    for (var i = 0; i < module.elements.length; i++) {
      final e = module.elements[i];
      if (!e.active) continue;
      final off = u32(inst._constExpr(e.offset!));
      if (off + e.funcIndices.length > inst.table.length) {
        throw WasmTrap('element segment out of bounds');
      }
      for (var k = 0; k < e.funcIndices.length; k++) {
        inst.table[off + k] = e.funcIndices[k];
      }
      inst._elemDropped[i] = true;
    }
    for (var i = 0; i < module.data.length; i++) {
      final d = module.data[i];
      if (!d.active) continue;
      final off = u32(inst._constExpr(d.offset!));
      if (off + d.bytes.length > inst.memory.length) {
        throw WasmTrap('data segment out of bounds');
      }
      inst.memory.setRange(off, off + d.bytes.length, d.bytes);
      inst._dataDropped[i] = true;
    }
    if (module.start != null) {
      inst.fuel = fuel;
      inst._call(module.start!);
    }
    return inst;
  }

  int _constExpr(List<Instr> e) {
    if (e.length != 1) throw WasmTrap('constant expression');
    final ins = e.first;
    switch (ins.op) {
      case 0x41:
      case 0x42:
      case 0x43:
      case 0x44:
        return ins.a;
      case 0x23:
        return globals[ins.a];
      default:
        throw WasmTrap('constant expression');
    }
  }

  /// Calls the exported function [name] with [args], spending at most
  /// [fuel]; returns its results.  Values are as this library holds them:
  /// floats as their bits.
  List<int> invoke(String name, List<int> args, {int fuel = 100000000}) {
    final ex = module.export(name);
    if (ex == null || ex.kind != 0) throw WasmTrap('no exported function $name');
    final type = module.functionType(ex.index);
    if (args.length != type.params.length) {
      throw WasmTrap('$name takes ${type.params.length} arguments');
    }
    this.fuel = fuel;
    _sp = 0;
    _depth = 0;
    for (final a in args) {
      _stack[_sp++] = a;
    }
    try {
      _call(ex.index);
    } finally {
      fuelUsed = fuel - (this.fuel < 0 ? 0 : this.fuel);
    }
    final n = type.results.length;
    final out = List<int>.generate(n, (i) => _stack[_sp - n + i]);
    _sp -= n;
    return out;
  }

  // ------------------------------------------------------------- memory

  void _grow(int pages) {
    final m = Uint8List(pages * pageSize);
    m.setRange(0, memory.length, memory);
    memory = m;
    _view = ByteData.sublistView(memory);
  }

  int _ea(int base, int offset, int size) {
    final ea = u32(base) + offset;
    if (ea + size > memory.length) throw WasmTrap('out of bounds memory access');
    return ea;
  }

  // --------------------------------------------------------------- calls

  void _call(int index) {
    if (index < _imported) {
      final type = module.functionType(index);
      final n = type.params.length;
      final args = List<int>.generate(n, (i) => _stack[_sp - n + i]);
      _sp -= n;
      final res = _hostFunctions[index](this, args);
      if (res.length != type.results.length) {
        throw WasmTrap('host function returned the wrong number of results');
      }
      for (final r in res) {
        _push(r);
      }
      return;
    }
    if (++_depth > maxCallDepth) throw WasmTrap('call stack exhausted');
    final type = module.functionType(index);
    final body = module.bodies[index - _imported];
    final nParams = type.params.length;
    final base = _sp - nParams;
    final nLocals = body.locals.length;
    if (_sp + nLocals >= _stack.length) throw WasmTrap('value stack exhausted');
    for (var i = 0; i < nLocals; i++) {
      _stack[_sp++] = 0;
    }
    _run(body.code, base, type.results.length);
    _depth--;
  }

  void _push(int v) {
    if (_sp >= _stack.length) throw WasmTrap('value stack exhausted');
    _stack[_sp++] = v;
  }

  int _blockParams(int bt) => bt >= 0 ? module.types[bt].params.length : 0;
  int _blockResults(int bt) => bt >= 0 ? module.types[bt].results.length : (bt == -1 ? 0 : 1);

  /// Runs [code], whose locals start at [base]; on return the [nResults]
  /// results replace the frame on the stack.
  void _run(List<Instr> code, int base, int nResults) {
    final st = _stack;
    // Labels: height of the stack under the label's values, the arity of a
    // branch to it, the instruction a branch continues at, and whether it is
    // a loop.
    final lHeight = <int>[];
    final lArity = <int>[];
    final lTarget = <int>[];
    var pc = 0;
    final n = code.length;

    void branch(int depth) {
      final li = lHeight.length - 1 - depth;
      final arity = lArity[li];
      final h = lHeight[li];
      if (arity > 0) {
        for (var k = 0; k < arity; k++) {
          st[h + k] = st[_sp - arity + k];
        }
      }
      _sp = h + arity;
      pc = lTarget[li];
      if (pc >= 0) {
        // a loop: its label stays
        lHeight.length = li + 1;
        lArity.length = li + 1;
        lTarget.length = li + 1;
      } else {
        pc = -pc - 2; // the instruction after the block's end
        lHeight.length = li;
        lArity.length = li;
        lTarget.length = li;
      }
    }

    void ret() {
      for (var k = 0; k < nResults; k++) {
        st[base + k] = st[_sp - nResults + k];
      }
      _sp = base + nResults;
    }

    while (pc < n) {
      if (--fuel < 0) throw OutOfFuel();
      final ins = code[pc++];
      final op = ins.op;
      switch (op) {
        case 0x00:
          throw WasmTrap('unreachable');
        case 0x01:
          break;
        case 0x02: // block
          lHeight.add(_sp - _blockParams(ins.a));
          lArity.add(_blockResults(ins.a));
          lTarget.add(-(ins.endAt + 1) - 2);
          break;
        case 0x03: // loop
          lHeight.add(_sp - _blockParams(ins.a));
          lArity.add(_blockParams(ins.a));
          lTarget.add(pc);
          break;
        case 0x04: // if
          final c = st[--_sp];
          lHeight.add(_sp - _blockParams(ins.a));
          lArity.add(_blockResults(ins.a));
          lTarget.add(-(ins.endAt + 1) - 2);
          if (c == 0) {
            if (ins.elseAt >= 0) {
              pc = ins.elseAt + 1;
            } else {
              pc = ins.endAt; // the end pops the label
            }
          }
          break;
        case 0x05: // else, reached at the end of the then branch
          pc = ins.endAt;
          break;
        case 0x0B: // end
          if (lHeight.isEmpty) {
            ret();
            return;
          }
          lHeight.removeLast();
          lArity.removeLast();
          lTarget.removeLast();
          break;
        case 0x0C:
          branch(ins.a);
          break;
        case 0x0D:
          if (st[--_sp] != 0) branch(ins.a);
          break;
        case 0x0E:
          final i = u32(st[--_sp]);
          final ts = ins.targets!;
          branch(i < ts.length - 1 ? ts[i] : ts.last);
          break;
        case 0x0F:
          ret();
          return;
        case 0x10:
          _call(ins.a);
          break;
        case 0x11:
          final i = u32(st[--_sp]);
          if (i >= table.length) throw WasmTrap('undefined element');
          final f = table[i];
          if (f == null) throw WasmTrap('uninitialized element');
          final want = module.types[ins.a];
          final have = module.functionType(f);
          if (!_sameType(want, have)) throw WasmTrap('indirect call type mismatch');
          _call(f);
          break;
        case 0x1A:
          _sp--;
          break;
        case 0x1B:
          final c = st[--_sp];
          final b2 = st[--_sp];
          if (c == 0) st[_sp - 1] = b2;
          break;
        case 0x20:
          _push(st[base + ins.a]);
          break;
        case 0x21:
          st[base + ins.a] = st[--_sp];
          break;
        case 0x22:
          st[base + ins.a] = st[_sp - 1];
          break;
        case 0x23:
          _push(globals[ins.a]);
          break;
        case 0x24:
          globals[ins.a] = st[--_sp];
          break;
        // loads
        case 0x28:
          st[_sp - 1] = _view.getInt32(_ea(st[_sp - 1], ins.a, 4), Endian.little);
          break;
        case 0x29:
          st[_sp - 1] = _view.getInt64(_ea(st[_sp - 1], ins.a, 8), Endian.little);
          break;
        case 0x2A:
          st[_sp - 1] = _view.getUint32(_ea(st[_sp - 1], ins.a, 4), Endian.little);
          break;
        case 0x2B:
          st[_sp - 1] = _view.getInt64(_ea(st[_sp - 1], ins.a, 8), Endian.little);
          break;
        case 0x2C:
          st[_sp - 1] = _view.getInt8(_ea(st[_sp - 1], ins.a, 1));
          break;
        case 0x2D:
          st[_sp - 1] = _view.getUint8(_ea(st[_sp - 1], ins.a, 1));
          break;
        case 0x2E:
          st[_sp - 1] = _view.getInt16(_ea(st[_sp - 1], ins.a, 2), Endian.little);
          break;
        case 0x2F:
          st[_sp - 1] = _view.getUint16(_ea(st[_sp - 1], ins.a, 2), Endian.little);
          break;
        case 0x30:
          st[_sp - 1] = _view.getInt8(_ea(st[_sp - 1], ins.a, 1));
          break;
        case 0x31:
          st[_sp - 1] = _view.getUint8(_ea(st[_sp - 1], ins.a, 1));
          break;
        case 0x32:
          st[_sp - 1] = _view.getInt16(_ea(st[_sp - 1], ins.a, 2), Endian.little);
          break;
        case 0x33:
          st[_sp - 1] = _view.getUint16(_ea(st[_sp - 1], ins.a, 2), Endian.little);
          break;
        case 0x34:
          st[_sp - 1] = _view.getInt32(_ea(st[_sp - 1], ins.a, 4), Endian.little);
          break;
        case 0x35:
          st[_sp - 1] = _view.getUint32(_ea(st[_sp - 1], ins.a, 4), Endian.little);
          break;
        // stores
        case 0x36:
        case 0x38:
        case 0x3E:
          final v = st[--_sp];
          _view.setUint32(_ea(st[--_sp], ins.a, 4), v & 0xFFFFFFFF, Endian.little);
          break;
        case 0x37:
        case 0x39:
          final v = st[--_sp];
          _view.setInt64(_ea(st[--_sp], ins.a, 8), v, Endian.little);
          break;
        case 0x3A:
        case 0x3C:
          final v = st[--_sp];
          _view.setUint8(_ea(st[--_sp], ins.a, 1), v & 0xFF);
          break;
        case 0x3B:
        case 0x3D:
          final v = st[--_sp];
          _view.setUint16(_ea(st[--_sp], ins.a, 2), v & 0xFFFF, Endian.little);
          break;
        case 0x3F:
          _push(memory.length ~/ pageSize);
          break;
        case 0x40:
          final delta = u32(st[_sp - 1]);
          final old = memory.length ~/ pageSize;
          if (old + delta > maxPages) {
            st[_sp - 1] = -1;
          } else {
            if (delta > 0) _grow(old + delta);
            st[_sp - 1] = old;
          }
          break;
        case 0x41:
        case 0x42:
        case 0x43:
        case 0x44:
          _push(ins.a);
          break;
        case 0xFC08: // memory.init
          final len = u32(st[--_sp]);
          final src = u32(st[--_sp]);
          final dst = u32(st[--_sp]);
          final seg = _dataDropped[ins.a] ? Uint8List(0) : module.data[ins.a].bytes;
          if (src + len > seg.length || dst + len > memory.length) {
            throw WasmTrap('out of bounds memory access');
          }
          memory.setRange(dst, dst + len, seg, src);
          break;
        case 0xFC09: // data.drop
          _dataDropped[ins.a] = true;
          break;
        default:
          _numeric(op);
      }
    }
    ret();
  }

  bool _sameType(FuncType a, FuncType b) {
    if (a.params.length != b.params.length || a.results.length != b.results.length) {
      return false;
    }
    for (var i = 0; i < a.params.length; i++) {
      if (a.params[i] != b.params[i]) return false;
    }
    for (var i = 0; i < a.results.length; i++) {
      if (a.results[i] != b.results[i]) return false;
    }
    return true;
  }

  /// The numeric instructions, and the 0xFC-prefixed ones.
  void _numeric(int op) {
    final st = _stack;
    int pop() => st[--_sp];
    void un(int Function(int) f) => st[_sp - 1] = f(st[_sp - 1]);
    void bin(int Function(int, int) f) {
      final b = st[--_sp];
      st[_sp - 1] = f(st[_sp - 1], b);
    }

    int bool2(bool b) => b ? 1 : 0;
    double a32(int x) => f32Value(x);
    double a64(int x) => f64Value(x);

    try {
      switch (op) {
        // i32 comparisons
        case 0x45:
          return un((a) => bool2(a == 0));
        case 0x46:
          return bin((a, b) => bool2(a == b));
        case 0x47:
          return bin((a, b) => bool2(a != b));
        case 0x48:
          return bin((a, b) => bool2(a < b));
        case 0x49:
          return bin((a, b) => bool2(u32(a) < u32(b)));
        case 0x4A:
          return bin((a, b) => bool2(a > b));
        case 0x4B:
          return bin((a, b) => bool2(u32(a) > u32(b)));
        case 0x4C:
          return bin((a, b) => bool2(a <= b));
        case 0x4D:
          return bin((a, b) => bool2(u32(a) <= u32(b)));
        case 0x4E:
          return bin((a, b) => bool2(a >= b));
        case 0x4F:
          return bin((a, b) => bool2(u32(a) >= u32(b)));
        // i64 comparisons
        case 0x50:
          return un((a) => bool2(a == 0));
        case 0x51:
          return bin((a, b) => bool2(a == b));
        case 0x52:
          return bin((a, b) => bool2(a != b));
        case 0x53:
          return bin((a, b) => bool2(a < b));
        case 0x54:
          return bin((a, b) => bool2(ltU64(a, b)));
        case 0x55:
          return bin((a, b) => bool2(a > b));
        case 0x56:
          return bin((a, b) => bool2(ltU64(b, a)));
        case 0x57:
          return bin((a, b) => bool2(a <= b));
        case 0x58:
          return bin((a, b) => bool2(!ltU64(b, a)));
        case 0x59:
          return bin((a, b) => bool2(a >= b));
        case 0x5A:
          return bin((a, b) => bool2(!ltU64(a, b)));
        // f32 comparisons
        case 0x5B:
          return bin((a, b) => bool2(a32(a) == a32(b)));
        case 0x5C:
          return bin((a, b) => bool2(!(a32(a) == a32(b))));
        case 0x5D:
          return bin((a, b) => bool2(a32(a) < a32(b)));
        case 0x5E:
          return bin((a, b) => bool2(a32(a) > a32(b)));
        case 0x5F:
          return bin((a, b) => bool2(a32(a) <= a32(b)));
        case 0x60:
          return bin((a, b) => bool2(a32(a) >= a32(b)));
        // f64 comparisons
        case 0x61:
          return bin((a, b) => bool2(a64(a) == a64(b)));
        case 0x62:
          return bin((a, b) => bool2(!(a64(a) == a64(b))));
        case 0x63:
          return bin((a, b) => bool2(a64(a) < a64(b)));
        case 0x64:
          return bin((a, b) => bool2(a64(a) > a64(b)));
        case 0x65:
          return bin((a, b) => bool2(a64(a) <= a64(b)));
        case 0x66:
          return bin((a, b) => bool2(a64(a) >= a64(b)));
        // i32 arithmetic
        case 0x67:
          return un(clz32);
        case 0x68:
          return un(ctz32);
        case 0x69:
          return un(popcnt32);
        case 0x6A:
          return bin((a, b) => i32(a + b));
        case 0x6B:
          return bin((a, b) => i32(a - b));
        case 0x6C:
          return bin((a, b) => i32(a * b));
        case 0x6D:
          return bin((a, b) {
            if (b == 0) throw WasmTrap('integer divide by zero');
            if (a == -2147483648 && b == -1) throw WasmTrap('integer overflow');
            return i32(a ~/ b);
          });
        case 0x6E:
          return bin((a, b) {
            if (b == 0) throw WasmTrap('integer divide by zero');
            return i32(u32(a) ~/ u32(b));
          });
        case 0x6F:
          return bin((a, b) {
            if (b == 0) throw WasmTrap('integer divide by zero');
            return i32(a.remainder(b));
          });
        case 0x70:
          return bin((a, b) {
            if (b == 0) throw WasmTrap('integer divide by zero');
            return i32(u32(a).remainder(u32(b)));
          });
        case 0x71:
          return bin((a, b) => i32(a & b));
        case 0x72:
          return bin((a, b) => i32(a | b));
        case 0x73:
          return bin((a, b) => i32(a ^ b));
        case 0x74:
          return bin((a, b) => i32(a << (b & 31)));
        case 0x75:
          return bin((a, b) => i32(a >> (b & 31)));
        case 0x76:
          return bin((a, b) => i32(u32(a) >> (b & 31)));
        case 0x77:
          return bin(rotl32);
        case 0x78:
          return bin(rotr32);
        // i64 arithmetic
        case 0x79:
          return un(clz64);
        case 0x7A:
          return un(ctz64);
        case 0x7B:
          return un(popcnt64);
        case 0x7C:
          return bin((a, b) => a + b);
        case 0x7D:
          return bin((a, b) => a - b);
        case 0x7E:
          return bin((a, b) => a * b);
        case 0x7F:
          return bin((a, b) {
            if (b == 0) throw WasmTrap('integer divide by zero');
            if (a == -0x8000000000000000 && b == -1) {
              throw WasmTrap('integer overflow');
            }
            return a ~/ b;
          });
        case 0x80:
          return bin((a, b) {
            if (b == 0) throw WasmTrap('integer divide by zero');
            return divU64(a, b);
          });
        case 0x81:
          return bin((a, b) {
            if (b == 0) throw WasmTrap('integer divide by zero');
            if (b == -1) return 0;
            return a.remainder(b);
          });
        case 0x82:
          return bin((a, b) {
            if (b == 0) throw WasmTrap('integer divide by zero');
            return remU64(a, b);
          });
        case 0x83:
          return bin((a, b) => a & b);
        case 0x84:
          return bin((a, b) => a | b);
        case 0x85:
          return bin((a, b) => a ^ b);
        case 0x86:
          return bin((a, b) => a << (b & 63));
        case 0x87:
          return bin((a, b) => a >> (b & 63));
        case 0x88:
          return bin((a, b) => a >>> (b & 63));
        case 0x89:
          return bin(rotl64);
        case 0x8A:
          return bin(rotr64);
        // f32 arithmetic
        case 0x8B:
          return un(f32Abs);
        case 0x8C:
          return un(f32Neg);
        case 0x8D:
          return un((a) => f32Op(fCeil(a32(a))));
        case 0x8E:
          return un((a) => f32Op(fFloor(a32(a))));
        case 0x8F:
          return un((a) => f32Op(fTrunc(a32(a))));
        case 0x90:
          return un((a) => f32Op(fNearest(a32(a))));
        case 0x91:
          return un((a) => f32Op(fSqrt(a32(a))));
        case 0x92:
          return bin((a, b) => f32Op(a32(a) + a32(b)));
        case 0x93:
          return bin((a, b) => f32Op(a32(a) - a32(b)));
        case 0x94:
          return bin((a, b) => f32Op(a32(a) * a32(b)));
        case 0x95:
          return bin((a, b) => f32Op(a32(a) / a32(b)));
        case 0x96:
          return bin((a, b) => f32Op(fMin(a32(a), a32(b))));
        case 0x97:
          return bin((a, b) => f32Op(fMax(a32(a), a32(b))));
        case 0x98:
          return bin(f32Copysign);
        // f64 arithmetic
        case 0x99:
          return un(f64Abs);
        case 0x9A:
          return un(f64Neg);
        case 0x9B:
          return un((a) => f64Op(fCeil(a64(a))));
        case 0x9C:
          return un((a) => f64Op(fFloor(a64(a))));
        case 0x9D:
          return un((a) => f64Op(fTrunc(a64(a))));
        case 0x9E:
          return un((a) => f64Op(fNearest(a64(a))));
        case 0x9F:
          return un((a) => f64Op(fSqrt(a64(a))));
        case 0xA0:
          return bin((a, b) => f64Op(a64(a) + a64(b)));
        case 0xA1:
          return bin((a, b) => f64Op(a64(a) - a64(b)));
        case 0xA2:
          return bin((a, b) => f64Op(a64(a) * a64(b)));
        case 0xA3:
          return bin((a, b) => f64Op(a64(a) / a64(b)));
        case 0xA4:
          return bin((a, b) => f64Op(fMin(a64(a), a64(b))));
        case 0xA5:
          return bin((a, b) => f64Op(fMax(a64(a), a64(b))));
        case 0xA6:
          return bin(f64Copysign);
        // conversions
        case 0xA7:
          return un(i32);
        case 0xA8:
          return un((a) => truncS(a32(a), 32));
        case 0xA9:
          return un((a) => truncU(a32(a), 32));
        case 0xAA:
          return un((a) => truncS(a64(a), 32));
        case 0xAB:
          return un((a) => truncU(a64(a), 32));
        case 0xAC:
          return un((a) => a);
        case 0xAD:
          return un(u32);
        case 0xAE:
          return un((a) => truncS(a32(a), 64));
        case 0xAF:
          return un((a) => truncU(a32(a), 64));
        case 0xB0:
          return un((a) => truncS(a64(a), 64));
        case 0xB1:
          return un((a) => truncU(a64(a), 64));
        case 0xB2:
          return un((a) => f32Bits(a.toDouble()));
        case 0xB3:
          return un((a) => f32Bits(u32(a).toDouble()));
        case 0xB4:
          return un((a) => f32Bits(i64ToFloat32(a)));
        case 0xB5:
          return un((a) => f32Bits(u64ToFloat32(a)));
        case 0xB6:
          return un((a) => f32Op(a64(a)));
        case 0xB7:
          return un((a) => f64Bits(a.toDouble()));
        case 0xB8:
          return un((a) => f64Bits(u32(a).toDouble()));
        case 0xB9:
          return un((a) => f64Bits(a.toDouble()));
        case 0xBA:
          return un((a) => f64Bits(u64ToDouble(a)));
        case 0xBB:
          return un((a) => f64Op(a32(a)));
        case 0xBC:
          return un(i32);
        case 0xBD:
          return un((a) => a);
        case 0xBE:
          return un(u32);
        case 0xBF:
          return un((a) => a);
        // sign extension
        case 0xC0:
          return un((a) => a.toSigned(8));
        case 0xC1:
          return un((a) => a.toSigned(16));
        case 0xC2:
          return un((a) => a.toSigned(8));
        case 0xC3:
          return un((a) => a.toSigned(16));
        case 0xC4:
          return un((a) => a.toSigned(32));
        // saturating truncation
        case 0xFC00:
          return un((a) => truncSatS(a32(a), 32));
        case 0xFC01:
          return un((a) => truncSatU(a32(a), 32));
        case 0xFC02:
          return un((a) => truncSatS(a64(a), 32));
        case 0xFC03:
          return un((a) => truncSatU(a64(a), 32));
        case 0xFC04:
          return un((a) => truncSatS(a32(a), 64));
        case 0xFC05:
          return un((a) => truncSatU(a32(a), 64));
        case 0xFC06:
          return un((a) => truncSatS(a64(a), 64));
        case 0xFC07:
          return un((a) => truncSatU(a64(a), 64));
        // bulk memory
        case 0xFC0A:
          final len = u32(pop());
          final src = u32(pop());
          final dst = u32(pop());
          if (src + len > memory.length || dst + len > memory.length) {
            throw WasmTrap('out of bounds memory access');
          }
          memory.setRange(dst, dst + len, Uint8List.fromList(memory.sublist(src, src + len)));
          return;
        case 0xFC0B:
          final len = u32(pop());
          final val = pop() & 0xFF;
          final dst = u32(pop());
          if (dst + len > memory.length) throw WasmTrap('out of bounds memory access');
          memory.fillRange(dst, dst + len, val);
          return;
        default:
          throw WasmTrap('instruction 0x${op.toRadixString(16)} is not implemented');
      }
    } on TruncTrap catch (e) {
      throw WasmTrap(e.message);
    }
  }
}
