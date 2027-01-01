/// A decoded WebAssembly module: the sections of the binary format that a
/// package may use, decoded into plain Dart values.
///
/// Decoding is the first of three steps (decode, check the profile,
/// instantiate).  It accepts the core binary format of WebAssembly 1.0 with
/// the extensions the profile admits (sign extension, saturating truncation,
/// bulk memory, multiple results); everything else is refused here, so that
/// nothing undecoded reaches the interpreter.
library;

import 'dart:convert';
import 'dart:typed_data';

/// A value type.
enum ValType { i32, i64, f32, f64, funcref, externref }

ValType valTypeOf(int b) {
  switch (b) {
    case 0x7F:
      return ValType.i32;
    case 0x7E:
      return ValType.i64;
    case 0x7D:
      return ValType.f32;
    case 0x7C:
      return ValType.f64;
    case 0x70:
      return ValType.funcref;
    case 0x6F:
      return ValType.externref;
    default:
      throw WasmDecodeError('unknown value type 0x${b.toRadixString(16)}');
  }
}

class WasmDecodeError implements Exception {
  final String message;
  WasmDecodeError(this.message);
  @override
  String toString() => 'WasmDecodeError: $message';
}

class FuncType {
  final List<ValType> params;
  final List<ValType> results;
  const FuncType(this.params, this.results);
  @override
  String toString() => '($params) -> ($results)';
}

class Import {
  final String module;
  final String name;

  /// 0 function, 1 table, 2 memory, 3 global.
  final int kind;

  /// For a function, its type index.
  final int typeIndex;
  const Import(this.module, this.name, this.kind, this.typeIndex);
}

class Limits {
  final int min;
  final int? max;
  const Limits(this.min, this.max);
}

class Global {
  final ValType type;
  final bool mutable;
  final List<Instr> init;
  const Global(this.type, this.mutable, this.init);
}

class Export {
  final String name;

  /// 0 function, 1 table, 2 memory, 3 global.
  final int kind;
  final int index;
  const Export(this.name, this.kind, this.index);
}

class ElemSegment {
  /// Active segments are copied into table 0 at instantiation.
  final bool active;
  final List<Instr>? offset;
  final List<int> funcIndices;
  const ElemSegment(this.active, this.offset, this.funcIndices);
}

class DataSegment {
  final bool active;
  final List<Instr>? offset;
  final Uint8List bytes;
  const DataSegment(this.active, this.offset, this.bytes);
}

/// One decoded instruction: its opcode, with 0xFC-prefixed opcodes as
/// 0xFC00 + the sub-opcode, and its immediates.
///
/// Structured control instructions carry the position of their matching
/// `else` and `end`, found once at decoding, so that the interpreter never
/// scans for them.
class Instr {
  final int op;

  /// The first immediate: an index, a constant's value (for floats, its
  /// bits), a memory offset, or a block's type index (-1 for no results,
  /// -2..-7 for a single value type).
  final int a;

  /// The second immediate: a memory alignment, or a table index.
  final int b;

  /// For `br_table`, its labels, the default last.
  final List<int>? targets;

  /// For `block`, `loop` and `if`: the index of the matching `else` (or -1)
  /// and `end`.
  int elseAt = -1;
  int endAt = -1;

  Instr(this.op, [this.a = 0, this.b = 0, this.targets]);
}

class FuncBody {
  final List<ValType> locals;
  final List<Instr> code;
  const FuncBody(this.locals, this.code);
}

class WasmModule {
  final List<FuncType> types = [];
  final List<Import> imports = [];

  /// The type index of each function defined in the module (imports not
  /// included).
  final List<int> functions = [];
  final List<Limits> tables = [];
  final List<Limits> memories = [];
  final List<Global> globals = [];
  final List<Export> exports = [];
  int? start;
  final List<ElemSegment> elements = [];
  final List<FuncBody> bodies = [];
  final List<DataSegment> data = [];

  /// The names of custom sections, which are otherwise ignored.
  final List<String> customSections = [];

  int get importedFunctionCount => imports.where((i) => i.kind == 0).length;

  /// The type of function [index], imports first.
  FuncType functionType(int index) {
    final imported = imports.where((i) => i.kind == 0).toList();
    if (index < imported.length) return types[imported[index].typeIndex];
    return types[functions[index - imported.length]];
  }

  Export? export(String name) {
    for (final e in exports) {
      if (e.name == name) return e;
    }
    return null;
  }

  static WasmModule decode(Uint8List bytes) => _Decoder(bytes).module();
}

class _Decoder {
  final Uint8List b;
  int p = 0;
  _Decoder(this.b);

  int byte() {
    if (p >= b.length) throw WasmDecodeError('unexpected end');
    return b[p++];
  }

  int u32() {
    var result = 0;
    var shift = 0;
    while (true) {
      final x = byte();
      result |= (x & 0x7F) << shift;
      if (x & 0x80 == 0) break;
      shift += 7;
      if (shift > 35) throw WasmDecodeError('LEB128 too long');
    }
    if (result > 0xFFFFFFFF) throw WasmDecodeError('u32 out of range');
    return result;
  }

  int sleb(int bits) {
    var result = 0;
    var shift = 0;
    int x;
    do {
      x = byte();
      if (shift < 64) result |= (x & 0x7F) << shift;
      shift += 7;
      if (shift > bits + 7) throw WasmDecodeError('LEB128 too long');
    } while (x & 0x80 != 0);
    if (shift < 64 && (x & 0x40) != 0) result |= -1 << shift;
    return bits == 32 ? result.toSigned(32) : result;
  }

  String name() {
    final n = u32();
    final s = utf8.decode(b.sublist(p, p + n));
    p += n;
    return s;
  }

  Limits limits() {
    final flag = byte();
    if (flag == 0) return Limits(u32(), null);
    if (flag == 1) {
      final min = u32();
      return Limits(min, u32());
    }
    throw WasmDecodeError('limits flag $flag (shared or 64-bit memories are not admitted)');
  }

  WasmModule module() {
    if (b.length < 8 || b[0] != 0 || b[1] != 0x61 || b[2] != 0x73 || b[3] != 0x6D) {
      throw WasmDecodeError('not a WebAssembly module');
    }
    if (b[4] != 1 || b[5] != 0 || b[6] != 0 || b[7] != 0) {
      throw WasmDecodeError('unsupported version');
    }
    p = 8;
    final m = WasmModule();
    while (p < b.length) {
      final id = byte();
      final size = u32();
      final end = p + size;
      switch (id) {
        case 0:
          m.customSections.add(name());
          p = end;
          break;
        case 1:
          for (var n = u32(); n > 0; n--) {
            if (byte() != 0x60) throw WasmDecodeError('bad function type');
            final params = List.generate(u32(), (_) => valTypeOf(byte()));
            final results = List.generate(u32(), (_) => valTypeOf(byte()));
            m.types.add(FuncType(params, results));
          }
          break;
        case 2:
          for (var n = u32(); n > 0; n--) {
            final mod = name();
            final nm = name();
            final kind = byte();
            var ti = 0;
            switch (kind) {
              case 0:
                ti = u32();
                break;
              case 1:
                valTypeOf(byte());
                limits();
                break;
              case 2:
                limits();
                break;
              case 3:
                valTypeOf(byte());
                byte();
                break;
              default:
                throw WasmDecodeError('import kind $kind');
            }
            m.imports.add(Import(mod, nm, kind, ti));
          }
          break;
        case 3:
          for (var n = u32(); n > 0; n--) {
            m.functions.add(u32());
          }
          break;
        case 4:
          for (var n = u32(); n > 0; n--) {
            final t = valTypeOf(byte());
            if (t != ValType.funcref) {
              throw WasmDecodeError('only tables of functions are admitted');
            }
            m.tables.add(limits());
          }
          break;
        case 5:
          for (var n = u32(); n > 0; n--) {
            m.memories.add(limits());
          }
          break;
        case 6:
          for (var n = u32(); n > 0; n--) {
            final t = valTypeOf(byte());
            final mut = byte() == 1;
            m.globals.add(Global(t, mut, expr()));
          }
          break;
        case 7:
          for (var n = u32(); n > 0; n--) {
            final nm = name();
            final kind = byte();
            m.exports.add(Export(nm, kind, u32()));
          }
          break;
        case 8:
          m.start = u32();
          break;
        case 9:
          for (var n = u32(); n > 0; n--) {
            m.elements.add(elem());
          }
          break;
        case 10:
          for (var n = u32(); n > 0; n--) {
            final size = u32();
            final bodyEnd = p + size;
            final locals = <ValType>[];
            for (var k = u32(); k > 0; k--) {
              final count = u32();
              final t = valTypeOf(byte());
              if (locals.length + count > 50000) {
                throw WasmDecodeError('too many locals');
              }
              for (var i = 0; i < count; i++) {
                locals.add(t);
              }
            }
            final code = instrs(bodyEnd);
            m.bodies.add(FuncBody(locals, code));
            p = bodyEnd;
          }
          break;
        case 11:
          for (var n = u32(); n > 0; n--) {
            final flag = u32();
            List<Instr>? off;
            bool active;
            if (flag == 0) {
              active = true;
              off = expr();
            } else if (flag == 1) {
              active = false;
            } else if (flag == 2) {
              if (u32() != 0) throw WasmDecodeError('memory index');
              active = true;
              off = expr();
            } else {
              throw WasmDecodeError('data segment flag $flag');
            }
            final len = u32();
            final bytes = Uint8List.fromList(b.sublist(p, p + len));
            p += len;
            m.data.add(DataSegment(active, off, bytes));
          }
          break;
        case 12:
          u32();
          break;
        default:
          throw WasmDecodeError('section $id is not admitted');
      }
      if (p != end) throw WasmDecodeError('section $id size mismatch');
    }
    if (m.functions.length != m.bodies.length) {
      throw WasmDecodeError('function and code sections disagree');
    }
    return m;
  }

  ElemSegment elem() {
    final flag = u32();
    switch (flag) {
      case 0:
        final off = expr();
        return ElemSegment(true, off, List.generate(u32(), (_) => u32()));
      case 1:
        if (byte() != 0) throw WasmDecodeError('element kind');
        return ElemSegment(false, null, List.generate(u32(), (_) => u32()));
      case 2:
        if (u32() != 0) throw WasmDecodeError('table index');
        final off = expr();
        if (byte() != 0) throw WasmDecodeError('element kind');
        return ElemSegment(true, off, List.generate(u32(), (_) => u32()));
      default:
        throw WasmDecodeError('element segment form $flag is not admitted');
    }
  }

  /// A constant expression, up to and including its `end`.
  List<Instr> expr() {
    final code = <Instr>[];
    while (true) {
      final op = byte();
      if (op == 0x0B) break;
      switch (op) {
        case 0x41:
          code.add(Instr(op, sleb(32)));
          break;
        case 0x42:
          code.add(Instr(op, sleb(64)));
          break;
        case 0x43:
          code.add(Instr(op, _f32bits()));
          break;
        case 0x44:
          code.add(Instr(op, _f64bits()));
          break;
        case 0x23:
          code.add(Instr(op, u32()));
          break;
        default:
          throw WasmDecodeError('constant expression op 0x${op.toRadixString(16)}');
      }
    }
    return code;
  }

  int _f32bits() {
    final v = b[p] | b[p + 1] << 8 | b[p + 2] << 16 | b[p + 3] << 24;
    p += 4;
    return v;
  }

  int _f64bits() {
    final bd = ByteData.sublistView(b, p, p + 8);
    p += 8;
    return bd.getInt64(0, Endian.little);
  }

  int blockType() {
    final x = b[p];
    if (x == 0x40) {
      p++;
      return -1;
    }
    if (x == 0x7F || x == 0x7E || x == 0x7D || x == 0x7C || x == 0x70 || x == 0x6F) {
      p++;
      return -2 - ValType.values.indexOf(valTypeOf(x));
    }
    final idx = sleb(33);
    if (idx < 0) throw WasmDecodeError('block type');
    return idx;
  }

  /// The instructions of a function body, up to [end], with each structured
  /// instruction linked to its `else` and `end`.
  List<Instr> instrs(int end) {
    final code = <Instr>[];
    final open = <int>[];
    while (p < end) {
      final op = byte();
      Instr ins;
      switch (op) {
        case 0x02:
        case 0x03:
        case 0x04:
          ins = Instr(op, blockType());
          open.add(code.length);
          break;
        case 0x05:
          ins = Instr(op);
          if (open.isEmpty) throw WasmDecodeError('else without if');
          code[open.last].elseAt = code.length;
          break;
        case 0x0B:
          ins = Instr(op);
          if (open.isNotEmpty) {
            final blk = code[open.removeLast()];
            blk.endAt = code.length;
            if (blk.elseAt >= 0) code[blk.elseAt].endAt = code.length;
          }
          break;
        case 0x0C:
        case 0x0D:
        case 0x10:
        case 0x20:
        case 0x21:
        case 0x22:
        case 0x23:
        case 0x24:
          ins = Instr(op, u32());
          break;
        case 0x0E:
          final n = u32();
          final ts = List.generate(n + 1, (_) => u32());
          ins = Instr(op, 0, 0, ts);
          break;
        case 0x11:
          final ti = u32();
          ins = Instr(op, ti, u32());
          break;
        case 0x1C:
          final n = u32();
          for (var i = 0; i < n; i++) {
            valTypeOf(byte());
          }
          ins = Instr(0x1B);
          break;
        case 0x3F:
        case 0x40:
          if (byte() != 0) throw WasmDecodeError('memory index');
          ins = Instr(op);
          break;
        case 0x41:
          ins = Instr(op, sleb(32));
          break;
        case 0x42:
          ins = Instr(op, sleb(64));
          break;
        case 0x43:
          ins = Instr(op, _f32bits());
          break;
        case 0x44:
          ins = Instr(op, _f64bits());
          break;
        case 0xFC:
          final sub = u32();
          if (sub <= 7) {
            ins = Instr(0xFC00 + sub);
          } else if (sub == 8) {
            final seg = u32();
            if (byte() != 0) throw WasmDecodeError('memory index');
            ins = Instr(0xFC08, seg);
          } else if (sub == 9) {
            ins = Instr(0xFC09, u32());
          } else if (sub == 10) {
            if (byte() != 0 || byte() != 0) throw WasmDecodeError('memory index');
            ins = Instr(0xFC0A);
          } else if (sub == 11) {
            if (byte() != 0) throw WasmDecodeError('memory index');
            ins = Instr(0xFC0B);
          } else {
            throw WasmDecodeError('instruction 0xFC $sub is not admitted');
          }
          break;
        default:
          if (op >= 0x28 && op <= 0x3E) {
            final align = u32();
            ins = Instr(op, u32(), align);
          } else if (op == 0x00 ||
              op == 0x01 ||
              op == 0x0F ||
              op == 0x1A ||
              op == 0x1B ||
              (op >= 0x45 && op <= 0xC4)) {
            ins = Instr(op);
          } else {
            throw WasmDecodeError('instruction 0x${op.toRadixString(16)} is not admitted');
          }
      }
      code.add(ins);
    }
    if (open.isNotEmpty) throw WasmDecodeError('unterminated block');
    return code;
  }
}
