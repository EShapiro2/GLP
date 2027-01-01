/// Validation of a decoded module, by the algorithm of the WebAssembly
/// specification's appendix: every function body is type-checked against its
/// operand stack and its control stack, and every index is checked against
/// what it refers to.  A module that passes cannot make the interpreter read
/// a local, a global, a function, a type or a label that is not there.
library;

import 'module.dart';

class WasmValidationError implements Exception {
  final String message;
  WasmValidationError(this.message);
  @override
  String toString() => 'WasmValidationError: $message';
}

const _i32 = ValType.i32;
const _i64 = ValType.i64;
const _f32 = ValType.f32;
const _f64 = ValType.f64;

/// The operand and result types of each numeric instruction, by opcode.
final Map<int, (List<ValType>, List<ValType>)> _numeric = () {
  final m = <int, (List<ValType>, List<ValType>)>{};
  void put(int op, List<ValType> a, List<ValType> r) => m[op] = (a, r);
  put(0x45, [_i32], [_i32]);
  for (var op = 0x46; op <= 0x4F; op++) {
    put(op, [_i32, _i32], [_i32]);
  }
  put(0x50, [_i64], [_i32]);
  for (var op = 0x51; op <= 0x5A; op++) {
    put(op, [_i64, _i64], [_i32]);
  }
  for (var op = 0x5B; op <= 0x60; op++) {
    put(op, [_f32, _f32], [_i32]);
  }
  for (var op = 0x61; op <= 0x66; op++) {
    put(op, [_f64, _f64], [_i32]);
  }
  for (var op = 0x67; op <= 0x69; op++) {
    put(op, [_i32], [_i32]);
  }
  for (var op = 0x6A; op <= 0x78; op++) {
    put(op, [_i32, _i32], [_i32]);
  }
  for (var op = 0x79; op <= 0x7B; op++) {
    put(op, [_i64], [_i64]);
  }
  for (var op = 0x7C; op <= 0x8A; op++) {
    put(op, [_i64, _i64], [_i64]);
  }
  for (var op = 0x8B; op <= 0x91; op++) {
    put(op, [_f32], [_f32]);
  }
  for (var op = 0x92; op <= 0x98; op++) {
    put(op, [_f32, _f32], [_f32]);
  }
  for (var op = 0x99; op <= 0x9F; op++) {
    put(op, [_f64], [_f64]);
  }
  for (var op = 0xA0; op <= 0xA6; op++) {
    put(op, [_f64, _f64], [_f64]);
  }
  final conv = <int, (ValType, ValType)>{
    0xA7: (_i64, _i32),
    0xA8: (_f32, _i32),
    0xA9: (_f32, _i32),
    0xAA: (_f64, _i32),
    0xAB: (_f64, _i32),
    0xAC: (_i32, _i64),
    0xAD: (_i32, _i64),
    0xAE: (_f32, _i64),
    0xAF: (_f32, _i64),
    0xB0: (_f64, _i64),
    0xB1: (_f64, _i64),
    0xB2: (_i32, _f32),
    0xB3: (_i32, _f32),
    0xB4: (_i64, _f32),
    0xB5: (_i64, _f32),
    0xB6: (_f64, _f32),
    0xB7: (_i32, _f64),
    0xB8: (_i32, _f64),
    0xB9: (_i64, _f64),
    0xBA: (_i64, _f64),
    0xBB: (_f32, _f64),
    0xBC: (_f32, _i32),
    0xBD: (_f64, _i64),
    0xBE: (_i32, _f32),
    0xBF: (_i64, _f64),
    0xC0: (_i32, _i32),
    0xC1: (_i32, _i32),
    0xC2: (_i64, _i64),
    0xC3: (_i64, _i64),
    0xC4: (_i64, _i64),
    0xFC00: (_f32, _i32),
    0xFC01: (_f32, _i32),
    0xFC02: (_f64, _i32),
    0xFC03: (_f64, _i32),
    0xFC04: (_f32, _i64),
    0xFC05: (_f32, _i64),
    0xFC06: (_f64, _i64),
    0xFC07: (_f64, _i64),
  };
  conv.forEach((op, t) => put(op, [t.$1], [t.$2]));
  return m;
}();

/// Load and store instructions: the value type, and the width in bytes
/// (which bounds the alignment).
final Map<int, (ValType, int)> _loads = {
  0x28: (_i32, 4),
  0x29: (_i64, 8),
  0x2A: (_f32, 4),
  0x2B: (_f64, 8),
  0x2C: (_i32, 1),
  0x2D: (_i32, 1),
  0x2E: (_i32, 2),
  0x2F: (_i32, 2),
  0x30: (_i64, 1),
  0x31: (_i64, 1),
  0x32: (_i64, 2),
  0x33: (_i64, 2),
  0x34: (_i64, 4),
  0x35: (_i64, 4),
};
final Map<int, (ValType, int)> _stores = {
  0x36: (_i32, 4),
  0x37: (_i64, 8),
  0x38: (_f32, 4),
  0x39: (_f64, 8),
  0x3A: (_i32, 1),
  0x3B: (_i32, 2),
  0x3C: (_i64, 1),
  0x3D: (_i64, 2),
  0x3E: (_i64, 4),
};

class _Ctrl {
  final int op;
  final List<ValType> start;
  final List<ValType> end;
  final int height;
  bool unreachable = false;
  _Ctrl(this.op, this.start, this.end, this.height);
  List<ValType> get labelTypes => op == 0x03 ? start : end;
}

/// Validates [m]; throws [WasmValidationError] on the first fault.
void validate(WasmModule m) {
  void fail(String s) => throw WasmValidationError(s);
  final nFuncs = m.importedFunctionCount + m.functions.length;
  for (final i in m.imports) {
    if (i.kind == 0 && i.typeIndex >= m.types.length) fail('import type index');
  }
  for (final t in m.functions) {
    if (t >= m.types.length) fail('function type index');
  }
  if (m.tables.length > 1) fail('more than one table');
  if (m.memories.length > 1) fail('more than one memory');
  for (final l in [...m.tables, ...m.memories]) {
    if (l.max != null && l.max! < l.min) fail('limits: max below min');
  }
  for (final l in m.memories) {
    if (l.min > 65536 || (l.max ?? 0) > 65536) fail('memory larger than 4 GiB');
  }
  final globalTypes = <(ValType, bool)>[];
  void constExpr(List<Instr> e, ValType want) {
    if (e.length != 1) fail('constant expression');
    final ins = e.first;
    final t = switch (ins.op) {
      0x41 => _i32,
      0x42 => _i64,
      0x43 => _f32,
      0x44 => _f64,
      0x23 => ins.a < globalTypes.length && !globalTypes[ins.a].$2 ? globalTypes[ins.a].$1 : null,
      _ => null,
    };
    if (t != want) fail('constant expression type');
  }

  for (final g in m.globals) {
    constExpr(g.init, g.type);
    globalTypes.add((g.type, g.mutable));
  }
  final names = <String>{};
  for (final e in m.exports) {
    if (!names.add(e.name)) fail('duplicate export ${e.name}');
    final limit = switch (e.kind) {
      0 => nFuncs,
      1 => m.tables.length,
      2 => m.memories.length,
      3 => m.globals.length,
      _ => 0,
    };
    if (e.index >= limit) fail('export ${e.name} index');
  }
  if (m.start != null) {
    if (m.start! >= nFuncs) fail('start index');
    final t = m.functionType(m.start!);
    if (t.params.isNotEmpty || t.results.isNotEmpty) fail('start type');
  }
  for (final e in m.elements) {
    if (e.active) {
      if (m.tables.isEmpty) fail('element segment without a table');
      constExpr(e.offset!, _i32);
    }
    for (final f in e.funcIndices) {
      if (f >= nFuncs) fail('element function index');
    }
  }
  for (final d in m.data) {
    if (d.active) {
      if (m.memories.isEmpty) fail('data segment without a memory');
      constExpr(d.offset!, _i32);
    }
  }

  for (var fi = 0; fi < m.functions.length; fi++) {
    final type = m.types[m.functions[fi]];
    final body = m.bodies[fi];
    _validateBody(m, type, [...type.params, ...body.locals], body.code, globalTypes, nFuncs, fail);
  }
}

void _validateBody(
  WasmModule m,
  FuncType type,
  List<ValType> locals,
  List<Instr> code,
  List<(ValType, bool)> globals,
  int nFuncs,
  void Function(String) fail,
) {
  // The operand stack holds value types; null is the unknown type of
  // unreachable code.
  final vals = <ValType?>[];
  final ctrls = <_Ctrl>[];

  void push(ValType? t) => vals.add(t);
  ValType? pop() {
    final c = ctrls.last;
    if (vals.length == c.height) {
      if (c.unreachable) return null;
      fail('operand stack underflow');
    }
    return vals.removeLast();
  }

  ValType? popT(ValType? want) {
    final t = pop();
    if (t != null && want != null && t != want) fail('type mismatch: $want expected, $t found');
    return t ?? want;
  }

  void pushAll(List<ValType> ts) => ts.forEach(push);
  void popAll(List<ValType> ts) {
    for (var i = ts.length - 1; i >= 0; i--) {
      popT(ts[i]);
    }
  }

  void pushCtrl(int op, List<ValType> a, List<ValType> r) {
    ctrls.add(_Ctrl(op, a, r, vals.length));
    pushAll(a);
  }

  _Ctrl popCtrl() {
    if (ctrls.isEmpty) fail('control stack underflow');
    final c = ctrls.last;
    popAll(c.end);
    if (vals.length != c.height) fail('values remain at the end of a block');
    ctrls.removeLast();
    return c;
  }

  void unreachable() {
    vals.length = ctrls.last.height;
    ctrls.last.unreachable = true;
  }

  (List<ValType>, List<ValType>) blockType(int bt) {
    if (bt == -1) return (const [], const []);
    if (bt <= -2) return (const [], [ValType.values[-2 - bt]]);
    if (bt >= m.types.length) fail('block type index');
    final t = m.types[bt];
    return (t.params, t.results);
  }

  _Ctrl label(int depth) {
    if (depth >= ctrls.length) fail('label index');
    return ctrls[ctrls.length - 1 - depth];
  }

  void needMemory() {
    if (m.memories.isEmpty) fail('memory instruction without a memory');
  }

  pushCtrl(0x02, const [], type.results);
  for (final ins in code) {
    if (ctrls.isEmpty) fail('code after the end of the function');
    final op = ins.op;
    switch (op) {
      case 0x00:
        unreachable();
        break;
      case 0x01:
        break;
      case 0x02:
      case 0x03:
        final (a, r) = blockType(ins.a);
        popAll(a);
        pushCtrl(op, a, r);
        break;
      case 0x04:
        final (a, r) = blockType(ins.a);
        popT(_i32);
        popAll(a);
        pushCtrl(op, a, r);
        break;
      case 0x05:
        final c = popCtrl();
        if (c.op != 0x04) fail('else without if');
        pushCtrl(0x05, c.start, c.end);
        break;
      case 0x0B:
        final c = popCtrl();
        if (c.op == 0x04 && !_sameList(c.start, c.end)) {
          fail('if without else must leave what it takes');
        }
        pushAll(c.end);
        break;
      case 0x0C:
        popAll(label(ins.a).labelTypes);
        unreachable();
        break;
      case 0x0D:
        popT(_i32);
        final ts = label(ins.a).labelTypes;
        popAll(ts);
        pushAll(ts);
        break;
      case 0x0E:
        popT(_i32);
        final ts = ins.targets!;
        final arity = label(ts.last).labelTypes.length;
        for (final t in ts) {
          final lt = label(t).labelTypes;
          if (lt.length != arity) fail('br_table arity');
          final saved = List<ValType?>.of(vals);
          popAll(lt);
          vals
            ..clear()
            ..addAll(saved);
        }
        popAll(label(ts.last).labelTypes);
        unreachable();
        break;
      case 0x0F:
        popAll(type.results);
        unreachable();
        break;
      case 0x10:
        if (ins.a >= nFuncs) fail('function index');
        final t = m.functionType(ins.a);
        popAll(t.params);
        pushAll(t.results);
        break;
      case 0x11:
        if (m.tables.isEmpty || ins.b != 0) fail('call_indirect without a table');
        if (ins.a >= m.types.length) fail('type index');
        popT(_i32);
        final t = m.types[ins.a];
        popAll(t.params);
        pushAll(t.results);
        break;
      case 0x1A:
        pop();
        break;
      case 0x1B:
        popT(_i32);
        final t1 = pop();
        final t2 = pop();
        if (t1 != null && t2 != null && t1 != t2) fail('select of two types');
        if ((t1 ?? t2) == ValType.funcref || (t1 ?? t2) == ValType.externref) {
          fail('untyped select of references');
        }
        push(t1 ?? t2);
        break;
      case 0x20:
        if (ins.a >= locals.length) fail('local index');
        push(locals[ins.a]);
        break;
      case 0x21:
        if (ins.a >= locals.length) fail('local index');
        popT(locals[ins.a]);
        break;
      case 0x22:
        if (ins.a >= locals.length) fail('local index');
        popT(locals[ins.a]);
        push(locals[ins.a]);
        break;
      case 0x23:
        if (ins.a >= globals.length) fail('global index');
        push(globals[ins.a].$1);
        break;
      case 0x24:
        if (ins.a >= globals.length) fail('global index');
        if (!globals[ins.a].$2) fail('global.set of an immutable global');
        popT(globals[ins.a].$1);
        break;
      case 0x3F:
        needMemory();
        push(_i32);
        break;
      case 0x40:
        needMemory();
        popT(_i32);
        push(_i32);
        break;
      case 0x41:
        push(_i32);
        break;
      case 0x42:
        push(_i64);
        break;
      case 0x43:
        push(_f32);
        break;
      case 0x44:
        push(_f64);
        break;
      case 0xFC08:
        needMemory();
        if (ins.a >= m.data.length) fail('data index');
        popAll(const [_i32, _i32, _i32]);
        break;
      case 0xFC09:
        if (ins.a >= m.data.length) fail('data index');
        break;
      case 0xFC0A:
      case 0xFC0B:
        needMemory();
        popAll(const [_i32, _i32, _i32]);
        break;
      default:
        final ld = _loads[op];
        if (ld != null) {
          needMemory();
          if ((1 << ins.b) > ld.$2) fail('alignment larger than the access');
          popT(_i32);
          push(ld.$1);
          break;
        }
        final sd = _stores[op];
        if (sd != null) {
          needMemory();
          if ((1 << ins.b) > sd.$2) fail('alignment larger than the access');
          popT(sd.$1);
          popT(_i32);
          break;
        }
        final sig = _numeric[op];
        if (sig == null) fail('instruction 0x${op.toRadixString(16)}');
        popAll(sig!.$1);
        pushAll(sig.$2);
    }
  }
  if (ctrls.isNotEmpty) fail('function body does not end');
}

bool _sameList(List<ValType> a, List<ValType> b) {
  if (a.length != b.length) return false;
  for (var i = 0; i < a.length; i++) {
    if (a[i] != b[i]) return false;
  }
  return true;
}
