"""Prints the numeric fixtures of the WebAssembly interpreter's tests.

Every numeric instruction of the profile is wrapped in an exported function
whose parameters and results are integers (a float passes as its bits), and
run under wasmtime with NaN canonicalization on, as the oracle; the module and
the expected results go to test/fixtures/numeric.wasm and numeric.json.

Run from packages/: python3 tool/gen_numeric_fixtures.py (needs wasmtime).
"""
import json
import random
import struct

import wasmtime

I = {'i32': 'i32', 'i64': 'i64', 'f32': 'i32', 'f64': 'i64'}

def wrap_in(t, k):
    g = f'local.get {k}'
    return g + {'f32': ' f32.reinterpret_i32', 'f64': ' f64.reinterpret_i64'}.get(t, '')

def wrap_out(t):
    return {'f32': ' i32.reinterpret_f32', 'f64': ' i64.reinterpret_f64'}.get(t, '')

OPS = []
for t in ('i32', 'i64'):
    for o in ('clz', 'ctz', 'popcnt', 'extend8_s', 'extend16_s'):
        OPS.append((f'{t}.{o}', [t], t))
    OPS.append((f'{t}.eqz', [t], 'i32'))
    for o in ('add sub mul div_s div_u rem_s rem_u and or xor shl shr_s shr_u rotl rotr').split():
        OPS.append((f'{t}.{o}', [t, t], t))
    for o in ('eq ne lt_s lt_u gt_s gt_u le_s le_u ge_s ge_u').split():
        OPS.append((f'{t}.{o}', [t, t], 'i32'))
OPS.append(('i64.extend32_s', ['i64'], 'i64'))
for t in ('f32', 'f64'):
    for o in ('abs neg ceil floor trunc nearest sqrt').split():
        OPS.append((f'{t}.{o}', [t], t))
    for o in ('add sub mul div min max copysign').split():
        OPS.append((f'{t}.{o}', [t, t], t))
    for o in ('eq ne lt gt le ge').split():
        OPS.append((f'{t}.{o}', [t, t], 'i32'))
CONV = [
    ('i32.wrap_i64', 'i64', 'i32'),
    ('i32.trunc_f32_s', 'f32', 'i32'), ('i32.trunc_f32_u', 'f32', 'i32'),
    ('i32.trunc_f64_s', 'f64', 'i32'), ('i32.trunc_f64_u', 'f64', 'i32'),
    ('i64.extend_i32_s', 'i32', 'i64'), ('i64.extend_i32_u', 'i32', 'i64'),
    ('i64.trunc_f32_s', 'f32', 'i64'), ('i64.trunc_f32_u', 'f32', 'i64'),
    ('i64.trunc_f64_s', 'f64', 'i64'), ('i64.trunc_f64_u', 'f64', 'i64'),
    ('f32.convert_i32_s', 'i32', 'f32'), ('f32.convert_i32_u', 'i32', 'f32'),
    ('f32.convert_i64_s', 'i64', 'f32'), ('f32.convert_i64_u', 'i64', 'f32'),
    ('f32.demote_f64', 'f64', 'f32'),
    ('f64.convert_i32_s', 'i32', 'f64'), ('f64.convert_i32_u', 'i32', 'f64'),
    ('f64.convert_i64_s', 'i64', 'f64'), ('f64.convert_i64_u', 'i64', 'f64'),
    ('f64.promote_f32', 'f32', 'f64'),
    ('i32.reinterpret_f32', 'f32', 'i32'), ('i64.reinterpret_f64', 'f64', 'i64'),
    ('f32.reinterpret_i32', 'i32', 'f32'), ('f64.reinterpret_i64', 'i64', 'f64'),
]
for d in ('i32', 'i64'):
    for s in ('f32', 'f64'):
        for sg in ('s', 'u'):
            CONV.append((f'{d}.trunc_sat_{s}_{sg}', s, d))
for name, a, r in CONV:
    OPS.append((name, [a], r))

def wat():
    out = ['(module']
    for name, params, res in OPS:
        ps = ' '.join(I[p] for p in params)
        body = ' '.join(wrap_in(p, k) for k, p in enumerate(params))
        # a reinterpret of a raw parameter would be undone by the wrapper
        if name in ('i32.reinterpret_f32', 'i64.reinterpret_f64'):
            body = f'local.get 0 {"f32.reinterpret_i32" if params[0]=="f32" else "f64.reinterpret_i64"}'
        out.append(f'  (func (export "{name}") (param {ps}) (result {I[res]}) {body} {name}{wrap_out(res)})')
    out.append(')')
    return '\n'.join(out)

def s32(x): return struct.unpack('<i', struct.pack('<I', x & 0xFFFFFFFF))[0]
def s64(x): return struct.unpack('<q', struct.pack('<Q', x & 0xFFFFFFFFFFFFFFFF))[0]
def fb32(v): return s32(struct.unpack('<I', struct.pack('<f', v))[0])
def fb64(v): return s64(struct.unpack('<Q', struct.pack('<d', v))[0])

rng = random.Random(20261213)
I32 = [0, 1, -1, 2, 31, 32, 33, 0x7FFFFFFF, -0x80000000, 0x12345678, -7, 7, 255, 256, 65535]
I64 = [0, 1, -1, 2, 63, 64, 65, 0x7FFFFFFFFFFFFFFF, -0x8000000000000000, 0x123456789ABCDEF0,
       -7, 7, 0xFFFFFFFF, 1 << 32, (1 << 53) + 1, -(1 << 53) - 1, (1 << 63) - 1025, 1 << 62]
FV = [0.0, -0.0, 1.0, -1.0, 0.5, -0.5, 1.5, 2.5, -2.5, 3.5, 0.49999999999999994, 1e10, -1e10,
      3e9, -3e9, 4294967295.0, 4294967296.0, 2147483647.0, 2147483648.0, -2147483648.0, -2147483649.0,
      9.2233720368547758e18, 1.8446744073709552e19, -9.2233720368547758e18, 1e-40, 1e300, -1e300,
      float('inf'), float('-inf'), float('nan'), 3.4028234663852886e38, 1.401298464324817e-45, 0.1, 1/3]
F32 = [fb32(v) if abs(v) < 3.5e38 or v != v or abs(v) == float('inf') else fb32(float('inf')) for v in FV] + [
    0x7FC00001, -0x00400001 & 0xFFFFFFFF, 0x7F800001, 0xFFC00000 - (1 << 32)]
F32 = [s32(x) for x in F32]
F64 = [fb64(v) for v in FV] + [s64(0x7FF8000000000001), s64(0xFFF8000000000000), s64(0x7FF0000000000001)]

def rand(t):
    if t == 'i32': return rng.choice(I32) if rng.random() < .5 else s32(rng.getrandbits(32))
    if t == 'i64': return rng.choice(I64) if rng.random() < .5 else s64(rng.getrandbits(64))
    if t == 'f32':
        if rng.random() < .5: return rng.choice(F32)
        return fb32(struct.unpack('<f', struct.pack('<f', rng.uniform(-1e6, 1e6)))[0])
    if rng.random() < .5: return rng.choice(F64)
    return fb64(rng.choice([rng.uniform(-1e6, 1e6), rng.uniform(-1e20, 1e20), rng.uniform(-3, 3)]))

def main():
    cfg = wasmtime.Config()
    cfg.cranelift_nan_canonicalization = True
    engine = wasmtime.Engine(cfg)
    store = wasmtime.Store(engine)
    binary = wasmtime.wat2wasm(wat())
    module = wasmtime.Module(engine, binary)
    inst = wasmtime.Instance(store, module, [])
    ex = inst.exports(store)
    cases = []
    for name, params, res in OPS:
        for _ in range(60):
            args = [rand(p) for p in params]
            try:
                r = ex[name](store, *args)
                cases.append({'op': name, 'args': [str(a) for a in args], 'result': str(r)})
            except wasmtime.Trap as e:
                cases.append({'op': name, 'args': [str(a) for a in args], 'trap': True})
    open('test/fixtures/numeric.wasm', 'wb').write(binary)
    json.dump({'oracle': 'wasmtime ' + wasmtime.__version__ if hasattr(wasmtime, '__version__') else 'wasmtime',
               'cases': cases}, open('test/fixtures/numeric.json', 'w'), indent=0)
    print(len(OPS), 'ops', len(cases), 'cases')

main()
