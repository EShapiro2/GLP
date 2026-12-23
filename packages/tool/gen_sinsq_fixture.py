"""Prints test/fixtures/programs/sinsq.json: the Rust example package
(examples/sinsq, built for wasm32-unknown-unknown and copied to
test/fixtures/programs/sinsq.wasm) run under wasmtime with NaN
canonicalization on, the deterministic profile's rule."""
import json, random, struct
import wasmtime

cfg = wasmtime.Config(); cfg.cranelift_nan_canonicalization = True
e = wasmtime.Engine(cfg); s = wasmtime.Store(e)
m = wasmtime.Module(e, open('test/fixtures/programs/sinsq.wasm', 'rb').read())
f = wasmtime.Instance(s, m, []).exports(s)['sinsq']
rng = random.Random(7)
xs = [0.0, -0.0, 1.0, 2.0, 0.5, 3.14159, 10.0, 100.0, 1e5, 1e10, float('inf'), float('nan'), -7.25] + \
     [rng.uniform(-50, 50) for _ in range(200)]
bits = lambda v: struct.unpack('<q', struct.pack('<d', v))[0]
out = []
for x in xs:
    r = f(s, x)
    out.append({'fn': 'sinsq', 'args': [str(bits(x))], 'result': [str(bits(r))]})
json.dump(out, open('test/fixtures/programs/sinsq.json', 'w'), indent=0)
print(len(out))
