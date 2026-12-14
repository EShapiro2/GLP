"""Prints modules that decode but must not validate, as test/fixtures/invalid/*.wasm,
each assembled by wasmtime's wat2wasm with validation off where it would refuse.
Hand-assembled binaries stand where the text format cannot say the fault."""
import os

def leb(n):
    out = bytearray()
    while True:
        b = n & 0x7F; n >>= 7
        if n: out.append(b | 0x80)
        else: out.append(b); return bytes(out)

def module(types, funcs, bodies, extra=b''):
    def sec(i, payload): return bytes([i]) + leb(len(payload)) + payload
    t = leb(len(types)) + b''.join(b'\x60' + leb(len(p)) + bytes(p) + leb(len(r)) + bytes(r) for p, r in types)
    f = leb(len(funcs)) + b''.join(leb(x) for x in funcs)
    c = leb(len(bodies)) + b''.join(leb(len(b)) + b for b in bodies)
    return b'\0asm\x01\0\0\0' + sec(1, t) + sec(3, f) + extra + sec(10, c)

I32, I64 = 0x7F, 0x7E
cases = {
    # i32.add on an i64 and an i32
    'type_mismatch': module([([], [I32])], [0], [b'\x00\x42\x01\x41\x01\x6a\x0b']),
    # leaves two values where one is due
    'extra_value': module([([], [I32])], [0], [b'\x00\x41\x01\x41\x02\x0b']),
    # local.get 3 with no locals
    'local_index': module([([], [I32])], [0], [b'\x00\x20\x03\x0b']),
    # call 5 with one function
    'call_index': module([([], [])], [0], [b'\x00\x10\x05\x0b']),
    # br 2 inside the function block
    'label_index': module([([], [])], [0], [b'\x00\x0c\x02\x0b']),
    # i32.load with no memory
    'no_memory': module([([], [I32])], [0], [b'\x00\x41\x00\x28\x02\x00\x0b']),
    # pops from an empty stack
    'underflow': module([([], [I32])], [0], [b'\x00\x6a\x0b']),
}
os.makedirs('test/fixtures/invalid', exist_ok=True)
for k, v in cases.items():
    open(f'test/fixtures/invalid/{k}.wasm', 'wb').write(v)
print(len(cases))
