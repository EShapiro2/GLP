"""Prints the program fixtures: each test/fixtures/programs/NAME.wat is
compiled to NAME.wasm, and the calls listed in CALLS are run under wasmtime,
the oracle, into NAME.json.  Run from packages/ (needs wasmtime)."""
import json
import wasmtime

CALLS = {
    'control': [
        ('fib', [[n] for n in range(0, 21)]),
        ('sum_to', [[0], [1], [10], [1000], [65535]]),
        ('classify', [[0], [1], [2], [3], [4], [-1], [1000]]),
        ('block_value', [[0], [1], [-5]]),
        ('apply', [[5, 0], [5, 1], [5, 2], [7, 3], [7, 4], [7, -1]]),
        ('byte_at', [[16], [17], [32], [0], [65535], [65536]]),
        ('store_load', [[0, 123456789012345], [1000, -1], [65525, 7], [65530, 7]]),
        ('load16s', [[0x12348765], [0x7FFF], [-1]]),
        ('sel', [[1, 2, 0], [1, 2, 1], [1, 2, -3]]),
        ('swap', [[1, 2], [-3, 4]]),
        ('multi_block', [[3], [-4]]),
        ('loop_param', [[1], [5], [100]]),
        ('nested_if', [[5], [50], [0], [-5]]),
        ('fill_copy', [[1], [255], [-1]]),
        ('oob', [[0], [65532], [65533], [-1]]),
        ('unreach', [[]]),
        ('seed', [[]]),
    ],
}

def run(name, calls):
    binary = wasmtime.wat2wasm(open(f'test/fixtures/programs/{name}.wat').read())
    open(f'test/fixtures/programs/{name}.wasm', 'wb').write(binary)
    engine = wasmtime.Engine()
    out = []
    for fn, arglists in calls:
        for args in arglists:
            store = wasmtime.Store(engine)
            inst = wasmtime.Instance(store, wasmtime.Module(engine, binary), [])
            try:
                r = inst.exports(store)[fn](store, *args)
                if r is None: r = []
                elif not isinstance(r, list): r = [r]
                out.append({'fn': fn, 'args': args, 'result': [str(x) for x in r]})
            except wasmtime.Trap:
                out.append({'fn': fn, 'args': args, 'trap': True})
    json.dump(out, open(f'test/fixtures/programs/{name}.json', 'w'), indent=0)
    print(name, len(out))

for n, c in CALLS.items():
    run(n, c)
