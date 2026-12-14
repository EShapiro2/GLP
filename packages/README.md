# packages --- GLP packages (GPM)

Packages give a GLP program what GLP itself should not hold: any math, and any
drawing.  The design is the tech report "GLP Package Manager" (Talmon, in
preparation); this directory is its implementation.

The GLP virtual machine has three channels: the screen, the network, and the
**package host**.  A package is one byte string named by its SHA-256 hash: a
manifest and its code.  There are three kinds:

| kind | shared? | written in | what it does |
|---|---|---|---|
| type | shared: pinned by hash in the program's package map | WebAssembly or GLP | provides kinds of values and functions on them, deterministic and fuel-bounded |
| view | personal: chosen in the person's UI style | WebAssembly | draws a value of one kind; turns taps into a value |
| helper | personal | WebAssembly | computes for its person alone (later: with a GPU or a model runtime the person grants) |

No package imports anything.  A logic package computes the same bits on every
device: the interpreter here is deterministic (canonical NaN, memory growth to
a fixed limit, one unit of fuel per instruction), and every call runs in a
fresh instance.  A UI package returns a display list; the host draws it.  Packages
never reach the network: all communication between people stays in GLP, and a
remote computation is another person's agent running the same package by hash.

## Layout

- `lib/src/wasm/` --- the WebAssembly decoder, validator and interpreter
  (WebAssembly 1.0 with sign extension, saturating truncation, bulk memory
  and multiple values; no SIMD, threads or 64-bit memory).
- `lib/src/manifest.dart`, `package.dart`, `release.dart` --- the manifest, the
  package file (`GPKG`), and a developer's signed release (Ed25519).
- `lib/src/store.dart`, `package_map.dart`, `resolve.dart` --- the content-addressed
  store, the program's package map (core version and pinned hashes), and minimal
  version selection.
- `lib/src/profile.dart`, `host.dart`, `ui.dart` --- what a package of each
  kind must export (the ABI), the host that calls logic packages, and the host
  of UI packages.
- `bin/gpm.dart` --- the command line (`dart run bin/gpm.dart` for its usage).
- `examples/` --- `sinsq` (sin(x²) in Rust), `vectors` (a kind as text),
  `chess` (Chess-functions.glp as a GLP logic package), `chess-board` (a view),
  and `gpm-rt`, the Rust side of the ABI.

## Tests

```bash
cd packages && dart pub get && dart test
```

The interpreter is tested against wasmtime, with NaN canonicalization on, as
the oracle: `tool/gen_numeric_fixtures.py` and `tool/gen_program_fixtures.py`
print the fixtures (Python `wasmtime`).  `tool/build_examples.sh` builds the
Rust examples into `test/fixtures/packages/` (`--check` compares).
`tool/demo.sh` runs the whole story: pack, sign, receive, map, call, draw,
tap, and the chess move checked by GLP.
