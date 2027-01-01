# packages --- GLP packages (GPM)

Packages give a GLP program what GLP itself should not hold: any math, and any
drawing.  The design is the tech report "GLP Package Manager" (Talmon, in
preparation); this directory is its implementation.

The GLP virtual machine has three channels: the screen, the network, and the
**package host**.  A package is one byte string named by its SHA-256 hash: a
manifest and its code.  There are three kinds:

| kind | shared? | written in | what it does |
|---|---|---|---|
| logic | shared: pinned by hash in the program's package map | WebAssembly | provides types of values and functions on them, deterministic and fuel-bounded |
| UI | personal: chosen in the person's UI style | WebAssembly | draws a value of one type, or a whole screen; turns taps into a value |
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
- `examples/` --- logic packages `tictactoe` and `chess` (its rules in
  `chess-rules`, shared with `chess-board`), `sinsq` (sin(x²)), `vectors` (a
  type as text); UI packages `standard-ui` (every screen of the Grassroots App
  and its mini-apps; built with the feature `grid` it is `grid-ui`),
  `chess-board`, `tictactoe-board` and `tens`; and `gpm-rt`, the Rust side of
  the ABI.

## Writing a package

The tech report's section "Writing a Package" is the guide; in short, with
`examples/tictactoe` and `examples/tictactoe-board` as the models:

1. `manifest.json`: name, version, kind (`logic` or `ui`), and for a logic
   package its `types` and `functions` (params and results), for a UI package
   what it `draws`, what it `picks` and the logic packages it `requires`.
2. A Rust `cdylib` using `gpm-rt`: export each function under its name (a UI
   package exports `ui_draw` and `ui_tap`, returning a display list or a tap's
   answer: `pick:V`, `sel:S`, `slot:K`).  Import nothing.
3. `cargo build --release --target wasm32-unknown-unknown`, then
   `dart run bin/gpm.dart pack manifest.json X.wasm X.gpkg` (prints the hash),
   `sign`, and `add STORE X.gpkg`.
4. Try it: `gpm call` for a logic function, `gpm draw` (to SVG) and `gpm tap`
   for a UI package; `gpm functions` prints the GLP functions file a contract
   uses, and `gpm map` the program's package map.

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
