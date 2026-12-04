/// What the core's library exports in place of `libsodium_loader.dart` where
/// `dart:ffi` is not, as in a browser: nothing.  A browser has no native
/// library to open; its libsodium is `sodium.js`, which its embedder starts
/// and passes to the layer (GNA implementation notes, "The browser profile").
///
/// The two web compilers refuse `dart:ffi` outright (plan 4 Task 2's run in
/// Chrome: dart2wasm "'dart:ffi' can't be imported when compiling to Wasm",
/// dart2js "Dart library 'dart:ffi' is not available on this platform"), so
/// the loader is exported everywhere but where `dart:js_interop` is, and its
/// VM users, within and beyond `networking/`, import the library as before.
library;
