/// libsodium for the browser tests: `sodium.js`, which the page loads
/// (template.html.tpl), started.
library;

import 'dart:js_interop';

import 'package:sodium/sodium.js.dart' as sodium_js;
import 'package:sodium/sodium_sumo.dart' show SodiumSumo;

/// `sodium.js`, loaded by the page (test/browser/template.html.tpl) before
/// the test, and its `ready`, which resolves once libsodium has started.
@JS('sodium')
external JSObject get _sodiumJs;

extension type _SodiumReady(JSObject _) implements JSObject {
  external JSPromise<JSAny?> get ready;
}

/// libsodium in a browser: `sodium.js`, once ready (GNA implementation notes,
/// "The browser profile": "Its libsodium is sodium.js").  Started through
/// `package:sodium`'s JS entry, `sodium.js.dart`, by name: its
/// `sodium_sumo.dart` chooses the JS initializer by `dart.library.js`, which
/// dart2wasm does not define, and there throws "The current platform does
/// support neither dart:ffi nor dart:js" (plan 4 Task 2's run in Chrome).
Future<SodiumSumo> browserSodium() async {
  await _SodiumReady(_sodiumJs).ready.toDart;
  return sodium_js.SodiumSumoInit.initFromSodiumJS(
      () => _sodiumJs as sodium_js.LibSodiumJS);
}
