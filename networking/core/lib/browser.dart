/// The networking layer in a browser: the browser profile and the browser's
/// WebRTC engine (GNA implementation notes, "The browser profile").
///
/// A browser program imports this library beside
/// `grassroots_networking_core.dart`; a VM program never does, since it
/// imports `package:web` and `dart:js_interop`.
library;

export 'src/browser/browser_grassroots_network.dart';
export 'src/transport/browser_webrtc_engine.dart';
