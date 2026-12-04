import '../headless/headless_grassroots_network.dart';
import '../transport/browser_webrtc_engine.dart';

/// The browser profile of the networking layer (GNA implementation notes,
/// "The browser profile", Section `sec:impl-browser`; Dan, 2026-12-03:
/// "Rename it as a browser profile, not headless").
///
/// It is the headless profile's pure-Dart layer, [HeadlessGrassrootsNetwork],
/// which stays the profile of the servers and of the tests, with what a
/// browser runs fixed: its WAN sessions with its rendezvous servers over a
/// WebSocket to each ([WanCarrier.websocket]), and its sessions with peers
/// over WebRTC through the browser's own `RTCPeerConnection`
/// ([BrowserWebRtcEngine]); no UDP, no Bluetooth, no DNS-SD.  It has no server
/// address and no platform attestation, sending the statement that it has
/// none (GNA, Session Establishment).  Its libsodium is `sodium.js`, started
/// by its embedder and passed as [sodium].
///
/// Nothing else is its own: every function is the headless profile's.
class BrowserGrassrootsNetwork extends HeadlessGrassrootsNetwork {
  BrowserGrassrootsNetwork({
    required super.identity,
    required super.sodium,
    required super.outboundQueueStore,
    super.knownPeersStore,
    super.rendezvousUrl,
  }) : super(
          wanCarrier: WanCarrier.websocket,
          webRtcEngine: const BrowserWebRtcEngine(),
        );
}
