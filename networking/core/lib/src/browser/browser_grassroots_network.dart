import '../headless/headless_grassroots_network.dart';
import '../transport/browser_webrtc_engine.dart';
import '../transport/webrtc_engine.dart';
import '../transport/webrtc_lan.dart';

/// The browser profile of the networking layer (GNA implementation notes,
/// "The browser profile", Section `sec:impl-browser`; Dan, 2026-12-03:
/// "Rename it as a browser profile, not headless").
///
/// It is the headless profile's pure-Dart layer, [HeadlessGrassrootsNetwork],
/// which stays the profile of the servers and of the tests, with what a
/// browser runs fixed: its WAN sessions with its rendezvous servers over a
/// WebSocket to each ([WanCarrier.websocket]), and its sessions with peers
/// over WebRTC through the browser's own `RTCPeerConnection`
/// ([BrowserWebRtcEngine]); no UDP, no Bluetooth, no DNS-SD.  A WebRTC
/// session is the LAN's where its selected pair joins the two sides' own
/// addresses on one local network, which the profile, unable to read its own
/// interfaces, tells by the other side's address alone ([isLanWebRtcPair],
/// [isLocalNetworkAddress]; GNA, Section "Browsers" and the implementation
/// notes); it discovers nobody, so a LAN session is with a peer whose card
/// GLP swapped, as every session of a browser is, but one the layer restores
/// itself: the profile whose WAN rides WebSockets rings, at each heartbeat
/// tick, every known peer it has held a WebRTC session with and holds no
/// WebRTC connection to, through a rendezvous server's layer, and the two
/// swap fresh cards there (GNA Section 4.2, "Re-signalling a browser's
/// path"; Implementation Notes, "The re-signal"; decision 51).  It has no
/// server address and no platform attestation, sending the statement that it has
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
          webRtcIsLan: _browserIsLan,
        );
}

/// The browser profile's test of a selected pair: the LAN's where the other
/// side's address is a `.local` name, withheld, or local by
/// [isLocalNetworkAddress].
bool _browserIsLan(WebRtcSelectedPair pair) =>
    isLanWebRtcPair(pair, isLocal: isLocalNetworkAddress);
