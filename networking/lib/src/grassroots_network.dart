import 'dart:async';
import 'dart:io';
import 'package:connectivity_plus/connectivity_plus.dart';
import 'package:flutter/foundation.dart';
import 'package:grassroots_bluetooth_layer/grassroots_bluetooth_layer.dart'
    show GrassrootsBluetooth;
import 'package:redux/redux.dart';
import 'package:sodium_libs/sodium_libs_sumo.dart';
import 'package:uuid/uuid.dart';
import 'ble/permission_handler.dart';
import 'platform/transport_foreground_service.dart';
import 'package:grassroots_networking_core/src/signaling/signaling_codec.dart';
import 'package:grassroots_networking_core/src/transport/address_utils.dart';
import 'package:grassroots_networking_core/src/transport/ip_address.dart';
import 'package:grassroots_networking_core/src/transport/ip_address_io.dart';
import 'package:grassroots_networking_core/src/transport/local_network.dart';
import 'package:grassroots_networking_core/src/places/place_registry.dart';
import 'transport/ble_transport_service.dart';
import 'transport/connection_service.dart';
import 'transport/flutter_webrtc_engine.dart';
import 'package:grassroots_networking_core/src/transport/hole_punch_service.dart';
import 'transport/lan_discovery_service.dart';
import 'package:grassroots_networking_core/src/transport/udp_transport_service.dart';
import 'package:grassroots_networking_core/src/transport/webrtc_carrier.dart';
import 'package:grassroots_networking_core/src/transport/webrtc_engine.dart';
import 'package:grassroots_networking_core/src/transport/webrtc_lan.dart';
import 'package:grassroots_networking_core/src/models/identity.dart';
import 'package:grassroots_networking_core/src/models/peer.dart';
import 'package:grassroots_networking_core/src/models/packet.dart';
import 'package:grassroots_networking_core/src/models/rendezvous_server.dart';
import 'package:grassroots_networking_core/src/models/underlay.dart';
import 'package:grassroots_networking_core/src/models/underlay_api.dart';
import 'package:grassroots_networking_core/src/paths/path_order.dart';
import 'package:grassroots_networking_core/src/paths/path_record.dart';
import 'package:grassroots_networking_core/src/paths/path_scores.dart';
import 'package:grassroots_networking_core/src/protocol/protocol_handler.dart';
import 'package:grassroots_networking_core/src/protocol/fragment_handler.dart';
import 'package:grassroots_networking_core/src/protocol/message_transport.dart';
import 'package:grassroots_networking_core/src/protocol/outbound_queue_store.dart';
import 'package:grassroots_networking_core/src/routing/message_router.dart';
import 'package:grassroots_networking_core/src/session/application.dart';
import 'package:grassroots_networking_core/src/session/noise_session_manager.dart';
import 'package:grassroots_networking_core/src/session/platform_attestation.dart';
import 'package:grassroots_networking_core/src/store/store.dart';
import 'package:grassroots_networking_core/src/transport/transport_service.dart';
import 'store/outbound_queue_preferences.dart';

/// Configuration for Grassroots transport
class GrassrootsNetworkConfig {
  /// Whether to auto-connect to discovered peers
  final bool autoConnect;

  /// Whether to start scanning/advertising on init
  final bool autoStart;

  /// Scan duration (null for continuous)
  final Duration? scanDuration;

  /// Interval for sending periodic ANNOUNCE packets
  final Duration announceInterval;

  /// Interval for periodic BLE scanning (to discover new devices)
  final Duration scanInterval;

  const GrassrootsNetworkConfig({
    this.autoConnect = true,
    this.autoStart = true,
    this.scanDuration,
    this.announceInterval = const Duration(seconds: 10),
    this.scanInterval = const Duration(seconds: 10),
  });
}

/// The outcome of one delivery attempt ([GrassrootsNetwork._trySendMessageNow]).
enum _SendOutcome {
  /// Settled on a link.
  sent,

  /// Tried on every link the peer was reachable over, and the tries ran out
  /// on each: shown failed, and held in the queue.
  triesRanOut,

  /// No link to the peer to try: held in the queue.
  noPath,
}

class _QueuedOutboundMessage {
  final String messageId;
  final Uint8List recipientPubkey;
  final Uint8List payload;
  final DateTime queuedAt;
  final int attempts;

  _QueuedOutboundMessage({
    required this.messageId,
    required Uint8List recipientPubkey,
    required Uint8List payload,
    DateTime? queuedAt,
    this.attempts = 0,
  })  : recipientPubkey = Uint8List.fromList(recipientPubkey),
        payload = Uint8List.fromList(payload),
        queuedAt = queuedAt ?? DateTime.now();

  String get recipientPubkeyHex =>
      GrassrootsNetwork._pubkeyToHex(recipientPubkey);

  _QueuedOutboundMessage incrementAttempts() => _QueuedOutboundMessage(
        messageId: messageId,
        recipientPubkey: recipientPubkey,
        payload: payload,
        queuedAt: queuedAt,
        attempts: attempts + 1,
      );
}

/// Actions that mirror a known peer's live UDP address (peers slice, which
/// is not persisted) into the known-peers slice (which is), so the last-known
/// address survives an app restart and can seed reconnection — the hydration
/// path re-associates it on startup.
///
/// One action per known peer whose live address differs from the stored one.
/// A peer with no live address produces nothing: the stored address is the
/// peer's last known location and is never cleared unilaterally (only an
/// explicit peer report may clear it).
@visibleForTesting
List<KnownPeerAddressUpdatedAction> computeKnownPeerAddressMirrorActions({
  required KnownPeersState knownPeers,
  required PeersState peers,
}) {
  final actions = <KnownPeerAddressUpdatedAction>[];
  for (final entry in knownPeers.known.entries) {
    final peer = peers.getPeerByPubkeyHex(entry.key);
    final address = peer?.udpAddress;
    if (address == null || address.isEmpty) continue;
    if (address == entry.value) continue;
    actions.add(KnownPeerAddressUpdatedAction(
      pubkeyHex: entry.key,
      udpAddress: address,
    ));
  }
  return actions;
}

/// Peers whose session on the IP [underlay] — [Underlay.lan] or
/// [Underlay.wan] — has a path standing ([connectedPubkeys]) and has been
/// silent past [staleThreshold] by that session's own clock
/// ([PeerState.lastSeenOn]): "A peer silent for two consecutive intervals is
/// stale on that underlay, independently per underlay" (spec §ANNOUNCE and
/// Liveness, Heartbeat). Traffic on the peer's other sessions does not count.
///
/// Opening a path is not traffic from the peer: a path ages from the later
/// of the peer's last traffic on [underlay] and the time it opened,
/// [pathOpenedAt] by the peer's key, so a path that has carried nothing
/// since it opened goes stale once [staleThreshold] has passed since then.
@visibleForTesting
Set<String> computeStaleIpPeerPubkeys({
  required Iterable<PeerState> peers,
  required Underlay underlay,
  required Set<String> connectedPubkeys,
  required Duration staleThreshold,
  Map<String, DateTime> pathOpenedAt = const {},
  DateTime? now,
}) {
  assert(underlay != Underlay.pan, 'an IP session is on the LAN or the WAN');
  final evaluationTime = now ?? DateTime.now();
  final stale = <String>{};

  for (final peer in peers) {
    if (!connectedPubkeys.contains(peer.pubkeyHex)) continue;
    final seen = peer.lastSeenOn(underlay);
    final opened = pathOpenedAt[peer.pubkeyHex];
    final lastSeen = seen == null
        ? opened
        : (opened != null && opened.isAfter(seen) ? opened : seen);
    if (lastSeen == null) continue;

    if (evaluationTime.difference(lastSeen) > staleThreshold) {
      stale.add(peer.pubkeyHex);
    }
  }

  return stale;
}

/// Peers whose `bleCentralDeviceId` / `blePeripheralDeviceId` is still set but
/// who haven't surfaced any BLE traffic (ANNOUNCE, message, ACK, RSSI poll)
/// within [staleThreshold]. The BLE transport plugin is supposed to emit a
/// disconnect when a path drops, but in practice that signal is brittle: a
/// path that drifts through `failed` / `subscribed` (status-133 storms, GATT
/// reinit churn) without a clean `ready → dropped` transition never fires
/// `_emitDisconnect`. This sweep is the safety net — applies equally to
/// friends and strangers, so the UI's "Connected Peers" list stops showing
/// peers we have no live BLE link to.
@visibleForTesting
Set<String> computeStaleBlePeerPubkeys({
  required Iterable<PeerState> peers,
  required Duration staleThreshold,
  DateTime? now,
}) {
  final evaluationTime = now ?? DateTime.now();
  final stale = <String>{};

  for (final peer in peers) {
    if (!peer.hasBleConnection) continue;
    final lastBleSeen = peer.lastBleSeen;
    // Without a `lastBleSeen` timestamp we can't say anything. Treat as
    // fresh — the very next ANNOUNCE will populate the field, and any
    // explicit disconnect from the transport will clear the device-id
    // before this sweep matters.
    if (lastBleSeen == null) continue;

    if (evaluationTime.difference(lastBleSeen) > staleThreshold) {
      stale.add(peer.pubkeyHex);
    }
  }

  return stale;
}

/// What a GATT leg dialled to a recognized presence runs (GNA §3.3;
/// Implementation Notes, "Dual-role BLE", decision 50).
@visibleForTesting
enum RecognizedLegContact {
  /// The leg carries the pair's live PAN session, joined by the in-session
  /// ANNOUNCE, and runs no handshake.
  joinPanSession,

  /// The leg runs the IK handshake with the key its token names, as a first
  /// leg does.
  ikHandshake,
}

/// Whether a GATT leg dialled to a recognized presence joins the pair's PAN
/// session or runs IK: "A leg opened to a peer with which a PAN session is
/// live carries that session" (GNA Implementation Notes, "Dual-role BLE",
/// decision 50), so a leg joins only a session held and live, one whose
/// staleness clock ([panSessionLastSeen], [PeerState.lastBleSeen], which
/// "counts any traffic authenticated under the session", GNA §2.5, Role per
/// underlay) has run no longer than [staleThreshold], two heartbeat
/// intervals: "A peer silent for two consecutive intervals is stale on that
/// underlay" (GNA §2.5, Heartbeat).  A session held with no traffic on
/// record, its legs gone and its clock cleared, is not live either.  Any
/// other leg runs IK as a first leg does, as does one whose join fell back.
/// A session held for hours and joined by ANNOUNCE ran no handshake and no
/// attestation (Grassroots-Audit #271, finding 2).
@visibleForTesting
RecognizedLegContact recognizedLegContact({
  required bool panSessionHeld,
  required DateTime? panSessionLastSeen,
  required bool joinFellBack,
  required Duration staleThreshold,
  DateTime? now,
}) {
  final live = panSessionHeld &&
      isSessionClockLive(panSessionLastSeen, staleThreshold, now: now);
  if (live && !joinFellBack) {
    return RecognizedLegContact.joinPanSession;
  }
  return RecognizedLegContact.ikHandshake;
}

/// What a GATT leg already the peer's runs at its contact, the heartbeat's
/// among them (GNA §2.5, Heartbeat; §3.3).
@visibleForTesting
enum MappedLegContact {
  /// ANNOUNCE inside the pair's live PAN session.
  announceInSession,

  /// The IK handshake with the peer, as on a first leg.
  ikHandshake,
}

/// Whether a GATT leg already the peer's, under a PAN session the pair
/// holds, carries the in-session ANNOUNCE or runs IK.  The ANNOUNCE goes "on
/// every live connection" (GNA §2.5, Heartbeat), and a session silent past
/// [staleThreshold], two heartbeat intervals, or with no traffic on record
/// ([panSessionLastSeen], [PeerState.lastBleSeen]) is stale and is not
/// announced into: the leg runs IK as a first leg does (decision 50;
/// Grassroots-Audit #271, finding 2: a stale session's legs logged it as
/// holding every 10 s while nothing reached the peer).
@visibleForTesting
MappedLegContact mappedLegContact({
  required DateTime? panSessionLastSeen,
  required Duration staleThreshold,
  DateTime? now,
}) =>
    isSessionClockLive(panSessionLastSeen, staleThreshold, now: now)
        ? MappedLegContact.announceInSession
        : MappedLegContact.ikHandshake;

/// The teardown of the silent BLE attachment of [peer], the liveness sweep's
/// and the exhausted-attempts path's: it ends the pair's PAN session in
/// [sessions] and returns the GATT legs to sever, so the session does not
/// outlive its legs.  A session silent for two heartbeat intervals is stale
/// and ends (GNA §2.5, Heartbeat: "A peer silent for two consecutive
/// intervals is stale on that underlay"; Role per underlay: "When this check
/// marks a connection as stale, the agent severs both GATT legs before
/// synthesizing the disconnect").  The legs' later path drop finds no peer to
/// report once the store has cleared them, so the session is ended here or
/// not at all, and a session left standing was joined by ANNOUNCE hours
/// later (Grassroots-Audit #271, finding 2).  The peer's LAN and WAN
/// sessions are not touched.
// Replaced 2026-12-19 (Dan: "the underlay shouldnt behave differently than the
// others"; reverts f253496f3): "... and the exhausted-attempts path's: it returns
// the GATT legs to sever ... and leaves the pair's sessions in [sessions]
// standing, the PAN session among them.  A PAN session silent past two
// heartbeat intervals is stale for routing, and a new leg neither joins nor
// announces into it while it is stale ([recognizedLegContact],
// [mappedLegContact]), but it is not ended: ending it would make the pair
// handshake again in proximity before it could reach each other over a relay
// (Dan, 2026-12-18)."
@visibleForTesting
List<String> endStaleBleAttachment(
    PeerState peer, NoiseSessionManager sessions) {
  sessions.reset(PeerTransport.bleDirect, peer.publicKey);
  return [
    if (peer.bleCentralDeviceId case final id?) id,
    if (peer.blePeripheralDeviceId case final id?) id,
  ];
}

/// Main Grassroots transport API.
///
/// This is the entry point for GSG to use Grassroots as a transport layer.
///
/// Usage:
/// ```dart
/// // The agent's key pair, generated once and persisted above the layer (spec §Identity)
/// final identity = await GrassrootsIdentity.generate();
///
/// final grassroots = GrassrootsNetwork(
///   identity: identity,
///   underlays: {Underlay.pan, Underlay.lan, Underlay.wan},
///   store: store,
///   sodium: sodium,
/// );
///
/// grassroots.onMessageReceived =
///     (sender, payload, messageId, senderMessageId, underlay) {
///   // Handle incoming GSG block
/// };
///
/// grassroots.onPeerConnected = (pk, underlay, application) {
///   // peer reachable over `underlay` (PAN, LAN or WAN); `application` the
///   // attested application, or null for an unattested identity
/// };
///
/// // The functions of one underlay are on its sub-object (GNA §2.2).
/// grassroots.pan?.setTrustLevel(ColdCallTrustLevel.open);
/// grassroots.wan?.putPeerAddress(peerPubkey, '198.51.100.4:9514');
/// grassroots.wan?.putRendezvousServer(serverKey, '203.0.113.7:9514');
///
/// await grassroots.initialize();
/// await grassroots.start();
///
/// // Send a message
/// await grassroots.send(recipientPubkey, gsgBlockData);
/// ```
class GrassrootsNetwork {
  /// Our identity (from GSG layer)
  final GrassrootsIdentity _identity;

  /// Configuration
  final GrassrootsNetworkConfig config;

  /// Redux store for app state
  final Store<AppState> store;

  /// Initialized libsodium (SUMO) instance for native Ed25519 sign/verify and
  /// the Ed25519↔X25519 conversion used to derive/verify Noise static keys.
  /// The caller (typically `main()`) is responsible for
  /// `await SodiumSumoInit.init()` once at app startup and passing the result
  /// here. SUMO is required for `crypto_sign_ed25519_*_to_curve25519`.
  final SodiumSumo sodium;

  /// The underlays this layer runs (spec §Instantiation, "a subset of PAN,
  /// LAN, WAN"): [Underlay.pan] runs BLE; [Underlay.lan] runs LAN discovery
  /// and IP sessions on the local network; [Underlay.wan] runs IP sessions
  /// with the Internet at large and the rendezvous servers.  An underlay not
  /// run is "simply absent from discovery and peerUnderlays" (§Networking
  /// API).
  final Set<Underlay> underlays;

  /// The rendezvous servers GLP declared, by public key hex (GNA §4.3: "The
  /// rendezvous servers the layer connects to are those GLP has declared,
  /// each by its public key and its address, and GLP adds and removes them
  /// while the layer runs"), through [WanApi.putRendezvousServer] and
  /// [WanApi.removeRendezvousServer].
  final Map<String, RendezvousServer> _rendezvousServers = {};

  /// Subscription for listening to store changes
  StreamSubscription<AppState>? _storeSubscription;

  /// Per-peer set of reachable underlays from the previous store tick. Used
  /// by the reachability subscriber to detect, per underlay, underlays that
  /// came up (fire onPeerConnected) or went down (fire onPeerDisconnected). A
  /// missing entry is treated as the empty set, so a peer that materializes
  /// already-reachable fires connect for each live underlay. Only non-empty
  /// sets are retained — an unreachable peer holds no entry.
  final Map<String, Set<Underlay>> _lastKnownUnderlays = {};

  /// The agents surfaced via [ProximityApi.onPeerDiscovered] on each
  /// proximity underlay and not since surfaced via [ProximityApi.onPeerLost],
  /// by pubkey hex.  Discovery is the identity-learned event on a proximity
  /// underlay — the first accepted ANNOUNCE carrying a nearby peer's public
  /// key, over the PAN or from a LAN source, or a session over it — which
  /// precedes the Noise session and therefore [onPeerConnected].  Fired once
  /// per identity and underlay until the agent is lost there: "Callback when
  /// an agent reported discovered on this underlay is no longer discovered on
  /// it: its presence is no longer observed and it holds no session on the
  /// underlay" (GNA cfbfeac §3.1, onPeerLost); a peer lost and returning is
  /// discovered again.  Until 2026-11-08 discovery fired once per identity
  /// for the layer's life, and there was no onPeerLost.
  final Map<ProximityUnderlay, Set<String>> _discoveredOn = {
    for (final u in ProximityUnderlay.values) u: <String>{},
  };

  /// The discovered agents whose presence or session on each proximity
  /// underlay the last store tick observed, by pubkey hex
  /// ([processProximityLoss]).
  final Map<ProximityUnderlay, Set<String>> _presentOn = {
    for (final u in ProximityUnderlay.values) u: <String>{},
  };

  /// Permission handler
  final PermissionHandler _permissions = PermissionHandler();

  /// BLE transport service (null if BLE is disabled or unavailable)
  BleTransportService? _bleService;

  /// UDP transport service (null if UDP is disabled)
  UdpTransportService? _udpService;
  LanDiscoveryService? _lanDiscovery;

  /// The WebRTC implementation the [WebRtcCarrier] runs on: by default the
  /// phone's own, flutter_webrtc's ([FlutterWebRtcEngine]), which touches the
  /// platform only once a card is made (WebRTC transport design, Section 4,
  /// "Phones": a phone runs both transports); or null for none, and then
  /// `wan.webRtcCard` and `wan.punchWebRtc` throw [StateError].
  final WebRtcEngine? webRtcEngine;

  /// In what order a message is offered to the paths to its recipient (GNA,
  /// decision 45): the PAN, the LAN, the WAN.  The order is the layer's own,
  /// kept as one policy so that it can be replaced in one place.
  PathOrder _pathOrder = const UnderlayOrder();

  /// Another order of the paths, for a test.
  @visibleForTesting
  set debugPathOrder(PathOrder order) => _pathOrder = order;

  /// The carrier of the sessions over WebRTC data channels, while the layer
  /// runs with a [webRtcEngine]; beside UDP, a path of either keyed by the
  /// same id ([UdpTransportService.pathId]).  WebRTC runs only where GLP
  /// calls `wan.punchWebRtc`: the layer never chooses it.
  WebRtcCarrier? _webRtc;

  /// Per-connection receive chains (spec §Session Establishment: a receiver
  /// processes each connection's inbound bytes in arrival order). Without
  /// this, a handshake packet's async handler can suspend while the
  /// connection's next packet — its first session-encrypted message — is
  /// processed, and decryption fails because the session is not yet
  /// registered.
  final Map<String, Future<void>> _rxChains = {};

  void _enqueueRx(String connectionKey, Future<void> Function() task) {
    final chain = (_rxChains[connectionKey] ?? Future<void>.value())
        .then((_) => task());
    _rxChains[connectionKey] = chain;
    chain.whenComplete(() {
      if (identical(_rxChains[connectionKey], chain)) {
        _rxChains.remove(connectionKey);
      }
    });
  }

  /// Handshake serialization (spec §Session Establishment: one handshake per
  /// underlay per pair). An initiation and the inbound handshake handler both
  /// mutate a pair's handshake state across awaits; run concurrently they can
  /// each observe no handshake in flight and create one, clobbering the
  /// pair's single state machine — glare then stalls instead of resolving by
  /// the deterministic rule. An IK first message names its sender only once
  /// it is read (GNA §2.6), so the chain is one per session kind — the PAN's,
  /// the LAN's and the WAN's ([_handshakeChainOf]), the LAN and the WAN
  /// sharing the UDP carrier but each holding its own sessions; waiting for
  /// the session happens outside it.
  final Map<String, Future<void>> _handshakeChains = {};

  /// The handshake chain of [transport].
  static String _handshakeChainOf(PeerTransport transport) =>
      'handshake:${transport.name}';

  Future<T> _serializedHandshake<T>(
    String pairKey,
    Future<T> Function() task,
  ) {
    final previous = _handshakeChains[pairKey] ?? Future<void>.value();
    final result = previous.then((_) => task());
    final chain = result.then((_) {}, onError: (_) {});
    _handshakeChains[pairKey] = chain;
    chain.whenComplete(() {
      if (identical(_handshakeChains[pairKey], chain)) {
        _handshakeChains.remove(pairKey);
      }
    });
    return result;
  }

  String _handshakePairKey(PeerTransport transport, Uint8List remotePubkey) =>
      '${transport.name}:${_pubkeyToHex(remotePubkey)}';

  /// The IP carrier of the shared message transport (spec §Message
  /// Transport): session-encrypted fragments in UDP datagrams, per-fragment
  /// ACK, retransmit-with-backoff under a bounded per-peer window —
  /// retransmission is the reliability mechanism. One sender per IP session,
  /// so the LAN session and the WAN session each have their own lanes, and a
  /// session's exhaustion tears down that session alone.
  late final MessageTransportSender _lanMessageSender =
      _ipMessageSender(PeerTransport.lan);
  late final MessageTransportSender _wanMessageSender =
      _ipMessageSender(PeerTransport.wan);

  MessageTransportSender _ipMessageSender(PeerTransport session) =>
      MessageTransportSender(
        maxChunk: FragmentHandler.ipMaxChunk,
        sendPacket: (peerHex, packet) async {
          final pathId = UdpTransportService.pathId(session, peerHex);
          final bytes = await _packetBytesForTransport(
            packet: packet,
            transport: session,
            recipientPubkey: _hexToBytes(peerHex),
            peerId: pathId,
          );
          if (bytes == null) return false;
          return await _pathScores.transmit(
            packet,
            peerHex,
            session.underlay,
            address: _addressOfPath(session, pathId),
            at: DateTime.now(),
            send: () => _sendIp(pathId, bytes),
          );
        },
        onFragmentAcknowledged: _pathScores.acknowledged,
        onFragmentUnanswered: _pathScores.unanswered,
        // A message's attempts ran out on the session: tear it down as the
        // liveness sweep does, so reachability is reported. The message stays
        // queued. A signal for a session already gone concerns nothing that
        // stands.
        onAttemptsExhausted: (peerHex) {
          final peer = _peersState.getPeerByPubkeyHex(peerHex);
          if (peer == null || !_hasIpPath(session, peerHex)) return;
          _scoreAttemptsExhausted(peerHex, session);
          _disconnectStaleIp(peer, session);
        },
      );

  /// The message transport sender of [transport]'s carrier.
  MessageTransportSender _messageSenderFor(PeerTransport transport) =>
      switch (transport) {
        PeerTransport.bleDirect => _bleMessageSender,
        PeerTransport.lan => _lanMessageSender,
        PeerTransport.wan => _wanMessageSender,
      };

  /// The BLE carrier of the same transport: fragments ride GATT writes,
  /// which are link-acknowledged — retransmission is a backstop that rarely
  /// fires (spec §Message Transport).
  late final MessageTransportSender _bleMessageSender =
      MessageTransportSender.gatt(
    // A message's attempts ran out on the BLE path: sever it as the liveness
    // sweep does, so reachability is reported. The message stays queued.
    onAttemptsExhausted: (peerHex) {
      final peer = _peersState.getPeerByPubkeyHex(peerHex);
      if (peer == null ||
          _bleService?.getPeerIdForPubkey(peer.publicKey) == null) {
        return;
      }
      _scoreAttemptsExhausted(peerHex, PeerTransport.bleDirect);
      _disconnectStaleBle(peer);
    },
    onFragmentAcknowledged: _pathScores.acknowledged,
    onFragmentUnanswered: _pathScores.unanswered,
    sendPacket: (peerHex, packet) async {
      final service = _bleService;
      if (service == null) return false;
      final deviceId = service.getPeerIdForPubkey(_hexToBytes(peerHex));
      if (deviceId == null) return false;
      final bytes = await _packetBytesForTransport(
        packet: packet,
        transport: PeerTransport.bleDirect,
        recipientPubkey: _hexToBytes(peerHex),
        peerId: deviceId,
      );
      if (bytes == null) return false;
      return await _pathScores.transmit(
        packet,
        peerHex,
        Underlay.pan,
        address: null,
        at: DateTime.now(),
        send: () => service.sendToPeer(deviceId, bytes),
      );
    },
  );

  /// The records of the paths to the peers, and their delivery scores (GNA,
  /// decision 45), by one rule on the PAN, the LAN and the WAN: in memory
  /// only, starting afresh with the layer.  They are handed to [_pathOrder];
  /// nothing else here is decided by them.
  late final PathScores _pathScores = PathScores(
    keeps: (peerHex) =>
        store.state.knownPeers.known.containsKey(peerHex) ||
        _isRendezvousPubkeyHex(peerHex),
    // Out of the step that brought the report, a handshake's, a packet's or a
    // teardown's: what the application does or throws there is its own.
    onPeerAddress: (peerHex, address, status) => scheduleMicrotask(() =>
        wan?.onPeerAddress?.call(_hexToBytes(peerHex), address, status)),
  );

  /// The `ip:port` that the path [connection] of [transport] stands at, for
  /// its record: null on the PAN, whose record is the peer's (a Bluetooth
  /// address is not a lasting one), and for a WebRTC connection, whose
  /// address the layer does not observe.  Null too for an address that is not
  /// [transport]'s under the prefixes now in force, or while they are unread:
  /// a path's session is fixed when the path opens, so a LAN peer that
  /// reached this side before the first read holds a WAN path at its LAN
  /// address, and that is no address of its on the WAN
  /// ([_recordObservedWanAddress]).
  String? _addressOfPath(PeerTransport transport, String connection) {
    if (!transport.isIp || (_webRtc?.hasPath(connection) ?? false)) return null;
    final remote = _udpService?.getRemoteAddress(connection);
    if (remote == null || !_localNetworkRead) return null;
    final address =
        parseAddressString(observedAddressString(remote.ip, remote.port));
    if (address == null ||
        _ipSessionFor(address.ip.toInternetAddress()) != transport) {
      return null;
    }
    return address.toAddressString();
  }

  /// [_addressOfPath] of [peerHex]'s own path of [transport].
  String? _addressOfPeerPath(PeerTransport transport, String peerHex) =>
      transport.isIp
          ? _addressOfPath(
              transport, UdpTransportService.pathId(transport, peerHex))
          : null;

  /// A message that authenticates under [pubkey]'s key came over [transport]
  /// from [address], in the session whose handshake hash is [session].
  /// Nothing is scored for a session that ended while its packet was
  /// decrypted.
  void _scoreAnswer(PeerTransport transport, Uint8List pubkey, String? address,
      Uint8List session) {
    if (!_isCurrentSession(transport, pubkey, session)) return;
    _pathScores.answered(_pubkeyToHex(pubkey), transport.underlay,
        address: address, session: session, at: DateTime.now());
  }

  /// The first message of the dial in flight toward [pubkey] is sent over
  /// [transport], on [peerId] or else on the pair's own path.  The other
  /// addresses a LAN dial goes to are scored where it goes to them
  /// ([_sendLanHandshakeToEveryAddress]).
  void _scoreHandshakeSent(
      PeerTransport transport, Uint8List pubkey, String? peerId) {
    final hex = _pubkeyToHex(pubkey);
    _pathScores.handshakeSent(hex, transport.underlay,
        address: peerId == null
            ? _addressOfPeerPath(transport, hex)
            : _addressOfPath(transport, peerId));
  }

  /// A message's attempts ran out on [peerHex]'s session of [transport],
  /// which is about to be torn down for it.
  void _scoreAttemptsExhausted(String peerHex, PeerTransport transport) =>
      _pathScores.attemptsExhausted(peerHex, transport.underlay,
          at: DateTime.now(), interval: config.announceInterval);

  /// The retransmission timer of each pair's handshake, per medium: one at a
  /// time, a new one replacing the old.
  final Map<String, Timer> _handshakeRetransmits = {};

  /// Retransmit the in-flight handshake message with backoff until its
  /// reply arrives, over GATT as over UDP (GNA §2.6: "over a lossy carrier
  /// each handshake message is retransmitted on a timer until the next one
  /// arrives"; §2.9: a GATT write without response is lossy, and
  /// "retransmission is the reliability mechanism on both underlays").
  void _scheduleHandshakeRetransmit(
    PeerTransport transport,
    Uint8List pubkey, {
    String? peerId,
  }) {
    final key = _handshakePairKey(transport, pubkey);
    _handshakeRetransmits.remove(key)?.cancel();
    // The message these transmissions repeat: a later handshake, one beside
    // the session this one made among them ([_sendLanHandshakeBesideSession]),
    // has its own, and goes where it is sent.
    final message = _noiseSessions.handshakeRetransmitPayload(transport, pubkey);
    var attempt = 0;
    void tick() {
      _handshakeRetransmits.remove(key);
      final payload =
          _noiseSessions.handshakeRetransmitPayload(transport, pubkey);
      if (!identical(payload, message)) return;
      // GNA Implementation Notes, "The handshake": message 1 of a dial
      // "retransmitted 0.8 s after it is sent and then after intervals of
      // 1.2 and 2.4 s, at 0.8, 2.0 and 4.4 s, the dial's wait for the session
      // ending it unanswered at 5 s, before the next interval, 4.8 s, runs
      // out: four transmissions within the 5 s wait"; XX message 2, which no
      // wait ends, "at 0.8, 2.0, 4.4 and 9.2 s, until message 3 arrives ...
      // up to five transmissions".
      if (payload == null || attempt >= 4) return;
      attempt++;
      debugPrint('[noise] Retransmitting handshake to '
          '${_pubkeyToHex(pubkey).substring(0, 8)} over ${transport.name} '
          '(attempt $attempt)');
      _scoreHandshakeSent(transport, pubkey, peerId);
      unawaited(_sendNoiseHandshakePacket(
        transport: transport,
        recipientPubkey: pubkey,
        peerId: peerId,
        payload: payload,
      ));
      _handshakeRetransmits[key] =
          Timer(Duration(milliseconds: 600 * (1 << attempt)), tick);
    }

    _handshakeRetransmits[key] = Timer(const Duration(milliseconds: 800), tick);
  }

  /// Retransmit this side's final handshake message, which has no reply (IK
  /// message 2, XX message 3), "until the other side's attestation message
  /// arrives" (GNA §2.6), with backoff, as long as the peer's attempts to
  /// deliver it last ([_awaitPeerAttestation] tears the session down after
  /// that).
  void _retransmitFinalUntilAttestation(
    PeerTransport transport,
    Uint8List pubkey, {
    String? peerId,
  }) {
    final hash = _noiseSessions.handshakeHashFor(transport, pubkey);
    if (hash == null) return;
    final key = _handshakePairKey(transport, pubkey);
    _handshakeRetransmits.remove(key)?.cancel();
    final window = Stopwatch()..start();
    final sender = _messageSenderFor(transport);
    var interval = const Duration(milliseconds: 800);
    void tick() {
      _handshakeRetransmits.remove(key);
      if (!_isCurrentSession(transport, pubkey, hash)) return;
      final arrived = _attestationArrivedOn[key];
      if (arrived != null && listEquals(arrived, hash)) return;
      if (window.elapsed > sender.attemptWindow) return;
      final payload = _noiseSessions.finalHandshakePayload(transport, pubkey);
      if (payload == null) return;
      debugPrint('[noise] Retransmitting the final handshake message to '
          '${_pubkeyToHex(pubkey).substring(0, 8)} over ${transport.name}: '
          'no attestation yet');
      unawaited(_sendNoiseHandshakePacket(
        transport: transport,
        recipientPubkey: pubkey,
        peerId: peerId,
        payload: payload,
      ));
      final next = interval * 2;
      interval =
          next > const Duration(seconds: 5) ? const Duration(seconds: 5) : next;
      _handshakeRetransmits[key] = Timer(interval, tick);
    }

    _handshakeRetransmits[key] = Timer(interval, tick);
  }

  /// The session each peer's attestation message arrived on, per medium, by
  /// its handshake hash: what ends the retransmission of our final handshake
  /// message (GNA §2.6).
  final Map<String, Uint8List> _attestationArrivedOn = {};

  /// Hole-punch services for NAT traversal, keyed by IP family.
  final Map<InternetAddressType, HolePunchService> _holePunchServices = {};

  /// Reads the agent's own interface addresses — its host candidates for
  /// dialing. Injectable so a hermetic test can name the addresses its nodes
  /// listen on; the default is the platform's interface list.
  final LocalHostAddressReader _readLocalHostAddresses;

  /// Reads the attached local network: the platform's reading
  /// ([readLocalNetwork]), or a test's.
  final Future<LocalNetwork> Function() _readLocalNetwork;

  /// A restart of the UDP transport is queued behind [_transportUpdateLock]
  /// and has not begun: a second cause of one, a new local network reported
  /// with a new connection type, queues no second.
  bool _udpRestartQueued = false;

  /// How many times LAN discovery was started, for a test: mDNS does not run
  /// under the test runner, so a start is what a test can see of it.
  @visibleForTesting
  int debugLanDiscoveryStarts = 0;

  /// How many times a restart of the UDP transport was asked for, by a change
  /// of connection type or of local network, for a test: the ask is made in
  /// the same turn as the change, so a test can see that none was made.
  @visibleForTesting
  int debugUdpRestartsScheduled = 0;

  /// Our public IP of each address family, IPv4 and IPv6, as a rendezvous
  /// server last reflected one of that family: what decision 52 compares a
  /// dialled address with.  [_publicAddress] holds the last reflection of
  /// either family, so a reflection of the other would hide this one.
  final Map<IpAddressType, IpAddress> _reflectedPublicIps = {};

  /// Our public address (ip:port), as a rendezvous server observed it.
  ///
  /// Null until the first rendezvous connection reflects one (spec
  /// §Connectivity and Address: an agent learns its public address from a
  /// rendezvous server, which observes the source address of its packets).
  String? _publicAddress;

  /// The agent's own interface addresses, last read.
  List<InternetAddress> _localHostAddresses = const [];

  final UdpConnectionService _connectionService = const UdpConnectionService();

  /// The in-flight background read of the local host addresses.
  Future<void>? _localHostAddressFuture;
  int _localHostAddressGeneration = 0;

  /// Timer for periodic ANNOUNCE broadcasts
  Timer? _announceTimer;

  /// Timer for periodic BLE scanning
  Timer? _scanTimer;

  /// Whether the coordinator has been initialized
  bool _initialized = false;

  /// Whether the coordinator has been started
  bool _started = false;

  /// Lock to serialize transport settings changes (prevents overlapping init/dispose)
  Future<void>? _transportUpdateLock;

  /// Subscription for network connectivity changes
  StreamSubscription<List<ConnectivityResult>>? _connectivitySubscription;

  /// Last known connectivity results (to detect actual changes)
  List<ConnectivityResult>? _lastConnectivityResults;

  /// Protocol handler for encoding/decoding packets
  late final ProtocolHandler _protocolHandler;

  /// Fragment handler for large BLE messages
  late final FragmentHandler _fragmentHandler;

  /// Message router for incoming packet processing
  late final MessageRouter _messageRouter;

  /// Per-peer, per-transport Noise sessions for payload encryption, IK or XX
  /// (GNA §2.6).
  late final NoiseSessionManager _noiseSessions;

  /// Deduplicate in-flight UDP path setups (punch and association) across all
  /// callers, by the path's id ([UdpTransportService.pathId]): a LAN dial and a
  /// WAN dial to one peer are two paths, and neither waits on the other. Each
  /// completes with the opened path's id, or null.
  final Map<String, Future<String?>> _udpConnectInFlight = {};

  /// Deduplicate proactive auto-UDP workflows kicked off by repeated ANNOUNCEs.
  final Map<String, Future<void>> _autoUdpConnectInFlight = {};

  /// FIFO outbound message queues keyed by recipient public-key hex.
  ///
  /// These hold application payloads that could not be sent because no live
  /// BLE/UDP path was available. They drain when the peer announces or a UDP
  /// connection event reports the peer as connected.
  final Map<String, List<_QueuedOutboundMessage>> _outboundMessageQueue = {};
  final Set<String> _outboundQueueDrainsInProgress = {};

  /// Every message [send] accepted and not yet settled — those in
  /// [_outboundMessageQueue] and those a message transport is carrying —
  /// saved before [send] returns and dropped once the recipient has
  /// acknowledged every fragment of it, so that the queue survives the
  /// termination of the application (GNA §2.11).
  late final PersistentOutboundQueue _persistedQueue;

  /// Read the persisted queue back into [_outboundMessageQueue], each
  /// message recorded in the store as queued; the heartbeat and each peer's
  /// completed attestation exchange replay it, as they replay any queued
  /// message.  [initialize] and [send] wait for it.
  void _restoreOutboundQueue() {
    unawaited(_persistedQueue.restored.then((entries) {
      for (final entry in entries) {
        final recipientPubkey = _hexToBytes(entry.recipientHex);
        store.dispatch(MessageSendingAction(
          messageId: entry.messageId,
          underlay: Underlay.pan, // Tentative — updated on actual send
          recipientPubkey: recipientPubkey,
          payloadSize: entry.payload.length,
        ));
        _queueOutboundMessage(
          recipientPubkey: recipientPubkey,
          payload: entry.payload,
          messageId: entry.messageId,
          triesRanOut: false,
        );
      }
      _queueRead = true;
      _redeliverKept();
    }, onError: (Object e) {
      debugPrint('[queue] Could not read the persisted queue: $e');
    }));
  }

  /// Serialize rendezvous connect/re-announce work so a public-address update
  /// cannot race a save-triggered connect or a signaling-triggered re-register.
  Future<void> _rendezvousTaskQueue = Future.value();
  final Map<String, Future<bool>> _rendezvousSyncInFlight = {};
  final Map<String, String> _lastRendezvousSuppressionLogKey = {};

  // ===== Public callbacks =====

  /// Called for every incoming payload (spec §Point-to-Point Communication,
  /// `onMessageReceived(sender, payload, messageId, senderMessageId,
  /// underlay)`). Receives the sender's public key, the byte payload, a
  /// layer-assigned `messageId`, which [acknowledge] takes, the
  /// `senderMessageId` the sender's [send] returned for the message, and the
  /// [Underlay] over which the message was delivered, taken from the receive
  /// path.
  ///
  /// Each message is kept before it is delivered, until [acknowledge] names
  /// it (GNA §2.9).  The messages the persisted queue holds unacknowledged
  /// are delivered again once this layer has read the queue and a callback
  /// is set, whichever comes later (GNA §2.11: the layer "delivers it again
  /// when the application restarts").
  void Function(
    Uint8List sender,
    Uint8List payload,
    String messageId,
    String senderMessageId,
    Underlay underlay,
  )? get onMessageReceived => _onMessageReceived;

  set onMessageReceived(
      void Function(
        Uint8List sender,
        Uint8List payload,
        String messageId,
        String senderMessageId,
        Underlay underlay,
      )? cb) {
    _onMessageReceived = cb;
    _redeliverKept();
  }

  void Function(
    Uint8List sender,
    Uint8List payload,
    String messageId,
    String senderMessageId,
    Underlay underlay,
  )? _onMessageReceived;

  /// Whether the persisted queue has been read.
  bool _queueRead = false;

  /// Whether the kept messages have been delivered again.
  bool _keptRedelivered = false;

  /// Deliver again every message kept and not acknowledged, once, when the
  /// queue is read and a callback is set; on the next turn of the event
  /// loop, so that no delivery runs inside the call that set the callback.
  void _redeliverKept() {
    if (_keptRedelivered || !_queueRead || _onMessageReceived == null) return;
    _keptRedelivered = true;
    final kept = _persistedQueue.delivered;
    if (kept.isEmpty) return;
    debugPrint('[queue] Delivering ${kept.length} unacknowledged message(s) '
        'again');
    Timer.run(() {
      for (final entry in kept) {
        _onMessageReceived?.call(_hexToBytes(entry.senderHex), entry.payload,
            entry.messageId, entry.senderMessageId, entry.underlay);
      }
    });
  }

  /// `acknowledge(messageId)` (GNA §2.9): "Confirm that the message delivered
  /// under messageId has been applied and saved by the runtime; the layer
  /// keeps a delivered message until it is acknowledged, and delivers it
  /// again at restart otherwise."  Completes once the kept messages without
  /// it are saved; a failed save is logged, and the message is delivered
  /// again at restart.  A message not kept does nothing.
  Future<void> acknowledge(String messageId) =>
      _persistedQueue.acknowledge(messageId);

  /// The PAN sub-object (GNA §2.2: "The layer exposes one sub-object for
  /// each underlay it runs, pan, lan and wan, and null for an underlay it does
  /// not run"): discovery and the trust level on the PAN (GNA §3.1).  Null
  /// where the layer does not run [Underlay.pan].
  late final ProximityApi? pan = _runsPan
      ? _GrassrootsProximity(this, ProximityUnderlay.pan)
      : null;

  /// The LAN sub-object (GNA §2.2): discovery and the trust level on the LAN
  /// (GNA §3.1).  Null where the layer does not run [Underlay.lan].
  late final ProximityApi? lan = _runsLan
      ? _GrassrootsProximity(this, ProximityUnderlay.lan)
      : null;

  /// The WAN sub-object (GNA §2.2): the public address, peer addresses, hole
  /// punching and the local network identity (GNA §4.3, §4.4).  Null where
  /// the layer does not run [Underlay.wan].
  late final WanApi? wan = _runsWan ? _GrassrootsWan(this) : null;

  /// The sub-object of [underlay], or null where the layer does not run it.
  ProximityApi? _proximity(ProximityUnderlay underlay) => switch (underlay) {
        ProximityUnderlay.pan => pan,
        ProximityUnderlay.lan => lan,
      };

  /// Called when a peer becomes reachable over an underlay. Fires once per
  /// underlay: a peer reachable over the PAN and over the LAN or WAN fires
  /// twice, and an underlay that drops and later recovers fires again.
  /// Receives the peer's public key, the [Underlay] over which it connected,
  /// and, for an attested identity, the attested application: its developer,
  /// its name and its version number; null for an unattested identity (GNA
  /// §2.3, `onPeerConnected(pk, underlay, application?)`; §2.6). A peer is
  /// reachable only once its session is established, authenticated AND its
  /// attestation exchange completed, so this never fires before the
  /// exchange.
  void Function(
    Uint8List pk,
    Underlay underlay,
    Application? application,
  )? onPeerConnected;

  /// Called when a peer is no longer reachable over a given underlay. Fires
  /// per underlay: losing one of two live underlays fires here for the one
  /// that dropped while the peer stays reachable over the other. Receives the
  /// peer's public key and that [Underlay] (spec §Connection and
  /// Reachability, `onPeerDisconnected(pk, underlay)`).
  void Function(Uint8List pk, Underlay underlay)? onPeerDisconnected;

  /// Called when UDP transport becomes available
  void Function()? onUdpInitialized;

  // ===== Convenience accessors for Redux state =====

  PeersState get _peersState => store.state.peers;

  /// The declared places and their platform registrations, or null when no
  /// platform geofencing binding was supplied.
  final PlaceRegistry? _places;

  /// The platform's attestation service (spec §Session Establishment). The
  /// default offers none and verifies what a peer offers against the pinned
  /// roots; an app embedding supplies its platform's producer
  /// (`NativePlatformAttestation`).
  final PlatformAttestation _attestation;

  /// Instantiate the layer with everything it needs to run (spec
  /// §Instantiation: "The layer is created once per agent, with everything it
  /// needs to run; nothing in it changes for the layer's lifetime"): the key
  /// pair (`identity`), the [underlays] it runs, the platform attestation or
  /// none, and the platform geofencing or none.  A server's listen port and
  /// static public address are the headless profile's alone (GNA, 2026-10-11,
  /// Q4).  The Redux [store], [sodium], the host-address reader and the
  /// store of the fair-delivery queue are implementation arguments; the
  /// queue's store is the application's SharedPreferences unless another is
  /// given ([SharedPreferencesOutboundQueueStore]), and the queue persisted
  /// there for this layer's identity is read back and replayed (GNA §2.11).
  ///
  /// To change the underlays, an embedding disposes the layer and
  /// instantiates another; there are no toggles.  The rendezvous servers are
  /// not given here: GLP declares and removes them while the layer runs, on
  /// the [wan] sub-object (GNA §4.3).
  GrassrootsNetwork({
    required GrassrootsIdentity identity,
    required Set<Underlay> underlays,
    PlatformAttestation? platformAttestation,
    PlaceGeofenceBackend? placeGeofenceBackend,
    required this.store,
    required this.sodium,
    this.config = const GrassrootsNetworkConfig(),
    LocalHostAddressReader? localHostAddressReader,
    Future<LocalNetwork> Function()? localNetworkReader,
    OutboundQueueStore? outboundQueueStore,
    this.webRtcEngine = const FlutterWebRtcEngine(),
  })  : _identity = identity,
        underlays = Set.unmodifiable(underlays),
        _readLocalHostAddresses =
            localHostAddressReader ?? readLocalHostAddresses,
        _readLocalNetwork = localNetworkReader ?? readLocalNetwork,
        _attestation = platformAttestation ?? const NoPlatformAttestation(),
        _places = placeGeofenceBackend == null
            ? null
            : PlaceRegistry(backend: placeGeofenceBackend) {
    _protocolHandler = ProtocolHandler(identity: _identity, sodium: sodium);
    _fragmentHandler = FragmentHandler();
    _noiseSessions = NoiseSessionManager(identity: _identity, sodium: sodium);
    _messageRouter = MessageRouter(
      store: store,
      protocolHandler: _protocolHandler,
      fragmentHandler: _fragmentHandler,
    );
    // A leg not yet the peer's joins only a PAN session live within two
    // heartbeat intervals (GNA §2.5, Heartbeat; decision 50).
    _messageRouter.panStaleThreshold = config.announceInterval * 2;
    _setupRouterCallbacks();
    _persistedQueue = PersistentOutboundQueue(
      store: outboundQueueStore ?? const SharedPreferencesOutboundQueueStore(),
      ownerHex: _pubkeyToHex(_identity.publicKey),
    );
    _restoreOutboundQueue();

    // Listen to network connectivity changes (WiFi ↔ cellular, etc.)
    _connectivitySubscription = Connectivity().onConnectivityChanged.listen(
          _onConnectivityChanged,
        );
    _seedConnectivityState();
    unawaited(_refreshLocalNetwork());

    _storeSubscription = store.onChange.listen((state) {
      // Mirror known peers' live UDP addresses into the persisted known-peers
      // slice so the last-known address survives restart. Converges in one
      // extra change notification: the mirror dispatch updates the slice,
      // after which the addresses compare equal and no further action is
      // produced. (onChange is an async broadcast stream, so dispatching here
      // is not reentrant.)
      for (final action in computeKnownPeerAddressMirrorActions(
        knownPeers: state.knownPeers,
        peers: state.peers,
      )) {
        store.dispatch(action);
      }
      _processReachabilityTransitions(state.peers);
      processProximityLoss(
        peersState: state.peers,
        discoveredOn: _discoveredOn,
        presentOn: _presentOn,
        onLost: (pk, underlay) => _proximity(underlay)?.onPeerLost?.call(pk),
      );
    });
  }

  /// Whether BLE transport is available (initialized and usable)
  bool get _bleAvailable =>
      _bleService != null && store.state.transports.bleState.isUsable;

  /// Whether UDP transport is available (initialized and usable)
  bool get _udpAvailable =>
      _udpService != null && store.state.transports.udpState.isUsable;

  /// The agent's own public key — its globally unique identity. Spec
  /// `docs/GLP_Networking_API/sections/api.tex` §Identity: `getIdentity() ->
  /// PubKey`. The private key is held internally and never returned here.
  /// The agent's own public key — its globally unique identity. Spec
  /// `docs/GLP_Networking_API/sections/api.tex` §Identity: `getIdentity() ->
  /// PubKey`. The private key is held internally and never returned here.
  Uint8List getIdentity() => _identity.publicKey;

  /// The nearby Grassroots agents on [underlay] (GNA §3.1, Discovery,
  /// `getPeers() → List<Peer>`), behind [ProximityApi.getPeers]: the peers
  /// reachable over that proximity underlay (GNA, 2026-10-11, Task C).  A
  /// peer reachable over the WAN alone is not nearby.
  List<Uint8List> _peersOn(ProximityUnderlay underlay) => [
        for (final peer in _peersState.peersList)
          if (peer.reachableUnderlays
              .contains(Underlay.values.byName(underlay.name)))
            peer.publicKey,
      ];

  /// Check if a peer is reachable via any transport
  bool isPeerReachable(Uint8List pubkey) => _peersState.isPeerReachable(pubkey);

  /// The underlays by which [pk] is currently reachable, or an empty list if
  /// it is unreachable (spec §Connection and Reachability,
  /// `peerUnderlays(pk)`) — lets GLP make proximity-aware decisions (e.g.
  /// nearby friends = friends ∩ peers reachable over PAN). Returns a fresh
  /// list ordered PAN-before-IP.
  List<Underlay> peerUnderlays(Uint8List pk) =>
      _peersState.getPeerByPubkey(pk)?.reachableUnderlays.toList() ??
      const <Underlay>[];

  /// The records of the paths to [pk], with their delivery scores (GNA,
  /// decision 45), as they stand now, the PAN's first, then the LAN's and the
  /// WAN's: for tests, an application having no use for them.
  @visibleForTesting
  List<PathRecord> pathRecords(Uint8List pk) =>
      _pathScores.recordsOf(_pubkeyToHex(pk));

  /// The public `ip:port` at which the layer observes the connected peer — the
  /// source address of its live, attested UDP session, the WAN session's where
  /// the peer holds one on each IP underlay — or null when the peer is
  /// reachable over no IP underlay (GNA §4.3, `observedPeerAddress(pk) →
  /// Address | webrtc | null`, behind `peer_address/2`), behind
  /// [WanApi.observedPeerAddress]. This profile hosts no WebSocket server, so
  /// it never answers `webrtc`. Not the
  /// dial-book address, which GLP supplies or a session observed earlier
  /// (GNA, 2026-10-11, Task C).
  ObservedAddress? _observedPeerAddress(Uint8List pubkey) {
    final peer = _peersState.getPeerByPubkey(pubkey);
    if (peer == null) return null;
    for (final session in const [PeerTransport.wan, PeerTransport.lan]) {
      if (!peer.reachableUnderlays.contains(session.underlay)) continue;
      final observed = _observedAddressOn(session, pubkey);
      if (observed != null) return ObservedAddress.ip(observed);
    }
    return null;
  }

  /// The `ip:port` of [pubkey]'s path of the IP [session], or null when it
  /// holds none.
  String? _observedAddressOn(PeerTransport session, Uint8List pubkey) {
    final udp = _udpService;
    final peerId = udp?.pathIdFor(session, _pubkeyToHex(pubkey));
    if (udp == null || peerId == null) return null;
    final remote = udp.getRemoteAddress(peerId);
    return remote == null
        ? null
        : observedAddressString(remote.ip, remote.port);
  }

  /// Record the address at which the layer observes a known peer's
  /// authenticated WAN session as that peer's recorded WAN address (spec
  /// `docs/GLP_Networking_API/sections/ip.tex` §Connectivity and Address: "the
  /// latest, whether GLP supplied it or the layer observed it, replaces the
  /// earlier"). Recorded through the path [_putPeerAddress] uses, so it is
  /// persisted the same way. Only a key already in the known set is recorded
  /// (never created here), and only a WAN session: a LAN contact is never the
  /// WAN address.
  ///
  /// Nothing is recorded before the first read of the local network
  /// ([_localNetworkRead]): until then [_ipUnderlayFor] classifies every
  /// address as WAN, so a LAN session would be recorded as the WAN address.
  void _recordObservedWanAddress(Uint8List pubkey) {
    if (!_localNetworkRead) return;
    final pubkeyHex = _pubkeyToHex(pubkey);
    if (!store.state.knownPeers.known.containsKey(pubkeyHex)) return;
    if (!_noiseSessions.hasSession(PeerTransport.wan, pubkey)) return;
    final observed = _observedAddressOn(PeerTransport.wan, pubkey);
    final parsed = observed == null ? null : parseAddressString(observed);
    if (parsed == null) return;
    // A path's session is fixed when the path opens, so a LAN peer that
    // reached us before the local network was read holds a WAN path at its
    // LAN address. The address must be WAN contact under the prefixes now in
    // force, or it is not the WAN address.
    if (_ipSessionFor(parsed.ip.toInternetAddress()) != PeerTransport.wan) return;
    final address = parsed.toAddressString();
    if (store.state.knownPeers.known[pubkeyHex] == address) return;
    store.dispatch(AssociateUdpAddressAction(
      publicKey: pubkey,
      address: address,
    ));
    store.dispatch(KnownPeerAddressUpdatedAction(
      pubkeyHex: pubkeyHex,
      udpAddress: address,
    ));
  }

  /// Feed the networking layer a peer's current public `ip:port`, learned at
  /// the GLP level (from a rendezvous agent or a BLE-adjacent friend). The
  /// layer records it in its dial book for [send] and reconnection, creating a
  /// dial-book entry even for a peer it has not yet met. Spec
  /// `docs/GLP_Networking_API/sections/ip.tex` §Connectivity and Address.
  ///
  /// [address] must be a non-empty `ip:port` (IPv4, or bracketed IPv6 as
  /// `[ip]:port`); it is canonicalized before storage. An unparseable address
  /// is rejected with an [ArgumentError]. This call only ever *supplies* an
  /// address — it never clears one; stored addresses are cleared only when the
  /// peer itself reports it no longer has one.
  void _putPeerAddress(Uint8List pubkey, String address) {
    final parsed = parseAddressString(address);
    if (parsed == null) {
      throw ArgumentError.value(address, 'address', 'not a valid ip:port');
    }
    store.dispatch(AssociateUdpAddressAction(
      publicKey: pubkey,
      address: parsed.toAddressString(),
    ));
    // Supplying an address also supplies the key: the peer joins the known
    // set (recognition + persisted dial book).
    store.dispatch(KnownPeerAddressUpdatedAction(
      pubkeyHex: _pubkeyToHex(pubkey),
      udpAddress: parsed.toAddressString(),
    ));
    _scoreAddressGiven(pubkey, parsed);
    _rematchLanInstances();
  }

  /// GLP gave [address] as [pubkey]'s: it has a record, under the underlay it
  /// is dialed on, if this layer runs it.
  void _scoreAddressGiven(Uint8List pubkey, AddressInfo address) {
    final underlay = _ipUnderlayFor(address.ip.toInternetAddress());
    if (underlay == null) return;
    _pathScores.addressLearned(_pubkeyToHex(pubkey), underlay,
        address.toAddressString(), PathSource.glp);
  }

  /// Supply a peer's public key to the layer without an address. The key
  /// joins the known set: BLE Closed mode recognizes it (spec §Cold-Call
  /// Trust Levels — the layer recognizes only keys GLP supplies, never a
  /// friendship record), per-slot BLE scan filters cover it, and reconnection
  /// sweeps include it once an address is known.
  void putKnownPeer(Uint8List pubkey) {
    store.dispatch(KnownPeerPutAction(_pubkeyToHex(pubkey)));
    store.dispatch(PeerIdentityRegisteredAction(publicKey: pubkey));
    _rematchLanInstances();
  }

  /// Withdraw a peer's key from the known set. The layer stops recognizing
  /// it in Closed mode, drops its scan filters and dial-book entry, no
  /// longer reconnects to it, and ends its live sessions now.
  void removeKnownPeer(Uint8List pubkey) {
    store.dispatch(KnownPeerRemovedAction(_pubkeyToHex(pubkey)));
    // Clear the peer's recorded address too (an empty address clears it), so
    // neither a send nor a re-supplied key dials it again.
    store.dispatch(AssociateUdpAddressAction(publicKey: pubkey, address: ''));
    _endLiveSessions(pubkey);
    _pathScores.release(_pubkeyToHex(pubkey));
  }

  /// End every live session with [pubkey] now: its PAN leg (both GATT legs),
  /// its LAN session and its WAN session with their paths. The messages each
  /// carries fail on its lane and return to the sender's queue; reachability
  /// drops per underlay as the store reports the sessions ended.
  void _endLiveSessions(Uint8List pubkey) {
    final hex = _pubkeyToHex(pubkey);
    _bleMessageSender.abandonPeer(hex);
    for (final session in ipSessions) {
      _messageSenderFor(session).abandonPeer(hex);
    }
    final peer = _peersState.getPeerByPubkeyHex(hex);
    if (peer != null) {
      final key = _handshakePairKey(PeerTransport.bleDirect, pubkey);
      _handshakeRetransmits.remove(key)?.cancel();
      _attestationDeadlines.remove(key)?.timer.cancel();
      _attestedOn.remove(key);
      _noiseSessions.reset(PeerTransport.bleDirect, pubkey);
      _disconnectStaleBle(peer);
    }
    _endIpSession(pubkey, 'its key was removed');
  }

  // ===== Signing primitives =====
  //
  // Spec `docs/GLP_Networking_API/sections/system-predicates.tex`: signing and
  // verification are not themselves on the seam. The runtime realizes Secure
  // GLP's `sign(Term?, Sig)` and `verify(Term?, Sig?, Key?)` over these two
  // functions, which take and return bytes — the layer never learns about
  // modules, as it never learns about "friend". The layer holds the private
  // key, which is why the primitives live here and not above it.
  //
  // Both are synchronous: Ed25519 over native libsodium is pure CPU work
  // (~5-10 ms on Android, ~1-3 ms on iOS). A pure-Dart implementation was
  // measured at 150-200 ms per verification on Android, which is why the
  // native binding is kept rather than replaced.

  /// Detached Ed25519 signature over [message] under this layer's identity
  /// key. Spec summary table: `sign(bytes) -> signature`.
  Uint8List sign(Uint8List message) => _protocolHandler.signBytes(message);

  /// Whether [signature] is [signer]'s detached Ed25519 signature over
  /// [message]. Spec summary table: `verify(pk, bytes, signature) -> bool`.
  ///
  /// Returns false on any malformed input rather than throwing: a bad
  /// signature and an unparseable one are the same answer to the caller.
  bool verify(Uint8List signer, Uint8List message, Uint8List signature) =>
      _protocolHandler.verifyBytes(
        signature: signature,
        message: message,
        publicKey: signer,
      );

  /// Get peer by public key - from Redux store
  PeerState? getPeer(Uint8List pubkey) => _peersState.getPeerByPubkey(pubkey);

  /// Get latest RSSI for a peer (BLE only)
  int? getRssiForPeer(Uint8List pubkey) {
    final peer = _peersState.getPeerByPubkey(pubkey);
    return peer?.rssi;
  }

  /// Whether BLE — the PAN underlay's carrier — runs and is available.
  bool get isBleEnabled => _bleAvailable;

  /// Whether UDP — the LAN and WAN underlays' carrier — runs and is available.
  bool get isUdpEnabled => _udpAvailable;

  /// The cold-call trust level of [underlay] (GNA §2.7), which the layer
  /// enforces. Closed until GLP sets it with [ProximityApi.setTrustLevel].
  /// The two proximity underlays carry their own levels, so an agent may
  /// answer strangers over one while ignoring them over the other.
  ColdCallTrustLevel _trustLevelOf(ProximityUnderlay underlay) =>
      store.state.settings.trustLevelOf(underlay);

  /// The responder's trust check on a handshake's first message (GNA §2.6:
  /// "The responder enforces the trust level: under Closed trust, and on the
  /// WAN except on a rendezvous server, it answers an IK first message only
  /// from a key in the known-peer set, and answers no XX first message, so a
  /// stranger never learns its key").
  ///
  /// An IK first message is answered from a known key on every underlay, and
  /// from any key on a proximity underlay under Open trust. An XX first
  /// message is answered only under Open trust on a proximity underlay, from
  /// the key the ANNOUNCE on the same connection claimed: "the peers exchange
  /// ANNOUNCE first and run Noise XX ... and each verifies the delivered key
  /// against the key ANNOUNCE claimed". IP contact is LAN contact when its
  /// source address lies within one of the agent's own local prefixes, and
  /// WAN contact otherwise (GNA §2.7); contact whose source falls under no
  /// underlay this layer runs is refused outright, there being no session to
  /// be had with it (GNA, 2026-10-11, Q1).
  ///
  /// On a WebRTC path ([peerId]), keyed by the peer's key from the card, only
  /// that key is answered, whatever the trust level: a handshake of another
  /// key in its channel is refused and the path closed, as one this side
  /// would start toward another key there is ([_ensureNoiseSession]).  A UDP
  /// path is not checked so: one dialed by address has no key until its
  /// handshake.
  bool _acceptsHandshakeFrom(
    NoisePattern pattern,
    Uint8List remotePubkey,
    PeerTransport transport,
    String? peerId,
  ) {
    if (peerId != null && _refusesOnWebRtcPath(peerId, remotePubkey)) {
      return false;
    }
    switch (transport) {
      case PeerTransport.bleDirect:
        final open = store.state.settings.isOpenOn(ProximityUnderlay.pan);
        if (pattern == NoisePattern.ik) {
          return open || _isKnownPeerPubkey(remotePubkey);
        }
        final announced =
            peerId == null ? null : _bleService?.getPubkeyForPeerId(peerId);
        return open &&
            announced != null &&
            listEquals(announced, remotePubkey);
      case PeerTransport.lan:
      case PeerTransport.wan:
        final lanOpen = transport == PeerTransport.lan &&
            store.state.settings.isOpenOn(ProximityUnderlay.lan);
        if (pattern == NoisePattern.ik) {
          return lanOpen || _isKnownPeerPubkey(remotePubkey);
        }
        return lanOpen &&
            peerId ==
                UdpTransportService.pathId(
                    transport, _pubkeyToHex(remotePubkey));
    }
  }

  /// Whether [pathId] is a path the WebRTC carrier holds whose key, the one
  /// of the card, is not [pubkey]; such a path is closed, as a channel that
  /// carries a handshake of a key other than its card's.
  bool _refusesOnWebRtcPath(String pathId, Uint8List pubkey) {
    if (!(_webRtc?.hasPath(pathId) ?? false)) return false;
    if (UdpTransportService.parsePathId(pathId)?.pubkeyHex ==
        _pubkeyToHex(pubkey)) {
      return false;
    }
    debugPrint('[noise] A handshake of ${_pubkeyToHex(pubkey)} on the WebRTC '
        'path $pathId: refused, and the path closed');
    unawaited(_disconnectIpPath(pathId));
    return true;
  }

  /// Whether a clear ANNOUNCE on [transport] is answered: only on a
  /// proximity underlay under Open trust, the identity bootstrap of a first
  /// contact (GNA §2.5: "only the ANNOUNCE of a first contact under Open
  /// trust travels before the handshake"; Trust gating: "Under Closed trust
  /// ... an ANNOUNCE arriving before a handshake is ignored and its
  /// connection dropped"). Over IP that is LAN contact, by its source address
  /// (GNA §2.7); WAN contact is initiated by address with the peer's key
  /// already expected, and has no ANNOUNCE before its handshake.
  bool _acceptsClearAnnounce(PeerTransport transport) => switch (transport) {
        PeerTransport.bleDirect =>
          store.state.settings.isOpenOn(ProximityUnderlay.pan),
        PeerTransport.lan =>
          store.state.settings.isOpenOn(ProximityUnderlay.lan),
        PeerTransport.wan => false,
      };

  /// The pattern this side runs as initiator toward [pubkey] (GNA §2.6): IK
  /// "when the initiator expects a specific responder key": for a known peer
  /// (a recognized proximity token being a known peer's), for a rendezvous
  /// server, and on every WAN connection; XX only for a first contact with
  /// an unrecognized presence under Open trust, after ANNOUNCE.
  NoisePattern _patternToward(PeerTransport transport, Uint8List pubkey) {
    if (_isKnownPeerPubkey(pubkey) ||
        _isRendezvousPubkeyHex(_pubkeyToHex(pubkey))) {
      return NoisePattern.ik;
    }
    if (transport == PeerTransport.wan) return NoisePattern.ik;
    return NoisePattern.xx;
  }

  bool get _runsPan => underlays.contains(Underlay.pan);
  bool get _runsLan => underlays.contains(Underlay.lan);
  bool get _runsWan => underlays.contains(Underlay.wan);

  /// Whether the layer runs an IP underlay, and so the UDP carrier.
  bool get _runsIp => _runsLan || _runsWan;

  /// The underlay of an IP session with a peer at [address] (GNA, 2026-10-11,
  /// Q1): [Underlay.lan] when the layer runs the LAN and the address lies
  /// within one of the agent's own local prefixes, else [Underlay.wan] when it
  /// runs the WAN, else none --- the layer holds no session with that peer.
  /// "A LAN connection and a WAN connection are both IP connections; the layer
  /// tells them apart by whether the peer's address is on the agent's own
  /// local network" (spec §Networking API); the prefixes come from the
  /// interface enumeration behind [WanApi.networkIdentity], and an address not known
  /// is not known to be local.
  Underlay? _ipUnderlayFor(InternetAddress? address) {
    if (_runsLan &&
        address != null &&
        store.state.localNetwork.network.containsAddress(address)) {
      return Underlay.lan;
    }
    if (_runsWan) return Underlay.wan;
    return null;
  }

  /// The IP session of a path to [address]: [PeerTransport.lan] or
  /// [PeerTransport.wan] as [_ipUnderlayFor] classifies it, or null when it
  /// falls under no underlay this layer runs.  The UDP carrier asks this once
  /// per path, when the path is opened, and an inbound datagram belongs to
  /// the session of the path its source address is bound to.  This is the
  /// whole of how the layer tells LAN contact from contact from the Internet
  /// at large.
  PeerTransport? _ipSessionFor(InternetAddress? address) =>
      _ipUnderlayFor(address)?.session;

  /// Whether a WebRTC connection whose selected pair is [pair] is the LAN's
  /// (GNA, Section "Browsers", and the implementation notes; WebRTC transport
  /// design, Section 4, "Underlay of a WebRTC session"), the layer running
  /// the LAN: this side's host candidate and the other's host or
  /// peer-reflexive one at a local address ([isLanWebRtcPair]), a `.local`
  /// name or an address withheld for one, which only multicast DNS on the
  /// local network resolves, or an address on this device's local network by
  /// the rule of the UDP sessions ([_ipUnderlayFor]).  The remote's candidate
  /// type is its own say, from its card; its address is what makes the pair
  /// the LAN's.
  bool _isLanPair(WebRtcSelectedPair pair) =>
      _runsLan &&
      isLanWebRtcPair(pair,
          isLocal: (address) =>
              _ipUnderlayFor(address.toInternetAddress()) == Underlay.lan);

  /// Whether [pubkey] holds a Noise session on either IP underlay.
  bool _hasIpSession(Uint8List pubkey) => ipSessions
      .any((session) => _noiseSessions.hasSession(session, pubkey));

  /// Whether currently scanning for BLE devices
  bool get isScanning => _bleService?.isScanning ?? false;

  // ===== Lifecycle =====

  /// Initialize the transport layer.
  ///
  /// This will:
  /// 1. Request required permissions
  /// 2. Initialize enabled transports (BLE and/or UDP)
  /// 3. Set up routing
  ///
  /// Call [start] after this to begin scanning/advertising.
  ///
  /// The persisted queue is read back first (GNA §2.11); a queue that cannot
  /// be read is thrown.
  Future<bool> initialize() async {
    await _persistedQueue.restored;
    if (_initialized) {
      debugPrint('Already initialized');
      return _bleAvailable || _udpAvailable;
    }

    _initialized = true;
    debugPrint('Initializing Grassroots transport');

    bool anyTransportInitialized = false;

    try {
      // BLE carries the PAN.
      if (_runsPan) {
        anyTransportInitialized =
            await _initializeBle() || anyTransportInitialized;
      }

      // UDP carries the LAN and the WAN.
      if (_runsIp) {
        anyTransportInitialized =
            await _initializeUdp() || anyTransportInitialized;
      }

      if (!anyTransportInitialized) {
        debugPrint('No transports could be initialized');
        return false;
      }

      debugPrint(
        'Grassroots transport initialized (BLE: $_bleAvailable, UDP: $_udpAvailable)',
      );

      // Auto-start if configured
      if (config.autoStart) {
        await start();
      }

      return true;
    } catch (e) {
      debugPrint('Failed to initialize: $e');
      return false;
    }
  }

  /// The Bluetooth layer the PAN runs over in place of the platform's, for a
  /// test, set before [initialize]; no permission is asked for it.
  @visibleForTesting
  GrassrootsBluetooth? debugBluetooth;

  /// Initialize BLE transport
  Future<bool> _initializeBle() async {
    try {
      debugPrint('Initializing BLE transport');

      // Reset Redux state so the service sees uninitialized
      store.dispatch(
        BleTransportStateChangedAction(TransportState.uninitialized),
      );

      // Request BLE permissions
      final permResult = debugBluetooth == null
          ? await _permissions.requestPermissions()
          : PermissionResult.granted;
      if (permResult != PermissionResult.granted) {
        debugPrint('BLE permissions not granted: $permResult');
        return false;
      }

      // Create BLE transport service (manages BLE manager + router)
      // The advertisement carries the recognition token and no name (GNA
      // §3.1): the identity is the key pair (§2.1).
      _bleService = BleTransportService(
        identity: _identity,
        store: store,
        grassrootsBluetooth: debugBluetooth,
      );

      // Wire up callbacks BEFORE initialize — the connectionStream is a
      // broadcast stream that drops events with no listener. BLE connections
      // can arrive during initialize() (e.g. iOS central connecting to our
      // peripheral), so the listener must be in place first.
      _setupBleServiceCallbacks();

      // Initialize the service (dispatches state to Redux)
      final success = await _bleService!.initialize();
      if (!success) {
        debugPrint('BLE service initialization returned false');
        _bleService = null;
        return false;
      }

      debugPrint('BLE transport initialized successfully');
      return true;
    } catch (e, stack) {
      debugPrint('Failed to initialize BLE transport: $e');
      debugPrint('Stack trace: $stack');
      _bleService = null;
      return false;
    }
  }

  /// Initialize UDP transport
  Future<bool> _initializeUdp() async {
    try {
      debugPrint('Initializing UDP transport');

      // Reset Redux state so the service sees uninitialized
      store.dispatch(
        UdpTransportStateChangedAction(TransportState.uninitialized),
      );

      // Create UDP transport service
      _udpService = UdpTransportService(
        identity: _identity,
        store: store,
        protocolHandler: _protocolHandler,
        sessionOf: _ipSessionFor,
      );

      // Initialize the service (dispatches state to Redux)
      final success = await _udpService!.initialize();
      if (!success) {
        debugPrint('UDP service initialization returned false');
        _udpService = null;
        return false;
      }

      // Wire up callbacks
      _setupUdpServiceCallbacks();

      // Create hole-punch services using each raw socket.
      _holePunchServices
        ..clear()
        ..addEntries(
          _udpService!.rawSocketsByType.entries.map(
            (entry) => MapEntry(
              entry.key,
              HolePunchService(socket: entry.value),
            ),
          ),
        );

      // Read our own interface addresses in the background; a dial needs one
      // of them for the local end of the pair. The public address is not read
      // here and cannot be: it arrives by rendezvous reflection.
      _localHostAddressFuture = _refreshLocalHostAddresses();

      // Hold a session with each declared rendezvous server, as with a UDP
      // peer, so it can immediately learn or refresh our address.
      _resetRendezvousLogSuppression();
      unawaited(_syncDeclaredRendezvous(reason: 'udp-initialized'));

      debugPrint('UDP transport initialized successfully');
      onUdpInitialized?.call();
      return true;
    } catch (e, stack) {
      debugPrint('Failed to initialize UDP transport: $e');
      debugPrint('Stack trace: $stack');
      _udpService = null;
      return false;
    }
  }

  /// Start scanning and advertising.
  Future<void> start() async {
    if (_started) {
      debugPrint('Already started');
      return;
    }
    if (!_bleAvailable && !_udpAvailable) {
      debugPrint('Cannot start: no transports available');
      return;
    }

    debugPrint('Starting Grassroots transport');

    // Start BLE if available
    if (_bleAvailable) {
      try {
        await _bleService!.start();
        debugPrint('BLE transport started');
      } catch (e) {
        debugPrint('Failed to start BLE: $e');
      }
    }

    // Start UDP if available
    if (_udpAvailable) {
      try {
        await _udpService!.start();
        debugPrint('UDP transport started');
        if (_runsLan) await _startLanDiscovery();
      } catch (e) {
        debugPrint('Failed to start UDP: $e');
      }
    }

    final engine = webRtcEngine;
    if (engine != null) {
      _webRtc = WebRtcCarrier(
        ownPubkeyHex: _pubkeyToHex(_identity.publicKey),
        engine: engine,
        // The ICE servers: the declared rendezvous servers, each as a STUN
        // server at its declared address, read at each card; no TURN.
        stunUrls: () => [
          for (final server in _rendezvousServers.values)
            'stun:${server.address}',
        ],
        isLan: _isLanPair,
      )
        ..onData = _onWebRtcData
        ..onOpened = _onWebRtcOpened
        ..onClosed = _onWebRtcPathClosed;
    }

    _started = true;
    // "Fired on startup" (spec §Connectivity and Address): the public address
    // as it stands, none until a rendezvous server reflects one.
    wan?.onConnectivityStatusChanged?.call(null, _publicAddress);
    // Keep the Android process unfrozen while transports run — a frozen Dart
    // VM goes ANNOUNCE-silent and never dials reverse BLE legs, while its
    // radio links stay up (peers then flap us through their stale sweeps).
    unawaited(TransportForegroundService.start());
    _startAnnounceTimer();
    _startScanTimer();
    if (_udpAvailable) {
      _resetRendezvousLogSuppression();
      unawaited(_syncDeclaredRendezvous(reason: 'transport-started'));
    }
  }

  /// Stop scanning and advertising.
  Future<void> stop() async {
    if (!_started) return;

    debugPrint('Stopping Grassroots transport');
    _started = false;
    unawaited(TransportForegroundService.stop());
    _announceTimer?.cancel();
    _announceTimer = null;
    _scanTimer?.cancel();
    _scanTimer = null;

    final webRtc = _webRtc
      ?..onData = null
      ..onOpened = null
      ..onClosed = null;
    _webRtc = null;
    if (webRtc != null) {
      // The carrier's dispose reports nothing: each path it holds is
      // reported closed here, as UDP's stop reports its own.
      for (final peer in _peersState.peersList) {
        for (final session in ipSessions) {
          final pathId = UdpTransportService.pathId(session, peer.pubkeyHex);
          if (webRtc.hasPath(pathId)) _onWebRtcPathClosed(pathId);
        }
      }
      await webRtc.dispose();
    }

    if (_bleService != null) {
      try {
        await _bleService!.stop();
      } catch (e) {
        debugPrint('Error stopping BLE: $e');
      }
      _noiseSessions.resetTransport(PeerTransport.bleDirect);
    }

    if (_udpService != null) {
      await _stopLanDiscovery();
      try {
        await _udpService!.stop();
      } catch (e) {
        debugPrint('Error stopping UDP: $e');
      }
    }
    // The IP sessions, over UDP or WebRTC.
    for (final session in ipSessions) {
      _noiseSessions.resetTransport(session);
    }
  }

  static Uint8List _hexToBytes(String hex) {
    final bytes = <int>[];
    for (var i = 0; i < hex.length; i += 2) {
      bytes.add(int.parse(hex.substring(i, i + 2), radix: 16));
    }
    return Uint8List.fromList(bytes);
  }

  /// The declared rendezvous server holding [pubkeyHex], or null.
  RendezvousServer? _rendezvousServerFor(String pubkeyHex) =>
      _rendezvousServers[pubkeyHex];

  /// Declare the rendezvous server holding [pubkey] at [address] (GNA §4.3,
  /// `putRendezvousServer(pk, address)`, behind `declare(rendezvous(P, A))`): add
  /// it to the servers the layer connects to, or, for a key declared before,
  /// replace its address.  A session standing with the server is kept; where
  /// none stands, a path toward the replaced address is dropped, so that the
  /// layer dials the address declared.  Throws [ArgumentError] on an
  /// unparseable address or a key that is not 32 bytes.
  void _putRendezvousServer(Uint8List pubkey, String address) {
    final server = RendezvousServer(address, pubkey);
    final previous = _rendezvousServers[server.pubkeyHex];
    _rendezvousServers[server.pubkeyHex] = server;
    _scoreAddressGiven(pubkey, parseAddressString(server.address)!);
    if (previous != null && previous.address != server.address) {
      _resetRendezvousLogSuppression(_rendezvousConfigKey(previous));
      if (!_hasIpSession(server.publicKey)) {
        _endIpSession(server.publicKey, 'its declared address was replaced');
      }
    }
    _resetRendezvousLogSuppression(_rendezvousConfigKey(server));
    if (_udpService != null && _udpAvailable) {
      unawaited(_syncDeclaredRendezvous(configs: [server], reason: 'declared'));
    }
  }

  /// Remove the rendezvous server holding [pubkey] from those the layer
  /// connects to, and end the layer's session with it (GNA §4.3,
  /// `removeRendezvousServer(pk)`, behind `remove(rendezvous(P))`); a key not
  /// declared does nothing.  The heartbeat dials it no more.
  void _removeRendezvousServer(Uint8List pubkey) {
    final removed = _rendezvousServers.remove(_pubkeyToHex(pubkey));
    if (removed == null) return;
    _resetRendezvousLogSuppression(_rendezvousConfigKey(removed));
    _endIpSession(pubkey, 'it is no longer a declared rendezvous server');
    _pathScores.release(_pubkeyToHex(pubkey));
  }

  /// End the IP sessions with [pubkey], on the LAN and on the WAN, and their
  /// paths: their handshakes and their attestation exchanges stop, and the
  /// reachability subscriber reports the peer disconnected over each IP
  /// underlay where it was reachable. An IP underlay on which the peer holds
  /// no path, no session and no authenticated state has nothing to end.  A
  /// WebRTC connection to the peer not yet open ends too, a pending card or
  /// one answered and still connecting, so that it cannot bring the peer
  /// back.
  void _endIpSession(Uint8List pubkey, String reason) {
    final pubkeyHex = _pubkeyToHex(pubkey);
    debugPrint('[udp] Ending the sessions with ${pubkeyHex.substring(0, 8)}: '
        '$reason');
    final peer = _peersState.getPeerByPubkeyHex(pubkeyHex);
    for (final session in ipSessions) {
      if (!_hasIpPath(session, pubkeyHex) &&
          !_noiseSessions.hasSession(session, pubkey) &&
          !(peer?.isAuthenticatedOn(session.underlay) ?? false)) {
        continue;
      }
      final key = _handshakePairKey(session, pubkey);
      _handshakeRetransmits.remove(key)?.cancel();
      _attestationDeadlines.remove(key)?.timer.cancel();
      _attestedOn.remove(key);
      _noiseSessions.reset(session, pubkey);
      store.dispatch(PeerIpSessionChangedAction(
        pubkeyHex: pubkeyHex,
        underlay: session.underlay,
        connected: false,
      ));
      unawaited(
          _disconnectIpPath(UdpTransportService.pathId(session, pubkeyHex)));
    }
    unawaited(_webRtc?.closePeer(pubkeyHex));
  }

  /// Whether a carrier holds [pubkeyHex]'s identified path of the IP
  /// [session]: the WebRTC carrier, or UDP.
  bool _hasIpPath(PeerTransport session, String pubkeyHex) =>
      (_webRtc?.hasPath(UdpTransportService.pathId(session, pubkeyHex)) ??
          false) ||
      (_udpService?.hasPath(session, pubkeyHex) ?? false);

  /// Whether a dial of the known peer [pubkeyHex] to [address] would go over
  /// the WAN to the agent's own public IP of [address]'s family, as a
  /// rendezvous server last reflected one of that family, while the layer
  /// runs the LAN: the peer is behind the same router,
  /// which need not deliver a datagram sent to its own public address, and
  /// the LAN covers it, so no dial is made (GNA decision 52; Section 2.5,
  /// "Heartbeat"; Section 4.3, "Address-change recovery").  False while the
  /// public IP of that family is not known, and for a declared rendezvous
  /// server.
  bool _behindOwnPublicIp(String pubkeyHex, IpAddress address) {
    if (!_runsLan) return false;
    if (_rendezvousServerFor(pubkeyHex) != null) return false;
    final ownIp = _reflectedPublicIps[address.type];
    if (ownIp == null || ownIp != address) return false;
    return _ipSessionFor(address.toInternetAddress()) == PeerTransport.wan;
  }

  /// Send one framed packet on the IP path [pathId]: over the WebRTC carrier
  /// if it holds the path, else over UDP; a peer holding a WebRTC path is
  /// reached over it, a UDP path to it notwithstanding.  False when no
  /// carrier holds it.
  Future<bool> _sendIp(String pathId, Uint8List bytes) {
    final webRtc = _webRtc;
    if (webRtc != null && webRtc.hasPath(pathId)) {
      return webRtc.sendToPeer(pathId, bytes);
    }
    return _udpService?.sendToPeer(pathId, bytes) ?? Future.value(false);
  }

  /// The IP session of the path [pathId], or null when no carrier holds it.
  PeerTransport? _sessionOfIpPath(String pathId) {
    if (_webRtc?.hasPath(pathId) ?? false) {
      return UdpTransportService.parsePathId(pathId)?.session;
    }
    return _udpService?.sessionOfPath(pathId);
  }

  /// Drop the IP path [pathId].  A UDP path is dropped by the UDP service,
  /// whose disconnect event reports it.  A WebRTC connection is closed by its
  /// carrier, which does not report a close it was asked for, so it is
  /// reported here, at once: a report awaiting the close could reset a
  /// session a new card had begun meanwhile.
  Future<void> _disconnectIpPath(String pathId) async {
    final webRtc = _webRtc;
    if (webRtc != null && webRtc.hasPath(pathId)) {
      final closing = webRtc.close(pathId);
      _onWebRtcPathClosed(pathId);
      await closing;
      return;
    }
    await _udpService?.disconnectFromPeer(pathId);
  }

  /// The WebRTC carrier, or [StateError] where there is none: no
  /// [webRtcEngine], or the layer does not run.
  WebRtcCarrier _webRtcCarrier() {
    final webRtc = _webRtc;
    if (webRtc != null) return webRtc;
    throw StateError(webRtcEngine == null
        ? 'this layer has no WebRTC engine'
        : 'the layer does not run');
  }

  /// Start a WebRTC connection toward the known peer [pubkey] and return this
  /// side's card (GNA §4.3, `webRtcCard(pk)`).  A connection standing to the
  /// peer is replaced, and its close, which the carrier does not report, is
  /// reported here, at once, as [_disconnectIpPath] reports one.  Throws
  /// [StateError] with no [webRtcEngine], when the layer does not run, or for
  /// a key not in the known-peer set, then or once the card is made, the
  /// connection then closed.  Behind [WanApi.webRtcCard].
  Future<String> _webRtcCard(Uint8List pubkey) async {
    final webRtc = _webRtcCarrier();
    if (!_isKnownPeerPubkey(pubkey)) {
      throw StateError('${_pubkeyToHex(pubkey)} is not a known peer');
    }
    final hex = _pubkeyToHex(pubkey);
    final replaced = [
      for (final session in ipSessions)
        if (webRtc.hasPath(UdpTransportService.pathId(session, hex)))
          UdpTransportService.pathId(session, hex),
    ];
    final making = webRtc.makeCard(hex);
    replaced.forEach(_onWebRtcPathClosed);
    final card = await making;
    // Removed while the card was made: its removal found no connection to
    // close.
    if (!_isKnownPeerPubkey(pubkey)) {
      await webRtc.closePeer(hex);
      throw StateError('$hex is not a known peer');
    }
    return card;
  }

  /// Complete the WebRTC connection toward [pubkey] from the peer's [card]
  /// (GNA §4.3, `punchWebRtc(pk, card)`); the session follows in the data
  /// channel once it opens ([_onWebRtcOpened]).  Throws [StateError] with no
  /// [webRtcEngine], when the layer does not run, for a key not in the
  /// known-peer set, or when no card toward [pubkey] waits for the peer's,
  /// and [FormatException] when [card] is not a card or the engine rejects
  /// the answer made from it, the card toward [pubkey] then still waiting.
  /// Behind [WanApi.punchWebRtc].
  Future<void> _punchWebRtc(Uint8List pubkey, String card) async {
    final webRtc = _webRtcCarrier();
    if (!_isKnownPeerPubkey(pubkey)) {
      throw StateError('${_pubkeyToHex(pubkey)} is not a known peer');
    }
    await webRtc.complete(_pubkeyToHex(pubkey), card);
  }

  /// A packet arrived on the WebRTC path [pathId], processed in the path's
  /// arrival order (spec §Session Establishment) as a UDP datagram is, in
  /// the session the path belongs to.
  void _onWebRtcData(String pathId, Uint8List data) {
    final identified = UdpTransportService.parsePathId(pathId);
    if (identified == null) return;
    _enqueueRx('webrtc:$pathId', () async {
      try {
        await _messageRouter.processPacket(
          GrassrootsPacket.deserialize(data),
          transport: identified.session,
          ipPeerId: pathId,
        );
      } catch (e) {
        debugPrint('Failed to process WebRTC packet from $pathId: $e');
      }
    });
  }

  /// A WebRTC connection opened, keyed by the peer's key ([pathId]): the side
  /// whose key (hex) is the smaller, the DTLS client, starts the Noise IK
  /// handshake in it, as a dial does, and the other waits for it.  A
  /// connection to a key no longer in the known-peer set is closed, and
  /// nothing is started in it.
  void _onWebRtcOpened(String pathId) {
    final identified = UdpTransportService.parsePathId(pathId);
    if (identified == null) return;
    final pubkey = _hexToBytes(identified.pubkeyHex);
    if (!_isKnownPeerPubkey(pubkey)) {
      unawaited(_webRtc?.close(pathId));
      return;
    }
    if (_pubkeyToHex(_identity.publicKey).compareTo(identified.pubkeyHex) >=
        0) {
      return;
    }
    unawaited(_ensureNoiseSession(
      transport: identified.session,
      recipientPubkey: pubkey,
      peerId: pathId,
    ));
  }

  /// The WebRTC path [pathId] is gone, ended by the peer or by a failure, or
  /// by this side ([_disconnectIpPath], [_webRtcCard]): as a UDP path's
  /// disconnect event, its session is reset and the store told so, which
  /// drops reachability over that underlay alone; the peer's session on the
  /// other IP underlay stands.
  void _onWebRtcPathClosed(String pathId) {
    final identified = UdpTransportService.parsePathId(pathId);
    if (identified == null) return;
    _noiseSessions.reset(
        identified.session, _hexToBytes(identified.pubkeyHex));
    store.dispatch(PeerIpSessionChangedAction(
      pubkeyHex: identified.pubkeyHex,
      underlay: identified.session.underlay,
      connected: false,
    ));
  }

  /// Whether [server] is still declared, at its address: what a dial begun
  /// before a removal or a replacement checks once its session stands.
  bool _isDeclared(RendezvousServer server) =>
      _rendezvousServers[server.pubkeyHex] == server;

  bool _isRendezvousPubkeyHex(String pubkeyHex) =>
      _rendezvousServerFor(pubkeyHex.toLowerCase()) != null;

  String _rendezvousConfigKey(RendezvousServer server) =>
      '${server.pubkeyHex}@${server.address}';

  bool _canDialUdpAddress(AddressInfo address) =>
      _udpService != null &&
      _udpAvailable &&
      _ipUnderlayFor(address.ip.toInternetAddress()) != null &&
      _connectionService.selectBestPairFromAddresses(
            localAddresses: _connectionLocalCandidates(),
            remoteAddresses: [address.toAddressString()],
          ) !=
          null;

  void _resetRendezvousLogSuppression([String? configKey]) {
    if (configKey == null) {
      _lastRendezvousSuppressionLogKey.clear();
      return;
    }

    _lastRendezvousSuppressionLogKey.remove(configKey);
  }

  void _logRendezvousSuppression(String configKey, String key, String message) {
    if (_lastRendezvousSuppressionLogKey[configKey] == key) return;
    _lastRendezvousSuppressionLogKey[configKey] = key;
    debugPrint(message);
  }

  String _describeRendezvousFailure(UdpConnectFailureKind? failureKind) {
    switch (failureKind) {
      case UdpConnectFailureKind.networkUnreachable:
        return 'no usable UDP route';
      case UdpConnectFailureKind.other:
      case null:
        return 'connect failed';
    }
  }

  Future<bool> _enqueueRendezvousTask(Future<bool> Function() task) {
    final completer = Completer<bool>();
    _rendezvousTaskQueue = _rendezvousTaskQueue.catchError((_) {}).then((
      _,
    ) async {
      try {
        completer.complete(await task());
      } catch (e) {
        debugPrint('[rendezvous] Task failed: $e');
        completer.complete(false);
      }
    });
    return completer.future;
  }

  Future<bool> _syncDeclaredRendezvous({
    List<RendezvousServer>? configs,
    String reason = 'sync',
  }) async {
    final targets = configs ?? _rendezvousServers.values.toList();
    if (targets.isEmpty) {
      return Future.value(false);
    }

    final results = <bool>[];
    for (final rendezvous in targets) {
      final configKey = _rendezvousConfigKey(rendezvous);
      final inFlight = _rendezvousSyncInFlight[configKey];
      if (inFlight != null) {
        results.add(await inFlight);
        continue;
      }

      late final Future<bool> syncFuture;
      syncFuture = _enqueueRendezvousTask(() async {
        if (_udpService == null || !_udpAvailable) {
          debugPrint('[rendezvous] Cannot $reason — UDP unavailable');
          return false;
        }

        final rendezvousAddress = _parseSupportedUdpAddress(
          rendezvous.address,
          context: 'rendezvous',
        );
        if (rendezvousAddress == null) {
          return false;
        }

        if (!_canDialUdpAddress(rendezvousAddress)) {
          _logRendezvousSuppression(
            configKey,
            'no-route:${rendezvousAddress.ip.type.name}',
            '[rendezvous] Skipping $reason for '
                '${rendezvous.pubkeyHex.substring(0, 8)}... — no usable '
                '${rendezvousAddress.ip.type == IpAddressType.ipv6 ? "IPv6" : "IPv4"} route',
          );
          return false;
        }

        _lastRendezvousSuppressionLogKey.remove(configKey);

        // A session stands: its heartbeat is ANNOUNCE inside it (GNA §2.5).
        // The server's session is the one its address falls under
        // (decision 8).
        final standing = _ipSessionFor(rendezvousAddress.ip.toInternetAddress());
        if (standing != null &&
            _noiseSessions.hasSession(standing, rendezvous.publicKey)) {
          await _announceInSession(standing, rendezvous.publicKey);
          _resetRendezvousLogSuppression(configKey);
          debugPrint(
            '[rendezvous] Announced inside the standing session '
            '(${rendezvous.pubkeyHex.substring(0, 8)}..., $reason)',
          );
          return true;
        }

        // Otherwise the path, then Noise IK with the key GLP declared the
        // server by (GNA §2.6: "for a rendezvous server, whose key GLP
        // declared").
        if (!_isDeclared(rendezvous)) return false;
        final session = await _ensureUdpConnection(
          rendezvous.pubkeyHex,
          rendezvous.address,
        );
        final success = session != null &&
            await _ensureNoiseSession(
              transport: session,
              recipientPubkey: rendezvous.publicKey,
              peerId:
                  UdpTransportService.pathId(session, rendezvous.pubkeyHex),
            );
        if (success && !_isDeclared(rendezvous)) {
          // Removed, or its address replaced, while the dial ran.
          if (_rendezvousServerFor(rendezvous.pubkeyHex) == null) {
            _endIpSession(rendezvous.publicKey,
                'it was removed while the layer dialed it');
          }
          return false;
        }
        if (success) {
          _resetRendezvousLogSuppression(configKey);
          debugPrint(
            '[rendezvous] Session established '
            '(${rendezvous.pubkeyHex.substring(0, 8)}..., $reason)',
          );
          return true;
        }

        final failureKind = _udpService!.lastConnectFailureKind;
        debugPrint(
          '[rendezvous] Failed to connect '
          '(${rendezvous.pubkeyHex.substring(0, 8)}..., $reason): '
          '${_describeRendezvousFailure(failureKind)}',
        );
        return false;
      }).whenComplete(() {
        if (identical(_rendezvousSyncInFlight[configKey], syncFuture)) {
          _rendezvousSyncInFlight.remove(configKey);
        }
      });

      _rendezvousSyncInFlight[configKey] = syncFuture;
      results.add(await syncFuture);
    }

    return results.any((result) => result);
  }

  /// Whether the attached local network has been read at least once. The
  /// store cannot tell an unread network from a read one with none attached:
  /// both are [LocalNetwork.none].
  bool _localNetworkRead = false;

  /// Completed once the first read of the attached local network has landed
  /// in the store.
  final Completer<void> _localNetworkReadEvent = Completer<void>();

  /// The last fingerprint read that was not null: the local network the agent
  /// was last attached to, which a read from none (null to a fingerprint) is
  /// compared with ([_refreshLocalNetwork]).
  String? _lastAttachedNetworkId;

  /// Completes once the first read of the attached local network has landed
  /// in the store, whatever it read, for a test: the event a test waits on
  /// before it injects prefixes the read would otherwise overwrite, or before
  /// it asserts on what was read.  A fingerprint is no such event: it is
  /// null on a host with only loopback and link-local addresses (Dan,
  /// 2026-12-20).
  @visibleForTesting
  Future<void> get debugLocalNetworkRead => _localNetworkReadEvent.future;

  /// Read the attached local network and, if it differs from the held one,
  /// record it and tell the runtime.
  ///
  /// The layer's own emission point for [WanApi.onNetworkChanged], separate from the
  /// public-address one: the two facts are independent, so neither refresh
  /// implies the other. Called at construction, on every connectivity event
  /// (before the event is filtered — the local network can change while the
  /// connection type does not), and on the heartbeat tick, which catches a
  /// change the platform reports through no event at all.
  ///
  /// A move from one local network to another, the connection type
  /// unchanged (one Wi-Fi for another, a phone's hotspot among them),
  /// restarts the UDP transport and LAN discovery as a change of type does:
  /// the socket and every path on it belong to the network left, the sweep
  /// re-dials the known peers and the declared rendezvous servers from the
  /// new one (GNA ip.tex, "Address-change recovery"), and the LAN presence
  /// and browsing are for the network the agent is on (GNA proximity.tex).
  /// The first network read, and a loss of every network, which the
  /// connection type reports, restart nothing here.  A read from none (null
  /// to a fingerprint) restarts when the network is another than the one the
  /// agent was last attached to, the last fingerprint read that was not null:
  /// a move from one network to another whose reads passed through none, the
  /// connection type the same throughout (Wi-Fi A, a read while only the
  /// link-local address is up, Wi-Fi B), is a move like any other.  A return
  /// to the network it left restarts nothing here: the connection type
  /// reports it, from `none` to its type, and restarts on it, once (review of
  /// 9c9d40488, M2).
  ///
  /// A change of the prefixes alone, the fingerprint the same (a link-local
  /// address that comes or goes, which the fingerprint leaves out), is
  /// recorded, the prefixes deciding LAN contact, and is no change of local
  /// network: the runtime is told nothing, the spec's callback being "when
  /// the fingerprint changes", and nothing restarts (Dan, 2026-12-20).  Until
  /// 2026-12-20 every change of the prefixes changed the fingerprint, and
  /// both were told and restarted on any change.
  Future<void> _refreshLocalNetwork() async {
    final network = await _readLocalNetwork();
    final firstRead = !_localNetworkRead;
    _localNetworkRead = true;
    final previous = store.state.localNetwork.network;
    if (network == previous) {
      if (!_localNetworkReadEvent.isCompleted) _localNetworkReadEvent.complete();
      return;
    }

    store.dispatch(LocalNetworkChangedAction(network));
    if (!_localNetworkReadEvent.isCompleted) _localNetworkReadEvent.complete();
    debugPrint(
      '[local-network] ${previous.networkId} -> ${network.networkId} '
      '(prefixes: ${network.prefixes.join(', ')})',
    );
    if (network.networkId == previous.networkId) return;
    if (!firstRead) _pathScores.networkChanged(DateTime.now());
    wan?.onNetworkChanged?.call(previous.networkId, network.networkId);

    final lastAttached = _lastAttachedNetworkId;
    if (network.networkId != null) _lastAttachedNetworkId = network.networkId;
    // A move: from one network to another, or from none to another than the
    // last one attached.  Until the review's M2 (2026-12-20), only the first:
    // `previous.networkId != null && network.networkId != null`.
    final moved = network.networkId != null &&
        (previous.networkId != null ||
            (lastAttached != null && lastAttached != network.networkId));
    if (moved && _runsIp && _started) {
      debugPrint(
        'Local network changed: ${previous.networkId} -> '
        '${network.networkId} — restarting UDP transport',
      );
      _scheduleUdpRestart();
    }
  }

  /// Read the local network now, as the heartbeat does, for a test.
  @visibleForTesting
  Future<void> debugRefreshLocalNetwork() => _refreshLocalNetwork();

  /// Whether the layer holds an IP session, LAN or WAN, with [pubkey], for a
  /// test.
  @visibleForTesting
  bool debugHasIpSession(Uint8List pubkey) => _hasIpSession(pubkey);

  /// Queue a restart of the UDP transport behind any transport update in
  /// flight, unless one is queued and has not begun.
  void _scheduleUdpRestart() {
    debugUdpRestartsScheduled++;
    if (_udpRestartQueued) return;
    _udpRestartQueued = true;
    final previous = _transportUpdateLock ?? Future.value();
    _transportUpdateLock = previous.then((_) {
      _udpRestartQueued = false;
      return _restartUdpAfterNetworkChange();
    });
  }

  void _seedConnectivityState() {
    unawaited(() async {
      try {
        final results = await Connectivity().checkConnectivity();
        final ipResults = _normalizeConnectivityResults(results);
        _lastConnectivityResults ??= ipResults;
        store.dispatch(
          NetworkConnectionTypeUpdatedAction(
            _connectionTypeFromResults(ipResults),
          ),
        );
      } catch (e) {
        debugPrint('Failed to read initial connectivity state: $e');
      }
    }());
  }

  List<ConnectivityResult> _normalizeConnectivityResults(
    List<ConnectivityResult> results,
  ) {
    final ipResults =
        results.where((r) => r != ConnectivityResult.bluetooth).toList();
    if (ipResults.isEmpty) {
      return [ConnectivityResult.none];
    }
    return ipResults;
  }

  NetworkConnectionType _connectionTypeFromResults(
    List<ConnectivityResult> results,
  ) {
    if (results.contains(ConnectivityResult.none)) {
      return NetworkConnectionType.offline;
    }
    if (results.contains(ConnectivityResult.wifi)) {
      return NetworkConnectionType.wifi;
    }
    if (results.contains(ConnectivityResult.mobile)) {
      return NetworkConnectionType.cellular;
    }
    if (results.contains(ConnectivityResult.ethernet)) {
      return NetworkConnectionType.ethernet;
    }
    if (results.contains(ConnectivityResult.vpn)) {
      return NetworkConnectionType.vpn;
    }
    return NetworkConnectionType.other;
  }

  void _clearDiscoveredPublicConnectivity() {
    _localHostAddressGeneration++;
    final lost = _publicAddress;
    _publicAddress = null;
    _reflectedPublicIps.clear();
    _localHostAddresses = const [];
    _localHostAddressFuture = null;
    store.dispatch(ClearPublicConnectivityAction());
    // Spec §Connectivity and Address: "loss: new=null" --- every address
    // change is reported, a loss included.
    if (lost != null) wan?.onConnectivityStatusChanged?.call(lost, null);
  }

  /// Handle network connectivity changes (WiFi ↔ cellular, etc.).
  ///
  /// When the network changes, our UDP socket is bound to the old interface
  /// and every UDP path, with the session on it, is dead. We need to:
  /// 1. Tear down the old UDP service (dead socket, dead connections)
  /// 2. Re-initialize with a new socket on the new interface
  /// 3. Re-discover public address (new IP from new network)
  /// 4. Re-register with the declared rendezvous servers
  /// 5. Re-connect to known peers
  void _onConnectivityChanged(List<ConnectivityResult> results) {
    // Filter out irrelevant connection types like bluetooth
    // which just indicate a BLE device connected/disconnected, not an IP network change.
    // If we don't filter this, every BLE connection change tears down the UDP transport!
    final ipResults = _normalizeConnectivityResults(results);
    store.dispatch(
      NetworkConnectionTypeUpdatedAction(_connectionTypeFromResults(ipResults)),
    );

    // Independent of everything below: the attached local network can change
    // while the connection type and the public address do not (one Wi-Fi
    // network swapped for another), so this refresh precedes every filter.
    unawaited(_refreshLocalNetwork());

    // Ignore the first notification (initial state, not a change)
    if (_lastConnectivityResults == null) {
      _lastConnectivityResults = ipResults;
      return;
    }

    // Ignore if nothing meaningful changed
    if (_connectivityResultsEqual(_lastConnectivityResults!, ipResults)) return;
    _lastConnectivityResults = ipResults;
    _pathScores.networkChanged(DateTime.now());
    _clearDiscoveredPublicConnectivity();

    // If we lost all connectivity, nothing to do — connections will fail naturally.
    if (ipResults.contains(ConnectivityResult.none)) {
      debugPrint('Network lost — UDP connections will fail');
      return;
    }

    if (!_runsIp) {
      debugPrint(
        'Network changed while the layer runs no IP underlay — cleared '
        'cached public connectivity',
      );
      return;
    }

    debugPrint(
      'Network changed: $ipResults (raw: $results) — restarting UDP transport',
    );

    // Serialize with other transport updates to prevent overlapping init/dispose
    _scheduleUdpRestart();
  }

  /// Restart UDP transport after a network change.
  Future<void> _restartUdpAfterNetworkChange() async {
    if (!_runsIp) return;
    if (!_started) return;

    // Tear down old UDP service completely
    for (final service in _holePunchServices.values) {
      service.dispose();
    }
    _holePunchServices.clear();

    await _stopLanDiscovery();
    if (_udpService != null) {
      for (final session in ipSessions) {
        _noiseSessions.resetTransport(session);
      }
      await _udpService!.dispose();
      _udpService = null;
    }

    _clearDiscoveredPublicConnectivity();
    store.dispatch(
      UdpTransportStateChangedAction(TransportState.uninitialized),
    );

    // Mark UDP peers as disconnected (connections are dead): on the LAN where
    // a LAN session stood, and on the WAN where a WAN session stood or a WAN
    // address is recorded.
    for (final peer in _peersState.peersList) {
      if (peer.lanAuthenticated) {
        store.dispatch(PeerIpDisconnectedAction(peer.publicKey, Underlay.lan));
      }
      if (peer.wanAuthenticated || peer.udpAddress != null) {
        store.dispatch(PeerIpDisconnectedAction(peer.publicKey, Underlay.wan));
      }
    }

    // Re-initialize UDP on the new network interface
    final success = await _initializeUdp();
    if (!success) {
      debugPrint('Failed to re-initialize UDP after network change');
      return;
    }

    if (_udpAvailable) {
      await _udpService!.start();
      if (_runsLan) await _startLanDiscovery();
    }

    await _waitForLocalHostAddresses();

    await _reconnectKnownPeers(reason: 'connectivity-changed');
  }

  /// Walk every known peer with a dial-book address and bring it back online
  /// by dialing its recorded address (spec §Connectivity and Address,
  /// "Address-change recovery"), at once after a connectivity change; the
  /// heartbeat sweeps the unreachable ones on every tick ([_sweepKnownPeers]).
  /// Idempotent — already-connected peers are skipped by
  /// [_connectToPeerViaUdp]; who those peers are is GLP's supply.
  Future<void> _reconnectKnownPeers({required String reason}) async {
    if (!_udpAvailable) return;

    final dialBook = store.state.knownPeers.dialBook;
    if (dialBook.isEmpty) return;

    debugPrint(
      '[reconnect] Sweeping ${dialBook.length} known UDP peers ($reason)',
    );

    for (final entry in dialBook.entries) {
      final peerAddress =
          _peersState.getPeerByPubkeyHex(entry.key)?.udpAddress ?? entry.value;
      await _connectToPeerViaUdp(entry.key, peerAddress);
    }
  }

  /// Public entry point for triggering a known-peer UDP reconnection sweep.
  /// Chains on the transport update lock so it cannot overlap with a
  /// connectivity-driven or settings-driven restart.
  Future<void> reconnectKnownPeers({required String reason}) {
    final previous = _transportUpdateLock ?? Future.value();
    final next = previous.then((_) => _reconnectKnownPeers(reason: reason));
    _transportUpdateLock = next;
    return next;
  }

  // ===== LAN Discovery (spec §Proximity-Based Discovery, §LAN) =====

  /// Start DNS-SD advertising and browsing once UDP is up. The advertised
  /// SRV record carries the bound UDP port (spec §LAN: "the instance's SRV
  /// record carries the agent's LAN address and bound UDP port"); mDNS
  /// supplies the LAN address. Idempotent; a start failure (e.g. missing
  /// local-network permission on iOS) is logged and leaves the IP transport
  /// untouched.
  Future<void> _startLanDiscovery() async {
    if (_lanDiscovery?.isRunning ?? false) return;
    final udp = _udpService;
    if (udp == null) return;
    final port = udp.localPortForAddressType(InternetAddressType.IPv4) ??
        udp.localPortForAddressType(InternetAddressType.IPv6);
    if (port == null) {
      debugPrint('[lan] no bound UDP port; LAN discovery not started');
      return;
    }
    final lan = LanDiscoveryService(identity: _identity)
      ..onInstanceResolved = _onLanInstanceResolved;
    _lanDiscovery = lan;
    debugLanDiscoveryStarts++;
    try {
      await lan.start(port: port);
    } catch (e) {
      debugPrint('[lan] failed to start LAN discovery: $e');
      _lanDiscovery = null;
    }
  }

  Future<void> _stopLanDiscovery() async {
    _lanResolvedInstances.clear();
    _lanUnanswered.clear();
    final lan = _lanDiscovery;
    _lanDiscovery = null;
    if (lan == null) return;
    try {
      await lan.stop();
    } catch (e) {
      debugPrint('[lan] error stopping LAN discovery: $e');
    }
  }

  /// LAN instances resolved this session, address → (token, seen-at): one
  /// entry per address an instance resolved to, so a peer found at several
  /// addresses at once — its instances of the ports it has left still
  /// advertised beside the one it holds — keeps each of them, and a dial is
  /// sent to all ([_lanAddressesOf]), until an address has gone unanswered
  /// [lanUnansweredRoundsToDrop] handshakes in a row that the peer answered
  /// elsewhere ([_closeLanRound]).
  /// A token outlives its resolution by at most one adjacent slot, so
  /// entries older than two slots are pruned. Kept so a key supplied
  /// *after* its instance resolved (GLP calling [putKnownPeer] while mDNS
  /// is already up) is still recognized — [_rematchLanInstances] replays
  /// the cache whenever the known set grows — and so an instance resolved
  /// under Closed trust is contacted once GLP sets the LAN level Open
  /// ([_setTrustLevel]; spec §Cold-Call Trust Levels: "under Open the agent
  /// contacts or answers unmatched presences on that underlay").
  final Map<String, ({String token, DateTime at})> _lanResolvedInstances =
      {};

  /// A browsed LAN instance resolved (spec §Proximity: recognition before
  /// contact). Cache it for late-arriving keys, then try contact.
  void _onLanInstanceResolved(String token, String address) {
    _pruneLanCache();
    _lanResolvedInstances[address] = (token: token, at: DateTime.now());
    _tryLanContact(token, address);
  }

  /// Drop the cached instances older than two slots, and the unanswered
  /// count of each address no instance left in the cache resolved to, so
  /// that [_lanUnanswered] holds no address the cache does not (re-review
  /// N3).
  void _pruneLanCache() {
    final cutoff =
        DateTime.now().subtract(GrassrootsIdentity.bleSlotDuration * 2);
    _lanResolvedInstances.removeWhere((_, entry) => entry.at.isBefore(cutoff));
    if (_lanUnanswered.isEmpty) return;
    final cached = {
      for (final address in _lanResolvedInstances.keys)
        parseAddressString(address)?.toAddressString() ?? address,
    };
    _lanUnanswered.removeWhere((address, _) => !cached.contains(address));
  }

  /// Every distinct address, within the cache window, that an instance of
  /// the known peer [pubkeyHex] resolved to and that is LAN contact.  An
  /// instance names no port as left: a peer whose UDP transport was rebound
  /// can be found at the port it holds and at ports it has left at once, in
  /// any order, so a LAN dial of the peer sends its handshake to each of them
  /// ([_sendNoiseHandshakePacket]), and the reply from the one it holds
  /// completes it.
  List<AddressInfo> _lanAddressesOf(String pubkeyHex) {
    final cutoff =
        DateTime.now().subtract(GrassrootsIdentity.bleSlotDuration * 2);
    final key = _hexToBytes(pubkeyHex);
    final addresses = <String, AddressInfo>{};
    for (final entry in _lanResolvedInstances.entries) {
      if (entry.value.at.isBefore(cutoff)) continue;
      if (matchLanToken(entry.value.token, [key]) == null) continue;
      final parsed = parseAddressString(entry.key);
      if (parsed == null) continue;
      if (_ipSessionFor(parsed.ip.toInternetAddress()) != PeerTransport.lan) {
        continue;
      }
      addresses.putIfAbsent(parsed.toAddressString(), () => parsed);
    }
    return addresses.values.toList();
  }

  /// How many handshakes in a row may reach a cached LAN address of a peer
  /// and draw no answer from it, while the peer answers at another address,
  /// before the address is dropped (Dan, 2026-12-20: "delete addresses that
  /// do not work anymore, perhaps after a number of times"; a handshake the
  /// peer answers nowhere counts nothing, re-review N1).  One unanswered
  /// handshake can be a datagram lost; three in a row, each of four
  /// transmissions over 5 s, is a port the peer has left.  The count only
  /// drops an address; it delays no dial.
  static const int lanUnansweredRoundsToDrop = 3;

  /// Per cached LAN address, how many handshakes in a row reached it and
  /// drew no answer from it.  Any datagram from the address clears it
  /// ([_lanAddressAnswered]).
  final Map<String, int> _lanUnanswered = {};

  /// Per peer, the IK handshake this side initiated on the LAN and has not
  /// closed: the addresses its transmissions reached and those that answered
  /// while it ran.
  final Map<String, _LanRound> _lanRounds = {};

  /// Called with an address whose unanswered count, or the open handshake
  /// that reached it, a datagram from it has cleared.
  @visibleForTesting
  void Function(String address)? debugOnLanAddressAnswered;

  /// Called with the peer's key, in hex, when a LAN handshake round toward
  /// it closes, its counts made.
  @visibleForTesting
  void Function(String pubkeyHex)? debugOnLanRoundClosed;

  /// The addresses the open LAN handshake round toward [pubkey] has reached,
  /// or null when none is open.
  @visibleForTesting
  Set<String>? debugLanRoundReached(Uint8List pubkey) =>
      _lanRounds[_pubkeyToHex(pubkey)]?.reached.toSet();

  /// A LAN IK handshake toward [pubkeyHex] is initiated: a round of its own,
  /// whose transmissions [_sendLanHandshakeToEveryAddress] records.
  _LanRound _openLanRound(String pubkeyHex) {
    final round = _LanRound();
    _lanRounds[pubkeyHex] = round;
    return round;
  }

  /// A datagram came from [address]: it has answered, so its count of
  /// unanswered handshakes is cleared, and the handshake in flight that
  /// reached it does not count it; a session made at it is such an answer.
  void _lanAddressAnswered(String address) {
    if (_lanUnanswered.isEmpty && _lanRounds.isEmpty) return;
    var cleared = _lanUnanswered.remove(address) != null;
    for (final round in _lanRounds.values) {
      if (round.reached.contains(address) && round.answered.add(address)) {
        cleared = true;
      }
    }
    if (cleared) debugOnLanAddressAnswered?.call(address);
  }

  /// The LAN handshake [round] toward [pubkeyHex] has ended, with a session
  /// or without one.  Where the peer answered in it, a session made
  /// ([sessionMade]) or a datagram from an address it reached, each address
  /// it reached that drew no answer counts one more unanswered handshake: the
  /// peer is elsewhere.  A round the peer answered nowhere counts nothing.
  /// An address at
  /// [lanUnansweredRoundsToDrop] leaves the peer's cache, and with it the
  /// handshake's fan-out ([_lanAddressesOf]) and the heartbeat's redial, and
  /// what of the peer's stands at it is closed.  An address never reached,
  /// or one that has answered since, is kept whatever its age, and the
  /// address a LAN session with the peer stands at is never dropped.
  void _closeLanRound(String pubkeyHex, _LanRound round,
      {required bool sessionMade}) {
    if (!identical(_lanRounds[pubkeyHex], round)) return;
    _lanRounds.remove(pubkeyHex);
    _countLanRound(pubkeyHex, round, sessionMade: sessionMade);
    debugOnLanRoundClosed?.call(pubkeyHex);
  }

  void _countLanRound(String pubkeyHex, _LanRound round,
      {required bool sessionMade}) {
    // A round in which the peer answered nowhere says nothing of which of
    // its addresses still work: the peer may not know this side yet, or be
    // asleep at the port it holds.  It changes no count (re-review N1).
    if (!sessionMade && round.answered.isEmpty) return;
    final udp = _udpService;
    final key = _hexToBytes(pubkeyHex);
    final pathId = UdpTransportService.pathId(PeerTransport.lan, pubkeyHex);
    final standing = udp?.getRemoteAddress(pathId);
    final sessionAt =
        standing != null && _noiseSessions.hasSession(PeerTransport.lan, key)
            ? AddressInfo(standing.ip, standing.port).toAddressString()
            : null;
    final dropped = <String>[];
    for (final address in round.reached.difference(round.answered)) {
      if (address == sessionAt) continue;
      final count = (_lanUnanswered[address] ?? 0) + 1;
      if (count < lanUnansweredRoundsToDrop) {
        _lanUnanswered[address] = count;
        continue;
      }
      _lanUnanswered.remove(address);
      _lanResolvedInstances.removeWhere((cached, entry) =>
          (parseAddressString(cached)?.toAddressString() ?? cached) ==
              address &&
          matchLanToken(entry.token, [key]) != null);
      dropped.add(address);
      udp?.closeLeftAddress(address, pathId);
      _pathScores.lanAddressDropped(pubkeyHex, address);
    }
    if (dropped.isEmpty) return;
    debugPrint('[lan] ${pubkeyHex.substring(0, 8)} did not answer at '
        '${dropped.join(', ')} $lanUnansweredRoundsToDrop handshakes in a '
        'row; dropped');
  }

  /// A known peer's instance resolved at [address] while the peer's LAN path
  /// stands at another address and the two hold no LAN session: the
  /// handshake goes there at once, the IK first message in flight where one
  /// is, a new handshake where none is, so the dead path does not hold it
  /// up until the liveness sweep takes it (device run 13, concern 4: Bob's
  /// new port waited 12 s behind a path to the port he had left).  The path
  /// is not moved.  By the deterministic initiator only, as every LAN dial.
  /// Where the two hold a LAN session, the handshake runs beside it
  /// ([_sendLanHandshakeBesideSession]).
  void _sendLanHandshakeAtOnce(String pubkeyHex, AddressInfo address) {
    final udp = _udpService;
    if (udp == null) return;
    final key = _hexToBytes(pubkeyHex);
    final pathId = UdpTransportService.pathId(PeerTransport.lan, pubkeyHex);
    if (_webRtc?.hasPath(pathId) ?? false) return;
    final standing = udp.getRemoteAddress(pathId);
    if (standing == null) return;
    final target = address.toAddressString();
    final standingAt =
        AddressInfo(standing.ip, standing.port).toAddressString();
    if (standingAt == target) return;
    final peerShort = pubkeyHex.substring(0, 8);
    if (_noiseSessions.hasSession(PeerTransport.lan, key)) {
      debugPrint('[lan] $peerShort resolved at $target while its session '
          'stands at $standingAt; handshake there beside it');
      unawaited(_sendLanHandshakeBesideSession(pubkeyHex, key, address));
      return;
    }
    if (_noiseSessions.initiatesIk(PeerTransport.lan, key)) {
      final payload =
          _noiseSessions.handshakeRetransmitPayload(PeerTransport.lan, key);
      if (payload == null) return;
      debugPrint('[lan] $peerShort resolved at $target while its handshake '
          'is in flight at $standingAt; sent there at once');
      _lanRounds[pubkeyHex]?.reached.add(target);
      _pathScores.handshakeSent(pubkeyHex, Underlay.lan, address: target);
      unawaited(udp.sendToAddress(
          address,
          GrassrootsPacket(type: PacketType.noiseHandshake, payload: payload)
              .serialize()));
      return;
    }
    debugPrint('[lan] $peerShort resolved at $target while its path stands '
        'at $standingAt with no session; handshake at once');
    unawaited(_ensureNoiseSession(
      transport: PeerTransport.lan,
      recipientPubkey: key,
      peerId: pathId,
    ));
  }

  /// The addresses the LAN handshake in flight beside a peer's standing
  /// session goes to, by the peer's key in hex, and the timer of its next
  /// transmission.
  final Map<String, ({Map<String, AddressInfo> at, Timer timer})>
      _lanBesideSession = {};

  /// A known peer resolved at [address] while its LAN session stands at
  /// another: it may have moved there, its session dead with no word of it
  /// (Phones, 2026-12-24, p2-lan-loss step 3: 40 s lost until the liveness
  /// sweep), or the address may be a port it has left, still advertised.  A
  /// new IK handshake goes to [address] alone, "beside" the session, which
  /// carries the pair until the peer answers and is then replaced (GNA,
  /// Implementation Notes); unanswered in a dial's 5 s, it is given up and
  /// the session stays.  Transmitted as a dial's is (GNA, "The handshake").
  Future<void> _sendLanHandshakeBesideSession(
      String pubkeyHex, Uint8List key, AddressInfo address) async {
    void send(AddressInfo to, Uint8List payload) {
      _lanRounds[pubkeyHex]?.reached.add(to.toAddressString());
      unawaited(_udpService?.sendToAddress(
          to,
          GrassrootsPacket(type: PacketType.noiseHandshake, payload: payload)
              .serialize()));
    }

    final running = _lanBesideSession[pubkeyHex];
    if (running != null) {
      final payload =
          _noiseSessions.handshakeRetransmitPayload(PeerTransport.lan, key);
      if (payload == null) return;
      running.at[address.toAddressString()] = address;
      send(address, payload);
      return;
    }

    final payload = await _serializedHandshake(
        _handshakeChainOf(PeerTransport.lan), () async {
      if (!_noiseSessions.hasSession(PeerTransport.lan, key)) return null;
      return _noiseSessions.startHandshake(
        PeerTransport.lan,
        key,
        pattern: NoisePattern.ik,
        peerId: UdpTransportService.pathId(PeerTransport.lan, pubkeyHex),
        besideSession: true,
      );
    });
    // The session went meanwhile, and the heartbeat redials; or another
    // address, resolved in the same moment, started the handshake.
    if (payload == null) {
      if (_lanBesideSession.containsKey(pubkeyHex)) {
        await _sendLanHandshakeBesideSession(pubkeyHex, key, address);
      }
      return;
    }
    final round = _openLanRound(pubkeyHex);
    final at = {address.toAddressString(): address};
    // 0.8, 2.0 and 4.4 s after the first, and the end at 5 s.
    const waits = [800, 1200, 2400, 600];
    void wait(int i) {
      final timer = Timer(Duration(milliseconds: waits[i]), () {
        _lanBesideSession.remove(pubkeyHex);
        if (!identical(
            _noiseSessions.handshakeRetransmitPayload(PeerTransport.lan, key),
            payload)) {
          return; // Answered, or gone with its session.
        }
        if (i == waits.length - 1) {
          _noiseSessions.abandonHandshakeBesideSession(PeerTransport.lan, key);
          _closeLanRound(pubkeyHex, round, sessionMade: false);
          return;
        }
        for (final to in at.values) {
          send(to, payload);
        }
        wait(i + 1);
      });
      _lanBesideSession[pubkeyHex] = (at: at, timer: timer);
    }

    wait(0);
    send(address, payload);
  }

  /// The handshake hash of the session with [pubkey] on [underlay], which
  /// tells one session from another, or null where there is none.
  @visibleForTesting
  Uint8List? debugSessionHash(Underlay underlay, Uint8List pubkey) =>
      _noiseSessions.handshakeHashFor(
          PeerTransport.values.singleWhere((t) => t.underlay == underlay),
          pubkey);

  /// Replay cached LAN instances against the (grown) known set. Called by
  /// [putKnownPeer] and [WanApi.putPeerAddress]; already-connected peers short out
  /// in [_tryLanContact].
  void _rematchLanInstances() {
    if (_lanResolvedInstances.isEmpty) return;
    for (final entry in _lanResolvedInstances.entries.toList()) {
      _tryLanContact(entry.value.token, entry.key);
    }
  }

  /// A token matching a known peer's key feeds the observed address into
  /// dialing directly — never into distribution — and the deterministic
  /// initiator (lexicographically smaller public key, as everywhere) dials;
  /// the other side waits for the inbound connection. The recognized key is
  /// the expected one: [_dialLanMatch] runs Noise IK with it, which
  /// only its holder can answer (GNA §2.6, §3.2).
  ///
  /// An unmatched instance is a cold call: under Open trust the layer contacts
  /// it as well as answering it (spec §Discovery and §Cold-Call Trust Levels —
  /// Open completes the ANNOUNCE exchange and the session handshake with any
  /// unknown contact on the medium). It is [_lanColdCall] that dials, with no
  /// expected key: the key is unset until the peer's ANNOUNCE claims it and the
  /// handshake binds it, exactly as BLE first contact works.
  void _tryLanContact(String token, String address) {
    final matched = matchLanToken(
      token,
      store.state.knownPeers.known.keys.map(_hexToBytes),
    );
    if (matched == null) {
      _lanColdCall(token, address);
      return;
    }
    final pubkeyHex = _pubkeyToHex(matched);
    final peerShort = pubkeyHex.substring(0, 8);
    final parsed = parseAddressString(address);
    if (parsed == null) {
      debugPrint('[lan] unusable address $address for $peerShort');
      return;
    }
    final canonical = parsed.toAddressString();
    debugPrint('[lan] recognized known peer $peerShort at $canonical');
    // A path of the session this address falls under already stands; a
    // session on the other IP underlay does not stand in for it.  The path
    // is not moved to this address, its handshake in flight or not; with no
    // LAN session, the handshake goes to this address at once
    // ([_sendLanHandshakeAtOnce]), and every later transmission too
    // ([_lanAddressesOf]).
    final session = _ipSessionFor(parsed.ip.toInternetAddress());
    if (session == PeerTransport.lan) {
      _pathScores.addressLearned(
          pubkeyHex, Underlay.lan, canonical, PathSource.dnsSd);
    }
    final myHex = _pubkeyToHex(_identity.publicKey);
    if (session != null && _hasIpPath(session, pubkeyHex)) {
      if (session == PeerTransport.lan && myHex.compareTo(pubkeyHex) < 0) {
        _sendLanHandshakeAtOnce(pubkeyHex, parsed);
      }
      return;
    }
    if (myHex.compareTo(pubkeyHex) < 0) {
      unawaited(_dialLanMatch(pubkeyHex, parsed));
    } else {
      debugPrint(
        '[lan] deterministic initiator is $peerShort; waiting for its dial',
      );
    }
  }

  /// Dial a recognized LAN presence at the address its instance resolved to,
  /// with the recognized key expected (Noise IK, GNA §2.6, §3.2).
  ///
  /// The address serves this path only. It is not recorded as the peer's
  /// address: the recorded one is the peer's WAN address, which [send] and the
  /// reconnection sweeps keep dialing once the LAN is left. Dialing through the
  /// recorded address instead would let a WAN candidate win the pair selection
  /// over the LAN one.
  Future<void> _dialLanMatch(String pubkeyHex, AddressInfo parsed) async {
    final udp = _udpService;
    if (udp == null) return;
    final session = _ipSessionFor(parsed.ip.toInternetAddress());
    if (session == null) {
      debugPrint(
        '[lan] ${parsed.toAddressString()} falls under no underlay this layer '
        'runs; not dialing',
      );
      return;
    }
    final pathId = UdpTransportService.pathId(session, pubkeyHex);
    if (_udpConnectInFlight.containsKey(pathId)) return;
    // A standing path is not moved: its handshake may be in flight.
    if (_hasIpPath(session, pubkeyHex)) return;
    final others = [
      for (final address in _lanAddressesOf(pubkeyHex))
        if (address.toAddressString() != parsed.toAddressString())
          address.toAddressString(),
    ];
    debugPrint(
      '[lan] dialing ${pubkeyHex.substring(0, 8)} at '
      '${parsed.toAddressString()}'
      '${others.isEmpty ? '' : '; its handshake also to ${others.join(', ')}'}',
    );
    final connectFuture = udp.connectToPeer(pubkeyHex, parsed.ip, parsed.port);
    _udpConnectInFlight[pathId] = connectFuture;
    String? opened;
    try {
      opened = await connectFuture;
    } finally {
      if (identical(_udpConnectInFlight[pathId], connectFuture)) {
        _udpConnectInFlight.remove(pathId);
      }
    }
    final openedSession =
        opened == null ? null : UdpTransportService.parsePathId(opened);
    if (opened == null || openedSession == null) {
      debugPrint(
        '[lan] could not open a path to ${pubkeyHex.substring(0, 8)} at '
        '${parsed.toAddressString()}',
      );
      return;
    }
    await _ensureNoiseSession(
      transport: openedSession.session,
      recipientPubkey: _hexToBytes(pubkeyHex),
      peerId: opened,
    );
  }

  /// Contact an unmatched LAN instance under Open trust.
  ///
  /// Until 2026-08-02 this was inbound-only — an unmatched peer who recognized
  /// us dialed and we accepted — on the ground that outbound paths are keyed by
  /// the peer's public key, which a cold call does not have. The consequence
  /// was that two mutual strangers on one local network never connected: each
  /// accepted, neither initiated. Sections §Discovery and §Cold-Call Trust
  /// Levels say Open contacts as well as answers, so that was a deviation.
  ///
  /// The key is not needed to dial. A UDP path is keyed by an opaque peer id,
  /// and an unsolicited *inbound* datagram already mints one from the source
  /// address and lets the sender's ANNOUNCE re-key it to their public key
  /// ([UdpTransportService.mapIncomingConnectionToPubkey]). An outbound cold
  /// call is the same thing in the other direction: open the path under the
  /// address, send our signed ANNOUNCE, and let theirs claim it. The expected
  /// static is therefore unset until ANNOUNCE supplies it and the Noise
  /// handshake binds it — the BLE first-contact rule, applied to LAN.
  ///
  /// Both sides dialing is not a problem to prevent: neither knows the other's
  /// key yet, so the deterministic-initiator rule has nothing to order them by.
  /// Each side's ANNOUNCE identifies it to the other, and the existing
  /// handshake glare resolution settles the pair from there.
  void _lanColdCall(String token, String address) {
    final trust = _trustLevelOf(ProximityUnderlay.lan);
    if (trust != ColdCallTrustLevel.open) {
      debugPrint(
        '[lan] unmatched instance $token ignored (lan trust=${trust.name})',
      );
      return;
    }
    final parsed = parseAddressString(address);
    if (parsed == null) {
      debugPrint('[lan] unusable address $address for unmatched $token');
      return;
    }
    final udp = _udpService;
    if (udp == null) {
      debugPrint('[lan] UDP unavailable; cannot cold-call $token');
      return;
    }
    final canonical = parsed.toAddressString();
    if (_ipUnderlayFor(parsed.ip.toInternetAddress()) == null) {
      debugPrint('[lan] $canonical falls under no underlay this layer runs');
      return;
    }
    // A path to that address already exists — identified, or a temp one from
    // their datagram having arrived first. Dialing again would only duplicate
    // it, and whichever ANNOUNCE lands first identifies the peer either way.
    if (udp.peerIdForAddress(canonical) != null) return;

    debugPrint('[lan] cold-calling unmatched instance $token at $canonical');
    unawaited(_lanColdCallAnnounce(canonical, parsed));
  }

  Future<void> _lanColdCallAnnounce(
    String canonical,
    AddressInfo parsed,
  ) async {
    final udp = _udpService;
    if (udp == null) return;
    // The temp peer id IS the canonical address, the same convention the
    // inbound path uses, so their ANNOUNCE re-keys this very path.
    final opened = await udp.connectToAddress(parsed);
    final session = udp.sessionOfPath(canonical);
    if (!opened || session == null) {
      debugPrint('[lan] could not open a path to $canonical');
      return;
    }
    // The first contact's ANNOUNCE, before the XX handshake (GNA §2.5).  It
    // is a call, not an answer: an instance under Closed trust ignores it,
    // and when that instance opens and calls in turn, its ANNOUNCE is still
    // to be answered.
    final sent = await _sendClearAnnounce(session, canonical, call: true);
    debugPrint(
      sent
          ? '[lan] ANNOUNCE sent to $canonical; awaiting theirs'
          : '[lan] ANNOUNCE to $canonical failed to send',
    );
  }

  /// Check if two connectivity result lists are equivalent.
  static bool _connectivityResultsEqual(
    List<ConnectivityResult> a,
    List<ConnectivityResult> b,
  ) {
    if (a.length != b.length) return false;
    final sortedA = List<ConnectivityResult>.from(a)
      ..sort((x, y) => x.index - y.index);
    final sortedB = List<ConnectivityResult>.from(b)
      ..sort((x, y) => x.index - y.index);
    for (var i = 0; i < sortedA.length; i++) {
      if (sortedA[i] != sortedB[i]) return false;
    }
    return true;
  }

  /// Set the cold-call trust level of [underlay] to Open or Closed (GNA
  /// §2.7, §3.1), behind [ProximityApi.setTrustLevel] on that underlay's
  /// sub-object. Until set, both levels are Closed.
  ///
  /// A LAN session and a WAN session are both IP sessions, and only LAN
  /// contact — a source within one of the agent's own local prefixes — is
  /// governed by the LAN level; WAN contact is governed by no level. The two
  /// levels are independent — GLP raises one upon entering a trusted place or
  /// local network and lowers it upon leaving.
  Future<void> _setTrustLevel(
    ProximityUnderlay underlay,
    ColdCallTrustLevel level,
  ) async {
    if (store.state.settings.trustLevelOf(underlay) == level) return;
    store.dispatch(SetColdCallTrustLevelAction(underlay, level));
    // An instance resolved while the LAN level was Closed was ignored and
    // kept; under Open it is contacted now, not at its token's next
    // rotation, up to a slot later.
    if (underlay == ProximityUnderlay.lan &&
        level == ColdCallTrustLevel.open) {
      _pruneLanCache();
      _rematchLanInstances();
    }
  }

  // ===== Hole punching =====

  /// Open a NAT mapping toward [address] and return at once. Spec
  /// `docs/GLP_Networking_API/sections/system-predicates.tex`, backing
  /// `punch_udp/1`.
  ///
  /// [address] is an `ip:port` (IPv4, or bracketed IPv6 as `[ip]:port`); an
  /// unparseable one is rejected with an [ArgumentError], as [WanApi.putPeerAddress]
  /// rejects it. No peer key is named and none is needed: punching is the
  /// mechanism of opening the mapping, and *who* to punch toward, *when*, and
  /// *whether* are GLP's decisions, taken above this line.
  ///
  /// Fire-and-forget by construction. The punch cannot report success — a NAT
  /// mapping opens silently and is observed only by the traffic that later
  /// crosses it — so this returns void and the datagrams continue in the
  /// background. GLP punches and then waits to hear from the peer; it does not
  /// wait on this call. A punch toward an address on an IP family this layer
  /// has no socket for is a no-op.
  void _punchUdp(String address) {
    final parsed = parseAddressString(address);
    if (parsed == null) {
      throw ArgumentError.value(address, 'address', 'not a valid ip:port');
    }
    final service = _holePunchServiceFor(parsed.ip);
    if (service == null) {
      debugPrint(
        '[punch-udp] No hole-punch service for ${parsed.ip.type.name}; '
        'ignoring punch toward ${parsed.toAddressString()}',
      );
      return;
    }
    debugPrint('[punch-udp] Punching toward ${parsed.toAddressString()}');
    unawaited(service.punch(parsed.ip, parsed.port));
  }

  // ===== Places =====

  /// Register a geofence of [radiusMetres] about [centre], or about the
  /// device's current location where [centre] is null, under [place]. Spec
  /// `docs/GLP_Networking_API/sections/system-predicates.tex` and
  /// §Geofencing: `declarePlace(place, centre, radius)`, "the runtime giving
  /// the device's location at the agent's first declaration of the place and
  /// the same centre at a restart".
  ///
  /// Returns the centre registered, the device's location where [centre] was
  /// null, which the runtime keeps; null when the platform refuses, in which
  /// case [place] is left undeclared. A further declaration under the same
  /// name replaces the first.  GLP supplies a name and a radius and receives
  /// no coordinates: the centre crosses the seam to the runtime and reaches no
  /// program.
  ///
  /// Platforms bound how many geofences an application may register, so a place
  /// no longer wanted is passed to [removePlace] rather than left in place;
  /// [dispose] releases whatever is still declared.
  Future<PlaceCentre?> declarePlace(
      String place, PlaceCentre? centre, double radiusMetres) {
    final places = _places;
    if (places == null) {
      throw StateError(
        'declarePlace needs a PlaceGeofenceBackend; none was supplied to '
        'GrassrootsNetwork',
      );
    }
    return places.declarePlace(place, centre, radiusMetres);
  }

  /// End the declaration of [place]: the geofence is unregistered with the
  /// platform. Spec: `removePlace(place)`. Removing a place that is not
  /// declared does nothing.
  Future<void> removePlace(String place) {
    final places = _places;
    if (places == null) {
      throw StateError(
        'removePlace needs a PlaceGeofenceBackend; none was supplied to '
        'GrassrootsNetwork',
      );
    }
    return places.removePlace(place);
  }

  /// Called for each event of a place still declared. Spec: `onPlaceEvent(cb)`.
  /// The runtime routes each onto the stream that place's
  /// `declare(place(Place?, Radius?, Events))` bound.
  ///
  /// Carries `entered` and `exited` as the platform reports crossings,
  /// `unobservable` when the platform stops reporting them, and `observable`
  /// when it resumes. Between the two, no crossing is seen and none is
  /// delivered late.
  ///
  /// A crossing the platform reports for a place already removed or superseded
  /// is dropped, the report being able to race the unregistration; it is
  /// neither queued nor does it reopen the declaration.
  set onPlaceEvent(void Function(String place, PlaceEvent event)? cb) {
    final places = _places;
    if (places == null) {
      // Unsetting the callback where none could be set unsets nothing, so
      // that an agent's dispose, which unsets every callback, does not throw
      // on a platform with no geofencing binding.
      if (cb == null) return;
      throw StateError(
        'onPlaceEvent needs a PlaceGeofenceBackend; none was supplied to '
        'GrassrootsNetwork',
      );
    }
    places.onPlaceEvent = cb;
  }

  /// The places currently declared. Empty when no platform geofencing binding
  /// was supplied.
  Iterable<String> get declaredPlaces => _places?.declaredPlaces ?? const [];

  static const _uuid = Uuid();

  // ===== Messaging =====

  /// Send a message to a specific peer.
  ///
  /// Routes through the best available transport:
  /// 1. Bluetooth (if peer is nearby and BLE is enabled)
  /// 2. UDP (if peer has UDP address and UDP is enabled)
  ///
  /// Returns the id the layer gave the message if it was sent or queued, null
  /// only for invalid input; the recipient's [onMessageReceived] receives
  /// this id as `senderMessageId`.
  /// The message status can be tracked via store.state.messages.
  ///
  /// Transport selection: tries BLE first (preferred for nearby peers),
  /// falls back to UDP; a peer reachable over neither is queued for.
  /// Delivery is confirmed by the recipient's acknowledgment of every
  /// fragment, the last one sent only once the recipient has reassembled and
  /// saved the message — not by the transport write.
  ///
  /// The message is saved in the persisted queue before this returns, and
  /// dropped from it once it is settled, so that the queue survives the
  /// termination of the application (GNA §2.11); a save that fails is
  /// thrown.
  Future<String?> send(Uint8List recipientPubkey, Uint8List payload) async {
    if (recipientPubkey.length != 32) {
      debugPrint('Cannot send: recipient public key must be 32 bytes');
      return null;
    }

    // The layer names every message it sends, never the caller (api.tex,
    // Send payload): a fresh full UUID, which the fragment header carries as
    // a fixed 36-character id.
    final messageId = _uuid.v4();

    await _persistedQueue.add(OutboundQueueEntry(
      recipientHex: _pubkeyToHex(recipientPubkey),
      messageId: messageId,
      payload: payload,
    ));

    // Dispatch sending action (clock icon)
    store.dispatch(
      MessageSendingAction(
        messageId: messageId,
        underlay: Underlay.pan, // Tentative — updated on actual send
        recipientPubkey: recipientPubkey,
        payloadSize: payload.length,
      ),
    );

    // Delivery runs after the save and is not awaited: the outcome reaches the
    // store as the message's status (sent, queued), so `send` completes once
    // the message is saved (api.tex, Send payload).
    void queueInMemory({required bool triesRanOut}) => _queueOutboundMessage(
          recipientPubkey: recipientPubkey,
          payload: payload,
          messageId: messageId,
          triesRanOut: triesRanOut,
        );
    unawaited(_trySendMessageNow(
      recipientPubkey: recipientPubkey,
      payload: payload,
      messageId: messageId,
    ).then((outcome) {
      if (outcome != _SendOutcome.sent) {
        queueInMemory(triesRanOut: outcome == _SendOutcome.triesRanOut);
      }
    }, onError: (Object error, StackTrace stack) {
      debugPrint('[send] Delivery of $messageId failed: $error; queued again');
      queueInMemory(triesRanOut: false);
    }));
    return messageId;
  }

  /// Try [pubkey]'s queued messages now rather than at the next heartbeat:
  /// replay the peer's queue over the sessions it has, and open paths to it
  /// where it has none, after which the queue is replayed as on any new
  /// session.  The demo app calls it from a failed message's red "!".  It is
  /// outside the paper's API (decision 46): the layer already replays the
  /// queue by itself, and this only brings the replay forward.
  void retryQueued(Uint8List pubkey) {
    _drainQueuedMessagesForPeer(pubkey);
    unawaited(_openPathsTo(pubkey));
  }

  /// Record that [messageId] is being sent over [underlay], as an attempt
  /// begins on a link: a failed message is shown sending again.
  void _markSending(String messageId, Uint8List recipientPubkey,
          Uint8List payload, Underlay underlay) =>
      store.dispatch(MessageSendingAction(
        messageId: messageId,
        underlay: underlay,
        recipientPubkey: recipientPubkey,
        payloadSize: payload.length,
      ));

  /// Whether a path to [peer] is live on [underlay]: its session there
  /// established, authenticated and attested, on a carrier that is up.
  bool _hasLivePath(Underlay underlay, PeerState peer) {
    if (!peer.reachableUnderlays.contains(underlay)) return false;
    final session = underlay.session;
    if (!session.isIp) {
      return _bleAvailable && _connectedBleDeviceIdForPeer(peer) != null;
    }
    return (_webRtc?.hasPath(
                UdpTransportService.pathId(session, peer.pubkeyHex)) ??
            false) ||
        (_udpAvailable &&
            (_udpService?.hasPath(session, peer.pubkeyHex) ?? false));
  }

  /// Hand [payload] to the carrier of an underlay over which the peer is
  /// reachable — its session there established, authenticated and attested —
  /// and answer whether it did (spec §Session Establishment; GNA, 2026-10-11,
  /// Task A: `send` is held until the peer is reachable). [_pathOrder] gives
  /// the order: PAN first, then the LAN, then the WAN; the message rides one
  /// session whole, and a session that refuses it hands it to the next. A peer
  /// reachable over none is connected to in the background ([_openPathsTo]),
  /// and the attestation exchange's completion drains the queue
  /// ([_onAttestationReceived]).
  Future<_SendOutcome> _trySendMessageNow({
    required Uint8List recipientPubkey,
    required Uint8List payload,
    required String messageId,
  }) async {
    final peer = _peersState.getPeerByPubkey(recipientPubkey);
    if (peer == null) {
      debugPrint('Cannot send now: peer not found; message will remain queued');
      return _SendOutcome.noPath;
    }
    // Re-read the peer at each turn: its state may have changed during an
    // earlier attempt.
    PeerState current() =>
        _peersState.getPeerByPubkey(recipientPubkey) ?? peer;
    final pubkeyHex = peer.pubkeyHex;

    final (:taken, :tried) = await offerInOrder(
      _pathOrder,
      [
        for (final underlay in Underlay.values)
          if (underlays.contains(underlay))
            PathCandidate(
              underlay: underlay,
              record: _hasLivePath(underlay, peer)
                  ? _pathScores.liveRecord(pubkeyHex, underlay)
                  : null,
            ),
      ],
      isLive: (underlay) => _hasLivePath(underlay, current()),
      offer: (underlay) async {
        final carrier =
            underlay == Underlay.pan ? 'BLE' : underlay.name.toUpperCase();
        debugPrint('Sending via $carrier to ${peer.displayName}');
        _markSending(messageId, recipientPubkey, payload, underlay);
        return _messageSenderFor(underlay.session)
            .sendMessage(pubkeyHex, messageId, payload);
      },
    );
    if (taken != null) {
      _settleSentMessage(
        messageId: messageId,
        recipientPubkey: recipientPubkey,
        payloadSize: payload.length,
        underlay: taken,
      );
      return _SendOutcome.sent;
    }

    debugPrint(
      '${peer.displayName} is not reachable over any underlay; holding the '
      'message until it is',
    );
    unawaited(_openPathsTo(recipientPubkey));
    return tried ? _SendOutcome.triesRanOut : _SendOutcome.noPath;
  }

  /// Path openings in progress, by pubkey hex: one at a time per peer.
  final Map<String, Future<void>> _pathOpeningsInFlight = {};

  /// Bring a session with [pubkey] up where none is attested: over a GATT
  /// link already standing, start its handshake; over IP, connect on demand
  /// from the dial book and start the handshake, Noise IK with the dialed key
  /// (GNA §2.6).  A peer with no usable address waits for one: who learns an
  /// address is the social graph's, and it enters the layer by
  /// putPeerAddress (spec §Connectivity and Address). The attestation
  /// exchange follows each session ([_onNoiseSessionEstablished]); its
  /// completion makes the peer reachable and drains the queue.
  Future<void> _openPathsTo(Uint8List pubkey) {
    final pubkeyHex = _pubkeyToHex(pubkey);
    final inFlight = _pathOpeningsInFlight[pubkeyHex];
    if (inFlight != null) return inFlight;
    final opening = _openPaths(pubkey, pubkeyHex);
    _pathOpeningsInFlight[pubkeyHex] = opening;
    return opening.whenComplete(() {
      if (identical(_pathOpeningsInFlight[pubkeyHex], opening)) {
        _pathOpeningsInFlight.remove(pubkeyHex);
      }
    });
  }

  Future<void> _openPaths(Uint8List pubkey, String pubkeyHex) async {
    final peer = _peersState.getPeerByPubkey(pubkey);
    if (peer == null) return;
    final reachable = peer.reachableUnderlays;

    if (!reachable.contains(Underlay.pan) &&
        _connectedBleDeviceIdForPeer(peer) != null) {
      unawaited(_startNoiseHandshakeForPeer(
        transport: PeerTransport.bleDirect,
        peer: peer,
      ));
    }

    final udp = _udpService;
    if (udp == null || !_udpAvailable) return;
    if (reachable.any((u) => u != Underlay.pan)) return;

    final standing = [
      for (final session in ipSessions)
        if (_hasIpPath(session, pubkeyHex)) session,
    ];
    if (standing.isNotEmpty) {
      // A path stands and its session is not attested yet: make sure its
      // handshake is under way, on each IP underlay that has one.
      await Future.wait([
        for (final session in standing)
          _ensureNoiseSession(
            transport: session,
            recipientPubkey: pubkey,
            peerId: UdpTransportService.pathId(session, pubkeyHex),
          ),
      ]);
      return;
    }

    Future<bool> dial(PeerState target) async {
      final candidates = _udpCandidatesForPeer(target);
      if (candidates.isEmpty) return false;
      final address = target.udpAddress ?? candidates.first;
      debugPrint('Connecting via UDP to ${target.displayName} at $address');
      final session = await _ensureUdpConnection(target.pubkeyHex, address);
      if (session == null) return false;
      // Where both ends dial, the first messages cross and the glare rule
      // settles the pair.
      await _ensureNoiseSession(
        transport: session,
        recipientPubkey: pubkey,
        peerId: UdpTransportService.pathId(session, target.pubkeyHex),
      );
      return true;
    }

    if (await dial(peer)) return;
    debugPrint('[send] No direct path to ${peer.displayName}');
  }

  /// Hold [messageId] in the queue for the peer's next session: shown
  /// failed where [triesRanOut], its tries having run out on every link the
  /// peer was reachable over, and queued otherwise.
  void _queueOutboundMessage({
    required Uint8List recipientPubkey,
    required Uint8List payload,
    required String messageId,
    required bool triesRanOut,
  }) {
    final pubkeyHex = _pubkeyToHex(recipientPubkey);
    final queue = _outboundMessageQueue.putIfAbsent(pubkeyHex, () => []);
    final existingIndex = queue.indexWhere((msg) => msg.messageId == messageId);
    final queued = _QueuedOutboundMessage(
      messageId: messageId,
      recipientPubkey: recipientPubkey,
      payload: payload,
      queuedAt: existingIndex >= 0 ? queue[existingIndex].queuedAt : null,
      attempts: existingIndex >= 0 ? queue[existingIndex].attempts : 0,
    );

    if (existingIndex >= 0) {
      queue[existingIndex] = queued;
    } else {
      queue.add(queued);
    }

    store.dispatch(triesRanOut
        ? MessageFailedAction(messageId: messageId)
        : MessageQueuedAction(messageId: messageId));
    debugPrint(
      '[queue] Queued message $messageId for ${pubkeyHex.substring(0, 8)} '
      '(${queue.length} pending)',
    );
  }

  void _drainQueuedMessagesForPeer(Uint8List recipientPubkey) {
    final pubkeyHex = _pubkeyToHex(recipientPubkey);
    final queue = _outboundMessageQueue[pubkeyHex];
    if (queue == null || queue.isEmpty) return;
    if (_outboundQueueDrainsInProgress.contains(pubkeyHex)) return;

    _outboundQueueDrainsInProgress.add(pubkeyHex);
    unawaited(() async {
      try {
        while (queue.isNotEmpty) {
          final queued = queue.first;

          // Skip messages whose Redux status is already past `sent` (i.e.
          // delivered/read): a message settled by another attempt while it
          // sat in the queue is not sent again.  A failed one is sent again.
          final current =
              store.state.messages.outgoingMessages[queued.messageId];
          if (current != null &&
              (current.status == MessageStatus.delivered ||
                  current.status == MessageStatus.read)) {
            debugPrint(
              '[queue] Skipping ${queued.messageId} for '
              '${pubkeyHex.substring(0, 8)} — already ${current.status.name}',
            );
            queue.removeAt(0);
            continue;
          }

          final attemptCounted = queued.incrementAttempts();
          queue[0] = attemptCounted;

          // The attempt marks the message sending on the link it rides
          // ([_markSending]); with no link it stays as it was, a failed
          // message failed.
          final outcome = await _trySendMessageNow(
            recipientPubkey: attemptCounted.recipientPubkey,
            payload: attemptCounted.payload,
            messageId: attemptCounted.messageId,
          );

          if (outcome != _SendOutcome.sent) {
            store.dispatch(outcome == _SendOutcome.triesRanOut
                ? MessageFailedAction(messageId: attemptCounted.messageId)
                : MessageQueuedAction(messageId: attemptCounted.messageId));
            debugPrint(
              '[queue] Drain paused for ${pubkeyHex.substring(0, 8)} after '
              '${attemptCounted.attempts} attempt(s)',
            );
            break;
          }

          // Settled, so already out of the queue ([_settleSentMessage]).
          queue.removeWhere((m) => m.messageId == attemptCounted.messageId);
          debugPrint(
            '[queue] Sent queued message ${attemptCounted.messageId} to '
            '${pubkeyHex.substring(0, 8)} (${queue.length} remaining)',
          );
        }

        if (queue.isEmpty) {
          _outboundMessageQueue.remove(pubkeyHex);
        }
      } finally {
        _outboundQueueDrainsInProgress.remove(pubkeyHex);
      }
    }());
  }

  void _drainQueuedMessagesForLivePeers() {
    final queuedPeerHexes = List<String>.from(_outboundMessageQueue.keys);
    for (final pubkeyHex in queuedPeerHexes) {
      final peer = _peersState.getPeerByPubkeyHex(pubkeyHex);
      if (peer == null || !peer.isReachable) continue;
      _drainQueuedMessagesForPeer(peer.publicKey);
    }
  }

  /// A message to [recipientPubkey] is settled: every fragment of it was
  /// acknowledged by the recipient over [underlay], the last one only once
  /// the recipient had reassembled and saved it (GNA, 2026-11-08). Its status goes
  /// to delivered (two checkmarks), and it leaves the persisted queue and
  /// [_outboundMessageQueue]: it is never sent again. The sender lane is the
  /// recipient's, so only its acknowledgments settle it.
  void _settleSentMessage({
    required String messageId,
    required Uint8List recipientPubkey,
    required int payloadSize,
    required Underlay underlay,
  }) {
    store.dispatch(
      MessageSentAction(
        messageId: messageId,
        underlay: underlay,
        recipientPubkey: recipientPubkey,
        payloadSize: payloadSize,
      ),
    );
    store.dispatch(MessageDeliveredAction(messageId: messageId));
    if (underlay == Underlay.pan &&
        _awaitingStage5.remove(_pubkeyToHex(recipientPubkey))) {
      debugPrint('[stage 5] Link usable: message $messageId to '
          '${_pubkeyToHex(recipientPubkey).substring(0, 8)} delivered and '
          'acknowledged over the PAN session');
    }
    unawaited(_persistedQueue.remove(messageId));
    _outboundMessageQueue[_pubkeyToHex(recipientPubkey)]
        ?.removeWhere((m) => m.messageId == messageId);
  }

  /// Signal that a message to [pubkey] exhausted its attempts on its session
  /// on the IP [underlay], as that session's sender does when a fragment runs
  /// out of retransmissions: the test seam for the exhaustion teardown.
  @visibleForTesting
  void debugExhaustIpAttempts(Underlay underlay, Uint8List pubkey) =>
      _messageSenderFor(underlay.session).debugExhaust(_pubkeyToHex(pubkey));

  @visibleForTesting
  int queuedMessageCountForPeer(Uint8List pubkey) =>
      _outboundMessageQueue[_pubkeyToHex(pubkey)]?.length ?? 0;

  @visibleForTesting
  int get queuedMessageCount => _outboundMessageQueue.values.fold<int>(
        0,
        (count, queue) => count + queue.length,
      );

  /// Feed a resolved LAN instance as the mDNS browser would, so the contact
  /// path can be exercised without a live responder on the machine.
  @visibleForTesting
  void debugResolveLanInstance(String token, String address) =>
      _onLanInstanceResolved(token, address);

  /// The addresses a LAN dial of [pubkey] sends its handshake to: every
  /// cached address its instances resolved to ([_lanAddressesOf]).
  @visibleForTesting
  List<String> debugLanAddressesOf(Uint8List pubkey) => [
        for (final address in _lanAddressesOf(_pubkeyToHex(pubkey)))
          address.toAddressString(),
      ];

  /// Open paths to [pubkey] as a send does when the peer is not reachable,
  /// completing when that opening has: the one in flight, if any.
  @visibleForTesting
  Future<void> debugOpenPathsTo(Uint8List pubkey) => _openPathsTo(pubkey);

  /// Run one heartbeat known-peer sweep and complete when its dials have.
  @visibleForTesting
  Future<void> debugSweepKnownPeers() => _sweepKnownPeers();

  /// Completes once LAN discovery runs with browsing off, for a test.
  @visibleForTesting
  Future<void> debugLanBrowsingOff() =>
      _lanDiscovery?.debugBrowsingOff() ?? Future.value();

  /// Run one heartbeat liveness sweep: tear down silent links and forget
  /// unprotected silent peers, silent past [staleThreshold] where one is
  /// given, else past two announce intervals.  The IP and BLE links are
  /// judged as at [now] where one is given, so that no clock decides a test.
  @visibleForTesting
  void debugRemoveStalePeers({Duration? staleThreshold, DateTime? now}) =>
      _removeStalePeers(staleThreshold: staleThreshold, now: now);

  /// When [pubkey]'s UDP path of the IP [underlay] was set, or null when
  /// none stands.
  @visibleForTesting
  DateTime? debugIpPathOpenedAt(Underlay underlay, Uint8List pubkey) =>
      _udpService?.pathOpenedAt(
          UdpTransportService.pathId(underlay.session, _pubkeyToHex(pubkey)));

  /// Whether the message lane of [pubkey]'s session on the IP [underlay]
  /// still holds a message: one neither acknowledged nor failed.
  @visibleForTesting
  bool debugIpLaneHolds(Underlay underlay, Uint8List pubkey) =>
      _messageSenderFor(underlay.session)
          .hasOutstanding(_pubkeyToHex(pubkey));

  /// Drop [pubkey]'s UDP path of its session on the IP [underlay], as a lost
  /// session does.
  @visibleForTesting
  Future<void> debugDropIpPath(Underlay underlay, Uint8List pubkey) async {
    await _udpService?.disconnectFromPeer(
        UdpTransportService.pathId(underlay.session, _pubkeyToHex(pubkey)));
  }

  /// The agent's own candidates for the local end of a dial — its interface
  /// addresses at the bound UDP port, plus the reflected public address if one
  /// is known.
  ///
  /// A hermetic test reads the address its node listens on from here: there is
  /// no rendezvous server to reflect a public one, and `wan.getPublicAddress()` is
  /// null until one does (spec §Connectivity and Address).
  @visibleForTesting
  Set<String> debugLocalCandidates() => _connectionLocalCandidates();

  /// The peer id bound to [address] on the UDP path, or null when none is —
  /// the address itself while the peer is unidentified, its path id
  /// ([UdpTransportService.pathId]) after ANNOUNCE has claimed the path.
  @visibleForTesting
  String? debugUdpPeerIdForAddress(String address) =>
      _udpService?.peerIdForAddress(address);

  // ===== Local Host Addresses =====

  /// Read the agent's own interface addresses — the host candidates a dial
  /// picks its local endpoint from.
  ///
  /// This is not the public address. The layer cannot observe its own public
  /// address (spec §Connectivity and Address); a rendezvous server observes it
  /// and reflects it back, which is the only thing that ever sets
  /// [_publicAddress].
  Future<void> _refreshLocalHostAddresses() async {
    final generation = _localHostAddressGeneration;
    final addresses = await _readLocalHostAddresses();
    if (_localHostAddressGeneration != generation) return;
    _localHostAddresses = addresses;
    debugPrint(
      '[local-host] Host candidates: '
      '${addresses.map((a) => a.address).join(', ')}',
    );
  }

  Future<void> _waitForLocalHostAddresses({
    Duration timeout = const Duration(seconds: 6),
  }) async {
    final inFlight = _localHostAddressFuture;
    if (inFlight == null) return;
    try {
      await inFlight.timeout(timeout);
    } catch (_) {}
  }

  AddressInfo? _parseSupportedUdpAddress(
    String udpAddress, {
    required String context,
    String? peerLabel,
  }) {
    final parsed = parseAddressString(udpAddress);
    if (parsed != null) return parsed;
    final label = peerLabel != null ? ' for $peerLabel' : '';
    debugPrint('[$context] Invalid UDP address$label: $udpAddress');
    return null;
  }

  String? _normalizeAnnouncedUdpAddress(
    String? udpAddress, {
    required String context,
  }) {
    if (udpAddress == null || udpAddress.isEmpty) return null;
    final parsed = _parseSupportedUdpAddress(udpAddress, context: context);
    return parsed?.toAddressString();
  }

  String? _connectedBleDeviceIdForPeer(PeerState? peer) {
    if (peer == null || _bleService == null || !_bleAvailable) {
      return null;
    }

    final centralId = peer.bleCentralDeviceId;
    if (centralId != null && _bleService!.isDeviceConnected(centralId)) {
      return centralId;
    }

    final peripheralId = peer.blePeripheralDeviceId;
    if (peripheralId != null && _bleService!.isDeviceConnected(peripheralId)) {
      return peripheralId;
    }

    return null;
  }

  static String _pubkeyToHex(Uint8List pubkey) =>
      pubkey.map((b) => b.toRadixString(16).padLeft(2, '0')).join();

  /// The key of the peer on the connection [peerId] of [transport], where the
  /// connection names it: a GATT leg the BLE service has identified, or an
  /// identified UDP path ([UdpTransportService.pathId]). Null otherwise — a
  /// temp UDP path among them.
  Uint8List? _pubkeyOfConnection(PeerTransport transport, String peerId) {
    if (transport == PeerTransport.bleDirect) {
      return _bleService?.getPubkeyForPeerId(peerId);
    }
    final identified = UdpTransportService.parsePathId(peerId);
    return identified == null ? null : _hexToBytes(identified.pubkeyHex);
  }

  /// Whether [pubkey] is in the known set — a key GLP supplied via the API
  /// (putKnownPeer / putPeerAddress). This is the Closed-mode recognition
  /// predicate (spec §Cold-Call Trust Levels: the layer recognizes only
  /// already-known peers, never a friendship record).
  bool _isKnownPeerPubkey(Uint8List pubkey) =>
      store.state.knownPeers.isKnown(_pubkeyToHex(pubkey));

  /// The handshake identified the peer on the connection [peerId] (GNA §2.6),
  /// which ANNOUNCE no longer does before it: the peer is recorded as seen
  /// over [transport], and a GATT leg as the peer's, central or peripheral by
  /// its path, as the router records an ANNOUNCE.
  void _recordHandshakeIdentity(
    PeerTransport transport,
    Uint8List pubkey,
    String? peerId,
  ) {
    String? centralId;
    String? peripheralId;
    BleRole? role;
    if (transport == PeerTransport.bleDirect && peerId != null) {
      if (peerId.startsWith('central:')) {
        role = BleRole.central;
        centralId = peerId;
      } else if (peerId.startsWith('peripheral:')) {
        role = BleRole.peripheral;
        peripheralId = peerId;
      }
    }
    store.dispatch(PeerAnnounceReceivedAction(
      publicKey: pubkey,
      protocolVersion: ProtocolHandler.protocolVersion,
      underSession: true,
      transport: transport,
      bleCentralDeviceId: centralId,
      blePeripheralDeviceId: peripheralId,
    ));
    if (role != null) {
      _logHandshakeComplete(pubkey, peerId!);
    } else {
      debugPrint('[session] Noise handshake complete on ${transport.name} '
          '${peerId ?? '-'} with ${_pubkeyToHex(pubkey).substring(0, 8)}');
    }
    if (role != null) {
      store.dispatch(AssociateBleDeviceAction(
        publicKey: pubkey,
        deviceId: peerId!,
        role: role,
      ));
    }
  }

  /// Fired when a Noise session for [transport] with [pubkey] completes
  /// authentication. Consolidated reachability — and therefore
  /// [onPeerConnected] — is gated on this: a transport counts toward
  /// `isReachable` only once its session is authenticated (spec
  /// `docs/GLP_Networking_API/sections/ip.tex` §IP Connection, "established and
  /// authenticated"). Also drains any queued messages now that an encrypted
  /// channel exists.
  void _onNoiseSessionEstablished(PeerTransport transport, Uint8List pubkey) {
    switch (transport) {
      case PeerTransport.lan:
      case PeerTransport.wan:
        store.dispatch(
          PeerIpSessionChangedAction(
            pubkeyHex: _pubkeyToHex(pubkey),
            underlay: transport.underlay,
            connected: true,
          ),
        );
        // F02: only a WAN session's address is ever the recorded WAN address.
        if (transport == PeerTransport.wan) _recordObservedWanAddress(pubkey);
        // The LAN handshake this side had in flight ends with the session,
        // its path already keyed to the address that answered.
        if (transport == PeerTransport.lan) {
          final pubkeyHex = _pubkeyToHex(pubkey);
          final round = _lanRounds[pubkeyHex];
          if (round != null) {
            _closeLanRound(pubkeyHex, round, sessionMade: true);
          }
        }
        break;
      case PeerTransport.bleDirect:
        store.dispatch(PeerBleAuthenticatedAction(pubkey));
        break;
    }
    // "Once the session is established, ANNOUNCE is sent inside it" (GNA
    // §2.5).
    unawaited(_announceInSession(transport, pubkey));
    // A session over a proximity underlay identifies a nearby agent: its
    // discovery, once per identity, the handshake having taken the place of
    // the ANNOUNCE that identified it before (GNA §3.1). The rendezvous
    // server is infrastructure, not a discoverable peer.
    final discoveredOn = switch (transport) {
      PeerTransport.bleDirect => ProximityUnderlay.pan,
      PeerTransport.lan => ProximityUnderlay.lan,
      PeerTransport.wan => null,
    };
    final pubkeyHex = _pubkeyToHex(pubkey);
    if (discoveredOn != null &&
        !_isRendezvousPubkeyHex(pubkeyHex) &&
        _discoveredOn[discoveredOn]!.add(pubkeyHex)) {
      _proximity(discoveredOn)?.onPeerDiscovered?.call(pubkey);
    }
    // The handshake is followed by the mutual attestation exchange, and
    // neither peer is reported reachable until it succeeds (spec §Session
    // Establishment). Queued messages wait for it: a session that fails
    // attestation is torn down, and sending into it would be sending to a
    // peer that never becomes reachable.
    unawaited(_sendAttestation(transport, pubkey));
    _awaitPeerAttestation(transport, pubkey);
  }

  /// The session each peer's attestation was verified on, per medium, by its
  /// handshake hash: what decides whether a payload on a session is delivered
  /// (GNA, 2026-10-11, Task A).
  final Map<String, Uint8List> _attestedOn = {};

  /// The deadline by which each peer's attestation must arrive on its current
  /// session, per medium.
  final Map<String, ({Uint8List hash, Timer timer})> _attestationDeadlines =
      {};

  /// Wait for the peer's attestation on [pubkey]'s current [transport]
  /// session as long as the sender's attempts last, then tear the session
  /// down if it has not come (GNA, 2026-10-11, Attestation Q1). An
  /// attestation is never queued for the next session: the next session
  /// sends its own.
  void _awaitPeerAttestation(PeerTransport transport, Uint8List pubkey) {
    final sender = _messageSenderFor(transport);
    final hash = _noiseSessions.handshakeHashFor(transport, pubkey);
    if (hash == null) return;
    final key = _handshakePairKey(transport, pubkey);
    final standing = _attestationDeadlines[key];
    // A session may be reported established more than once: one deadline per
    // session.
    if (standing != null && listEquals(standing.hash, hash)) return;
    standing?.timer.cancel();
    late final ({Uint8List hash, Timer timer}) deadline;
    deadline = (
      hash: hash,
      timer: Timer(sender.attemptWindow, () {
        if (identical(_attestationDeadlines[key], deadline)) {
          _attestationDeadlines.remove(key);
        }
        if (!_isCurrentSession(transport, pubkey, hash)) return;
        final attestedOn = _attestedOn[key];
        if (attestedOn != null && listEquals(attestedOn, hash)) return;
        _tearDownForAttestation(
          transport,
          pubkey,
          "no attestation within the sender's attempts",
        );
      }),
    );
    _attestationDeadlines[key] = deadline;
  }

  // ===== Attestation (spec §Session Establishment) =====

  /// The session each peer's attestation was last sent on, per medium, by
  /// its handshake hash: the exchange is once per session (spec §Session
  /// Establishment), and a session may be reported established more than
  /// once.
  final Map<String, Uint8List> _attestationSentOn = {};

  /// Whether [pubkey]'s current session on [transport] is the one whose
  /// handshake hash is [handshakeHash].
  bool _isCurrentSession(
    PeerTransport transport,
    Uint8List pubkey,
    Uint8List handshakeHash,
  ) {
    final current = _noiseSessions.handshakeHashFor(transport, pubkey);
    return current != null && listEquals(current, handshakeHash);
  }

  /// Ask the platform to attest this agent over the session's digest, and
  /// send it. A platform with none sends the absence, which is distinct from
  /// a failure and is what the peer reports as unattested.
  ///
  /// It goes as a message of the Message Protocol after handshake message 3
  /// (spec §Session Establishment): fragmented, acknowledged and
  /// retransmitted by the medium's carrier as a `send` payload is (§Message
  /// Protocol), and outside the outbound queue, which waits on the
  /// reachability this exchange decides.
  ///
  /// The message is bound to its session: the signature names that session's
  /// handshake hash, so a fragment carried into a later session would be
  /// found invalid there and tear it down. Once its session is gone the
  /// message fails untransmitted, and the next session sends its own, nothing
  /// being cached. When its attempts are exhausted while its session stands,
  /// the session is torn down (§Message Protocol).
  Future<void> _sendAttestation(
    PeerTransport transport,
    Uint8List pubkey,
  ) async {
    final sender = _messageSenderFor(transport);
    final handshakeHash = _noiseSessions.handshakeHashFor(transport, pubkey);
    if (handshakeHash == null) {
      debugPrint('[attest] No handshake hash for '
          '${_pubkeyToHex(pubkey).substring(0, 8)}; cannot attest');
      return;
    }
    final sentKey = _handshakePairKey(transport, pubkey);
    final sentOn = _attestationSentOn[sentKey];
    if (sentOn != null && listEquals(sentOn, handshakeHash)) return;
    _attestationSentOn[sentKey] = handshakeHash;
    // All three or none. The attestation is long-lived — the binding
    // obtains it once per install — while the signature is computed afresh
    // over this session's digest, which names the application's version
    // number (GNA §2.6).
    AttestationEvidence? evidence;
    try {
      final attestation =
          await _attestation.attestationFor(_identity.publicKey);
      final version =
          attestation == null ? null : await _attestation.applicationVersion();
      final signature = version == null
          ? null
          : await _attestation.signSessionDigest(
              identityPublicKey: _identity.publicKey,
              digest: attestationDigest(
                identityPublicKey: _identity.publicKey,
                version: version,
                handshakeHash: handshakeHash,
              ),
            );
      if (attestation != null && version != null && signature != null) {
        evidence = AttestationEvidence(
          attestation: attestation,
          version: version,
          signature: signature,
        );
      }
    } catch (e) {
      // A platform that errs offers nothing; the peer reports us unattested
      // rather than refusing us.
      debugPrint('[attest] Platform attestation failed: $e');
      evidence = null;
    }

    // Over the medium the session belongs to, and no other: the digest binds
    // to that session's handshake hash, so the attestation means nothing
    // anywhere else. Sessions are per medium (spec §Session Establishment).
    final delivered = await sender.sendMessage(
      _pubkeyToHex(pubkey),
      _uuid.v4(),
      encodeAttestationPayload(evidence),
      fragmentType: PacketType.attestationFragment,
      isCurrent: () => _isCurrentSession(transport, pubkey, handshakeHash),
    );
    if (delivered || !_isCurrentSession(transport, pubkey, handshakeHash)) {
      return;
    }
    _tearDownForAttestation(
      transport,
      pubkey,
      'our attestation went unacknowledged',
    );
  }

  /// A peer's attestation arrived on the session whose handshake hash is
  /// [handshakeHash], the session that decrypted it (GNA, 2026-10-11, Task
  /// A). Verify it against the digest that session binds to; an attestation
  /// that fails tears that session down. A verdict on a session no longer
  /// current concerns nothing that stands, and is dropped.
  Future<void> _onAttestationReceived(
    Uint8List senderPubkey,
    Uint8List payload,
    PeerTransport transport,
    Uint8List handshakeHash,
  ) async {
    final peerShort = _pubkeyToHex(senderPubkey).substring(0, 8);
    if (!_isCurrentSession(transport, senderPubkey, handshakeHash)) {
      debugPrint('[attest] $peerShort attestation arrived on a session no '
          'longer current; dropped');
      return;
    }
    // It arrived: our final handshake message has been read (GNA §2.6).
    _attestationArrivedOn[_handshakePairKey(transport, senderPubkey)] =
        handshakeHash;
    // Delivery is at least once, so a re-sent attestation can arrive again;
    // on a session already attested it is ignored (GNA, 2026-10-11, Task B).
    final attestedOn = _attestedOn[_handshakePairKey(transport, senderPubkey)];
    if (attestedOn != null && listEquals(attestedOn, handshakeHash)) {
      debugPrint('[attest] $peerShort attestation again on a session already '
          'attested; ignored');
      return;
    }
    // The session's own underlay: a path is opened only under an underlay
    // this layer runs (GNA, 2026-10-11, Q1), and its session keeps it.
    final underlay = transport.underlay;

    AttestationEvidence? offered;
    try {
      offered = decodeAttestationPayload(payload);
    } on FormatException catch (e) {
      debugPrint('[attest] Malformed attestation from $peerShort: $e');
      _tearDownForAttestation(transport, senderPubkey, 'malformed payload');
      return;
    }

    AttestationVerdict verdict;
    try {
      verdict = await _attestation.verify(
        evidence: offered,
        handshakeHash: handshakeHash,
        peerIdentityKey: senderPubkey,
      );
    } catch (e) {
      verdict = InvalidAttestation('verification threw: $e');
    }
    // Verification awaits; the session it judged may have gone meanwhile.
    if (!_isCurrentSession(transport, senderPubkey, handshakeHash)) return;

    final attestedKey = _handshakePairKey(transport, senderPubkey);
    switch (verdict) {
      case AttestedApplication(:final application):
        debugPrint('[attest] $peerShort attested: $application');
        _attestedOn[attestedKey] = handshakeHash;
        store.dispatch(PeerAttestedAction(
          publicKey: senderPubkey,
          underlay: underlay,
          attestation: PeerAttestation(application: application),
        ));
        _drainQueuedMessagesForPeer(senderPubkey);
      case UnattestedPlatform(:final reason):
        debugPrint('[attest] $peerShort unattested: $reason');
        _attestedOn[attestedKey] = handshakeHash;
        store.dispatch(PeerAttestedAction(
          publicKey: senderPubkey,
          underlay: underlay,
          attestation: PeerAttestation.unattested,
        ));
        _drainQueuedMessagesForPeer(senderPubkey);
      case InvalidAttestation(:final reason):
        debugPrint('[attest] $peerShort failed verification: $reason');
        _tearDownForAttestation(transport, senderPubkey, reason);
    }
  }

  /// The exchange failed on this session — the peer's attestation failed
  /// verification, or ours could not be delivered: the session is torn down,
  /// and onPeerConnected does not fire where reachability was never reported.
  void _tearDownForAttestation(
    PeerTransport transport,
    Uint8List pubkey,
    String reason,
  ) {
    debugPrint('[attest] Tearing down the ${transport.name} session with '
        '${_pubkeyToHex(pubkey).substring(0, 8)}: $reason');
    _attestedOn.remove(_handshakePairKey(transport, pubkey));
    _noiseSessions.reset(transport, pubkey);
    switch (transport) {
      case PeerTransport.lan:
      case PeerTransport.wan:
        store.dispatch(PeerIpSessionChangedAction(
          pubkeyHex: _pubkeyToHex(pubkey),
          underlay: transport.underlay,
          connected: false,
        ));
        unawaited(_disconnectIpPath(
            UdpTransportService.pathId(transport, _pubkeyToHex(pubkey))));
      case PeerTransport.bleDirect:
        store.dispatch(PeerBleDisconnectedAction(pubkey));
    }
  }

  Future<void> _startNoiseHandshakeForPeer({
    required PeerTransport transport,
    required PeerState peer,
    String? peerId,
  }) async {
    if (transport == PeerTransport.bleDirect) {
      peerId ??= _connectedBleDeviceIdForPeer(peer);
      if (peerId == null) return;
    } else {
      if (!_hasIpPath(transport, peer.pubkeyHex)) return;
      peerId ??= UdpTransportService.pathId(transport, peer.pubkeyHex);
    }

    await _ensureNoiseSession(
      transport: transport,
      recipientPubkey: peer.publicKey,
      peerId: peerId,
    );
  }

  /// Establish the session with [recipientPubkey] on [transport] if none
  /// exists, as initiator: Noise IK where this side expects the peer's key,
  /// XX for an Open first contact after ANNOUNCE ([_patternToward]), the
  /// first message retransmitted until the second arrives. XX is run only
  /// under Open trust on the underlay: "under Closed trust ... no ANNOUNCE is
  /// sent or answered before the handshake", and an XX first contact follows
  /// one (GNA §2.5, §2.6).
  ///
  /// With [besideSession], an IK handshake runs on [peerId] even while a
  /// session stands, beside it, and replaces it when it completes (GNA
  /// Implementation Notes): a GATT leg to a recognized presence
  /// ([_contactBleLeg]).
  Future<bool> _ensureNoiseSession({
    required PeerTransport transport,
    required Uint8List recipientPubkey,
    String? peerId,
    bool besideSession = false,
  }) async {
    if (!besideSession &&
        _noiseSessions.hasSession(transport, recipientPubkey)) {
      return true;
    }
    if (peerId != null && _refusesOnWebRtcPath(peerId, recipientPubkey)) {
      return false;
    }

    final pattern = _patternToward(transport, recipientPubkey);
    if (pattern == NoisePattern.xx) {
      final open = switch (transport) {
        PeerTransport.bleDirect =>
          store.state.settings.isOpenOn(ProximityUnderlay.pan),
        PeerTransport.lan =>
          store.state.settings.isOpenOn(ProximityUnderlay.lan),
        PeerTransport.wan => false,
      };
      if (!open) {
        debugPrint('[noise] No handshake toward the stranger '
            '${_pubkeyToHex(recipientPubkey).substring(0, 8)}: its underlay '
            'is Closed');
        return false;
      }
    }

    // A LAN IK handshake this call initiates is a round of its own, whose
    // unanswered addresses are counted when it ends ([_closeLanRound]).
    _LanRound? round;
    final roundOf = _pubkeyToHex(recipientPubkey);
    // A handshake this call initiates, on any underlay, is a dial of its own
    // to the records.
    PathDial? dial;
    // Initiation is serialized with inbound handshake processing on the
    // medium; the wait happens outside the chain.
    final sent = await _serializedHandshake(_handshakeChainOf(transport),
        () async {
      final payload = await _noiseSessions.startHandshake(
        transport,
        recipientPubkey,
        pattern: pattern,
        peerId: peerId,
        besideSession: besideSession,
      );
      if (payload == null) return true;
      if (transport == PeerTransport.lan && pattern == NoisePattern.ik) {
        round = _openLanRound(roundOf);
      }
      dial = _pathScores.dialStarted(roundOf, transport.underlay,
          at: DateTime.now());
      _scoreHandshakeSent(transport, recipientPubkey, peerId);
      final sent = await _sendNoiseHandshakePacket(
        transport: transport,
        recipientPubkey: recipientPubkey,
        peerId: peerId,
        payload: payload,
      );
      if (!sent) {
        _noiseSessions.reset(transport, recipientPubkey);
        return false;
      }
      _scheduleHandshakeRetransmit(transport, recipientPubkey, peerId: peerId);
      return true;
    });
    final made =
        sent && await _noiseSessions.waitForSession(transport, recipientPubkey);
    final dialed = dial;
    if (dialed != null) {
      _pathScores.dialEnded(dialed,
          made: made, address: _addressOfPeerPath(transport, roundOf));
    }
    // A round that made its session was closed as the session was made,
    // once its path was keyed to the address that answered
    // ([_onNoiseSessionEstablished]).
    final opened = round;
    if (opened != null && !made) {
      _closeLanRound(roundOf, opened, sessionMade: false);
    }
    return made;
  }

  Future<bool> _sendNoiseHandshakePacket({
    required PeerTransport transport,
    required Uint8List recipientPubkey,
    required Uint8List payload,
    String? peerId,
  }) async {
    final packet = GrassrootsPacket(
      type: PacketType.noiseHandshake,
      payload: payload,
    );
    final bytes = packet.serialize();

    if (transport == PeerTransport.bleDirect) {
      final id = peerId ?? _bleService?.getPeerIdForPubkey(recipientPubkey);
      if (id == null) return false;
      final service = _bleService;
      if (service == null) return false;
      return service.sendToPeer(id, bytes);
    }

    final pathId = peerId ??
        UdpTransportService.pathId(transport, _pubkeyToHex(recipientPubkey));
    final sent = _sendIp(pathId, bytes);
    _sendLanHandshakeToEveryAddress(transport, recipientPubkey, pathId, bytes);
    return sent;
  }

  /// A LAN dial's IK first message, each time it is sent, goes to every
  /// address the peer's DNS-SD instances resolved to ([_lanAddressesOf]),
  /// beside the one the peer's path stands at, with no path of its own: the
  /// peer answers from the port it holds, and its reply completes the
  /// handshake and keys the path to that port.  The path itself is not moved
  /// while the handshake is in flight.
  void _sendLanHandshakeToEveryAddress(
    PeerTransport transport,
    Uint8List recipientPubkey,
    String pathId,
    Uint8List bytes,
  ) {
    if (transport != PeerTransport.lan) return;
    final udp = _udpService;
    if (udp == null || (_webRtc?.hasPath(pathId) ?? false)) return;
    if (!_noiseSessions.initiatesIk(transport, recipientPubkey)) return;
    final pubkeyHex = _pubkeyToHex(recipientPubkey);
    if (pathId != UdpTransportService.pathId(transport, pubkeyHex)) return;
    final standing = udp.getRemoteAddress(pathId);
    final standingAddress = standing == null
        ? null
        : AddressInfo(standing.ip, standing.port).toAddressString();
    final round = _lanRounds[pubkeyHex];
    if (standingAddress != null) round?.reached.add(standingAddress);
    for (final address in _lanAddressesOf(pubkeyHex)) {
      if (address.toAddressString() == standingAddress) continue;
      round?.reached.add(address.toAddressString());
      _pathScores.handshakeSent(pubkeyHex, Underlay.lan,
          address: address.toAddressString());
      unawaited(udp.sendToAddress(address, bytes));
    }
  }

  Future<Uint8List?> _packetBytesForTransport({
    required GrassrootsPacket packet,
    required PeerTransport transport,
    required Uint8List recipientPubkey,
    String? peerId,
  }) async {
    var outgoing = packet;
    if (packet.type.hasSecureVariant) {
      // Where the session exists the packet is encrypted in the caller's
      // synchronous step, with no await before the session is read: the
      // message transport asks a bound message whether its session is still
      // current in that same step (the attestation exchange), and an await
      // between the two would let a session that replaced it carry the
      // fragment.
      if (!_noiseSessions.hasSession(transport, recipientPubkey) &&
          !await _ensureNoiseSession(
            transport: transport,
            recipientPubkey: recipientPubkey,
            peerId: peerId,
          )) {
        return null;
      }
      outgoing = await _noiseSessions.encryptPacket(
        packet,
        transport: transport,
        remotePubkey: recipientPubkey,
      );
    }
    return outgoing.serialize();
  }

  HolePunchService? _holePunchServiceFor(IpAddress address) =>
      _holePunchServices[address.type.toInternetAddressType()];

  /// The agent's own candidates for the local end of a dial: its interface
  /// addresses at the bound UDP port of their family, plus the public address
  /// a rendezvous server reflected once one is known.
  ///
  /// Only families the UDP socket is actually bound to are offered, since the
  /// pair must be dialable from this socket.
  Set<String> _connectionLocalCandidates() {
    final udpService = _udpService;
    if (udpService == null) return const {};

    final candidates = <String>[];
    for (final address in _localHostAddresses) {
      if (!udpService.activeAddressTypes.contains(address.type)) continue;
      final localPort = udpService.localPortForAddressType(address.type);
      if (localPort == null) continue;
      candidates.add(AddressInfo(address.toIpAddress(), localPort).toAddressString());
    }

    final publicAddress = _publicAddress;
    if (publicAddress != null) {
      final parsed = parseAddressString(publicAddress);
      if (parsed != null &&
          udpService.activeAddressTypes
              .contains(parsed.ip.type.toInternetAddressType())) {
        candidates.add(parsed.toAddressString());
      }
    }

    return normalizeAddressStrings(candidates);
  }

  /// The peer's dialable addresses: the single dial-book address (supplied
  /// via putPeerAddress or observed on a live session), plus an optional
  /// caller-provided fallback. ANNOUNCE carries no addresses (spec §ANNOUNCE
  /// and Liveness), so there is no advertised candidate set.
  Set<String> _udpCandidatesForPeer(
    PeerState? peer, {
    String? fallbackAddress,
  }) =>
      normalizeAddressStrings([
        peer?.udpAddress,
        fallbackAddress,
      ]);

  AddressCandidatePair? _selectUdpCandidatePair(
    Set<String> remoteCandidates, {
    required String context,
    String? peerLabel,
  }) {
    final localCandidates = _connectionLocalCandidates();
    final pair = _connectionService.selectBestPairFromAddresses(
      localAddresses: localCandidates,
      remoteAddresses: remoteCandidates,
    );
    if (pair == null) {
      final label = peerLabel != null ? ' for $peerLabel' : '';
      debugPrint(
        '[$context] No compatible UDP candidate pair$label: '
        'local=$localCandidates, '
        'remote=$remoteCandidates',
      );
      return null;
    }
    return pair;
  }

  // ===== UDP Connect-on-Demand =====

  /// Open a path to [pubkeyHex] at the best remote candidate of its recorded
  /// address and [udpAddress], and answer the IP session it belongs to — the
  /// one its address falls under (decision 8) — or null when none opened.  A
  /// UDP path of that session already standing is kept only where its remote
  /// address is the one selected; standing at another, it is dropped and the
  /// path associated at the one selected, so a new recorded address replaces
  /// a dead path.  A WebRTC path of that session is kept, and a path of the
  /// other IP session neither satisfies nor blocks this one.
  Future<PeerTransport?> _ensureUdpConnection(
    String pubkeyHex,
    String udpAddress,
  ) async {
    final udp = _udpService;
    if (udp == null) return null;
    final peerShort = pubkeyHex.substring(0, 8);
    final peer = store.state.peers.getPeerByPubkeyHex(pubkeyHex);

    final remoteCandidates = _udpCandidatesForPeer(
      peer,
      fallbackAddress: udpAddress,
    );
    // First dials can race the interface read: with no local candidates no
    // compatible pair exists and the dial fails spuriously — this is how a
    // rendezvous probe issued right after initialize()
    // used to fail. Wait for the in-flight read before giving up on candidate
    // selection.
    if (_connectionLocalCandidates().isEmpty) {
      debugPrint(
        '[udp-send] No local candidates yet for $peerShort — waiting for '
        'the local interface addresses',
      );
      await _waitForLocalHostAddresses(timeout: const Duration(seconds: 20));
    }
    final pair = _selectUdpCandidatePair(
      remoteCandidates,
      context: 'udp-send',
      peerLabel: peerShort,
    );
    if (pair == null) {
      return null;
    }
    final addr = pair.remote;
    final selectedAddress = addr.toAddressString();
    if (_behindOwnPublicIp(pubkeyHex, addr.ip)) {
      debugPrint(
        '[udp-send] $selectedAddress for $peerShort is behind our own public '
        'IP; the LAN covers it, not dialing over the WAN (decision 52)',
      );
      return null;
    }
    final session = _ipSessionFor(addr.ip.toInternetAddress());
    if (session == null) {
      // No session over an underlay this layer does not run (GNA, 2026-10-11,
      // Q1).
      debugPrint(
        '[udp-send] $selectedAddress for $peerShort falls under no underlay '
        'this layer runs ($underlays); not dialing',
      );
      return null;
    }
    final pathId = UdpTransportService.pathId(session, pubkeyHex);
    if (_webRtc?.hasPath(pathId) ?? false) return session;
    final standing = udp.getRemoteAddress(pathId);
    if (standing != null) {
      final standingAddress =
          AddressInfo(standing.ip, standing.port).toAddressString();
      if (standingAddress == selectedAddress) return session;
      // The path stands at an address that is no longer the one selected:
      // a new recorded address replaces it, its session going with it.
      debugPrint(
        '[udp-send] Path to $peerShort stands at $standingAddress, not at '
        '$selectedAddress; re-associating',
      );
      await udp.disconnectFromPeer(pathId);
    }

    // Datagrams need no stream (spec §IP Connection): associating the path
    // has no simultaneous-open hazard, so both sides may do it freely; the
    // deterministic-initiator rule applies to session initiation, where the
    // glare rule enforces it.

    final inFlight = _udpConnectInFlight[pathId];
    if (inFlight != null) {
      debugPrint('[udp-send] Reusing in-flight path setup to $peerShort...');
      final opened = await inFlight;
      return opened == null
          ? null
          : UdpTransportService.parsePathId(opened)?.session;
    }

    late final Future<String?> connectFuture;
    connectFuture = () async {
      debugPrint('[udp-send] Associating $peerShort at $selectedAddress...');
      return udp.connectToPeer(pubkeyHex, addr.ip, addr.port);
    }();
    _udpConnectInFlight[pathId] = connectFuture;

    String? opened;
    try {
      opened = await connectFuture;
    } finally {
      if (identical(_udpConnectInFlight[pathId], connectFuture)) {
        _udpConnectInFlight.remove(pathId);
      }
    }

    final openedSession =
        opened == null ? null : UdpTransportService.parsePathId(opened)?.session;
    if (openedSession != null) return openedSession;

    debugPrint(
      '[udp-send] Path setup failed to $peerShort at $selectedAddress',
    );
    return null;
  }

  /// Proactively establish a UDP connection to a known peer at its dial-book
  /// address. Called by the reconnection sweeps (heartbeat tick, connectivity
  /// change, settings enable).
  ///
  /// The connection is initiated by address with the peer's key expected, so
  /// the handshake is Noise IK and no ANNOUNCE precedes it (GNA §2.5, §2.6).
  Future<void> _connectToPeerViaUdp(
    String pubkeyHex,
    String udpAddress,
  ) async {
    final normalizedAddress =
        _normalizeAnnouncedUdpAddress(udpAddress, context: 'auto-udp') ??
            udpAddress;
    final peerShort = pubkeyHex.substring(0, 8);

    final inFlight = _autoUdpConnectInFlight[pubkeyHex];
    if (inFlight != null) {
      debugPrint(
        '[auto-udp] Reusing in-flight proactive UDP attempt for '
        '$peerShort',
      );
      await inFlight;
      return;
    }


    late final Future<void> task;
    task = () async {
      try {
        final session = await _ensureUdpConnection(
          pubkeyHex,
          normalizedAddress,
        );
        final success = session != null &&
            await _ensureNoiseSession(
              transport: session,
              recipientPubkey: _hexToBytes(pubkeyHex),
              peerId: UdpTransportService.pathId(session, pubkeyHex),
            );
        if (success) {
          debugPrint(
            '[auto-udp] Proactive UDP connection to '
            '${pubkeyHex.substring(0, 8)} established',
          );
        } else {
          // Direct connection failed (likely NAT/firewall): the address
          // reaches the layer again from the social graph, by putPeerAddress
          // (spec §Connectivity and Address, "Address-change recovery").
          debugPrint(
            '[auto-udp] Proactive UDP connection to '
            '${pubkeyHex.substring(0, 8)} failed',
          );
        }
      } catch (e) {
        debugPrint(
          '[auto-udp] Error connecting to '
          '${pubkeyHex.substring(0, 8)}: $e',
        );
      }
    }();

    _autoUdpConnectInFlight[pubkeyHex] = task;
    try {
      await task;
    } finally {
      if (identical(_autoUdpConnectInFlight[pubkeyHex], task)) {
        _autoUdpConnectInFlight.remove(pubkeyHex);
      }
    }
  }

  /// Set up MessageRouter callbacks to dispatch to Redux and application layer
  void _setupRouterCallbacks() {
    // A message is kept before it is delivered and its last fragment
    // acknowledged to its sender, until the runtime acknowledges it (GNA
    // §2.9, §2.11), with the underlay of the session it arrived on.
    _messageRouter.keepDelivered = (messageId, senderMessageId, senderPubkey,
        payload, arrivalTransport) async {
      await _persistedQueue.keep(DeliveredQueueEntry(
        senderHex: _pubkeyToHex(senderPubkey),
        messageId: messageId,
        senderMessageId: senderMessageId,
        payload: payload,
        underlay: arrivalTransport.underlay,
      ));
    };
    _messageRouter.isKeptDelivered = (id) => _persistedQueue.isKept(id);

    // Message received from any transport
    _messageRouter.onMessageReceived = (messageId, senderMessageId,
        senderPubkey, payload, arrivalTransport) {
      // The underlay of the session the message arrived on, from the receive
      // path (not inferred from the peer's preferred/active carrier).
      final underlay = arrivalTransport.underlay;

      store.dispatch(
        MessageReceivedAction(
          messageId: messageId,
          underlay: underlay,
          senderPubkey: senderPubkey,
          payloadSize: payload.length,
        ),
      );
      onMessageReceived?.call(
          senderPubkey, payload, messageId, senderMessageId, underlay);
    };

    // Per-fragment ACK: settle the sender-side retransmit slot (spec
    // §Message Transport) on the sender's lane of the session it arrived on;
    // the lane is the session-authenticated sender's, so an acknowledgment
    // settles only a message sent to the peer it comes from.
    _messageRouter.onFragmentAckReceived =
        (senderPubkey, messageId, index, transport) {
      final sender = _messageSenderFor(transport);
      sender.handleFragmentAck(_pubkeyToHex(senderPubkey), messageId, index);
    };

    // Inbound fragment: acknowledge it on the medium it arrived on.
    _messageRouter.onFragmentAckRequested =
        (transport, peerId, messageId, index) async {
      if (peerId == null) return;
      final recipientPubkey = _pubkeyOfConnection(transport, peerId);
      if (recipientPubkey == null) return;
      final bytes = await _packetBytesForTransport(
        packet: GrassrootsPacket(
          type: PacketType.fragmentAck,
          payload: FragmentHandler.encodeFragmentAck(
              messageId: messageId, index: index),
        ),
        transport: transport,
        recipientPubkey: recipientPubkey,
        peerId: peerId,
      );
      if (bytes == null) return;
      if (transport.isIp) {
        await _sendIp(peerId, bytes);
      } else {
        await _bleService?.sendToPeer(peerId, bytes);
      }
    };

    // Map incoming UDP connections from any verified packet's sender: a
    // verified ANNOUNCE, or a packet a session decrypted.
    _messageRouter.onIpPeerIdentified = (senderPubkey, ipPeerId) {
      final pubkeyHex =
          senderPubkey.map((b) => b.toRadixString(16).padLeft(2, '0')).join();
      _udpService?.mapIncomingConnectionToPubkey(ipPeerId, pubkeyHex);
      _recordObservedWanAddress(senderPubkey);
    };

    _messageRouter.onNoiseHandshakeReceived =
        (packet, transport, {String? peerId}) async {
      try {
        // Serialized with every initiation on the medium (spec §Session
        // Establishment: one handshake per underlay per pair); an IK first
        // message names its sender only once it is read.
        final result = await _serializedHandshake(
          _handshakeChainOf(transport),
          () => _noiseSessions.handleHandshakePacket(
            packet,
            transport: transport,
            peerId: peerId,
            // The responder's trust check, before any response or state
            // (GNA §2.6): a key it does not answer learns nothing.
            acceptFirstMessage: (pattern, remotePubkey) =>
                _acceptsHandshakeFrom(pattern, remotePubkey, transport, peerId),
            // The manager transmits the response before releasing session
            // waiters, so a queued sender cannot race its first encrypted
            // packet ahead of the final handshake message.
            sendResponse: (payload, remotePubkey) => _sendNoiseHandshakePacket(
              transport: transport,
              recipientPubkey: remotePubkey,
              peerId: peerId,
              payload: payload,
            ).then((_) {}),
          ),
        );
        final remote = result.remotePubkey;
        debugPrint('[handshake] ${result.pattern.name} message from '
            '${_pubkeyToHex(remote).substring(0, 8)} on ${transport.name} '
            '${peerId ?? '-'}: session established='
            '${result.sessionEstablished}');
        if (result.sessionEstablished) {
          // The handshake authenticated the connection's identity — map any
          // still-anonymous inbound UDP connection to the peer's pubkey, and
          // a GATT leg to its peer.
          if (transport.isIp && peerId != null) {
            _udpService?.mapIncomingConnectionToPubkey(
              peerId,
              _pubkeyToHex(remote),
            );
          }
          _recordHandshakeIdentity(transport, remote, peerId);
          final hash = _noiseSessions.handshakeHashFor(transport, remote);
          if (result.provesPeer && hash != null) {
            _scoreAnswer(transport, remote,
                _addressOfPeerPath(transport, _pubkeyToHex(remote)), hash);
          }
          _onNoiseSessionEstablished(transport, remote);
          if (result.sentFinal) {
            _retransmitFinalUntilAttestation(transport, remote, peerId: peerId);
          }
        } else if (_noiseSessions.handshakeRetransmitPayload(
                transport, remote) !=
            null) {
          // We just sent XX message 2: retransmit it until message 3.
          _scheduleHandshakeRetransmit(transport, remote, peerId: peerId);
        }
      } catch (e) {
        debugPrint('[noise] Dropping handshake packet on ${transport.name} '
            '${peerId ?? '-'}: $e');
      }
    };

    // A new IK handshake answered while a session stood completes when the
    // initiator's first packet opens under it, and only then ends the
    // standing session (GNA §2.6).
    _noiseSessions.onSessionCompleted = (transport, remote, peerId) {
      if (transport.isIp && peerId != null) {
        _udpService?.mapIncomingConnectionToPubkey(peerId, _pubkeyToHex(remote));
      }
      _recordHandshakeIdentity(transport, remote, peerId);
      _onNoiseSessionEstablished(transport, remote);
    };

    _noiseSessions.onSessionEnded = (transport, remote) =>
        _pathScores.sessionEnded(_pubkeyToHex(remote), transport.underlay);

    _messageRouter.onAttestationReceived =
        (senderPubkey, payload, transport, handshakeHash) {
      unawaited(_onAttestationReceived(
          senderPubkey, payload, transport, handshakeHash));
    };

    _messageRouter.isSessionAttested =
        (senderPubkey, transport, handshakeHash) {
      final attestedOn =
          _attestedOn[_handshakePairKey(transport, senderPubkey)];
      return attestedOn != null && listEquals(attestedOn, handshakeHash);
    };

    _messageRouter.decryptSessionPacket =
        (packet, transport, {String? peerId}) async {
      try {
        // Resolve the connection's identity when the transport already knows
        // it (BLE deviceId→pubkey from the handshake or an ANNOUNCE; UDP
        // peerId names the pubkey once the connection is mapped). The session
        // manager falls back to its own connection→identity map from the
        // handshake, and over GATT to the session whose keys open the packet.
        final remotePubkey =
            peerId == null ? null : _pubkeyOfConnection(transport, peerId);
        // Where the packet came from, read before the decryption: the first
        // packet of a new session re-keys its path.
        final address =
            peerId == null ? null : _addressOfPath(transport, peerId);
        final decrypted = await _noiseSessions.decryptPacket(
          packet,
          transport: transport,
          peerId: peerId,
          remotePubkey: remotePubkey,
        );
        _scoreAnswer(transport, decrypted.$2, address, decrypted.$3);
        return decrypted;
      } catch (e) {
        debugPrint('[noise] Failed to decrypt session packet on '
            '${transport.name} ${peerId ?? '-'}: $e');
        return null;
      }
    };

    // Peer ANNOUNCE processed
    _messageRouter.onBleLegJoined = _onBleLegJoined;

    _messageRouter.onPeerAnnounced = (data, transport,
        {String? ipPeerId, bool inSession = false}) {
      final pubkeyHex = _pubkeyToHex(data.publicKey);
      // ANNOUNCE is identity beacon and heartbeat only (spec §ANNOUNCE and
      // Liveness): it carries no addresses, so nothing is registered from it.
      // Peer addresses reach the layer via putPeerAddress, fed by GLP.

      if (!inSession) {
        // The clear ANNOUNCE of a first contact under Open trust, admitted by
        // the gate (GNA §2.5): "the peers exchange ANNOUNCE first and run
        // Noise XX" (§2.6). Answer with ours once per connection, so that the
        // other side has the key to check our static against, and start the
        // handshake; where both start, the glare rule settles the pair.
        final announcedPeer = store.state.peers.getPeerByPubkeyHex(pubkeyHex);
        if (announcedPeer != null) {
          final connection = switch (transport) {
            PeerTransport.bleDirect =>
              _connectedBleDeviceIdForPeer(announcedPeer),
            PeerTransport.lan || PeerTransport.wan => ipPeerId,
          };
          if (connection != null &&
              !_noiseSessions.hasSession(transport, data.publicKey)) {
            unawaited(
                _sendClearAnnounce(transport, connection, reply: true));
          }
          unawaited(_startNoiseHandshakeForPeer(
            transport: transport,
            peer: announcedPeer,
            peerId: ipPeerId,
          ));
        }

        // onPeerDiscovered is the identity-learned event on a proximity
        // underlay: the clear ANNOUNCE of a first contact carries the nearby
        // peer's key before any session, so it is discovery, once per
        // identity (GNA §3.1). A session over a proximity underlay is the
        // other identity-learned event ([_onNoiseSessionEstablished]).
        final discoveredOn = switch (transport) {
          PeerTransport.bleDirect => ProximityUnderlay.pan,
          PeerTransport.lan => ProximityUnderlay.lan,
          PeerTransport.wan => null,
        };
        if (discoveredOn != null &&
            !_isRendezvousPubkeyHex(pubkeyHex) &&
            _discoveredOn[discoveredOn]!.add(pubkeyHex)) {
          _proximity(discoveredOn)?.onPeerDiscovered?.call(data.publicKey);
        }
      }

      _drainQueuedMessagesForPeer(data.publicKey);
    };

    // Signaling packet received from a rendezvous server.
    _messageRouter.onSignalingReceived =
        (senderPubkey, payload, {observedIp, observedPort}) =>
            _onSignalingReceived(senderPubkey, payload);
  }

  /// A signaling payload arrived over a session.  Signaling is between an
  /// agent and its rendezvous servers alone, so it is taken from a declared
  /// rendezvous server and from no one else: the address the server observes
  /// this agent at (spec §Connectivity and Address).
  void _onSignalingReceived(Uint8List senderPubkey, Uint8List payload) {
    final senderHex = _pubkeyToHex(senderPubkey);
    if (!_isRendezvousPubkeyHex(senderHex)) {
      debugPrint(
        'Dropping signaling from untrusted sender '
        '${senderHex.substring(0, 8)}...',
      );
      return;
    }
    final SignalingMessage message;
    try {
      message = const SignalingCodec().decode(payload);
    } catch (e) {
      debugPrint('Failed to decode signaling message: $e');
      return;
    }
    switch (message) {
      case AddrReflectMessage(:final ip, :final port):
        _onAddrReflected(senderPubkey, ip, port);
      case WebRtcRingMessage(:final key):
        unawaited(_answerRing(senderPubkey, key));
      case WebRtcCardMessage(:final key):
        final card = _cardPieces.add(_pubkeyToHex(key), message);
        if (card != null) unawaited(_onResignalCard(key, card));
      case WebRtcAbsentMessage(:final key):
      case WebRtcRefusedMessage(:final key):
        // A phone never rings, so it is never answered absent or refused.
        debugPrint('[resignal] $message for ${_pubkeyToHex(key).substring(0, 8)}'
            ', which this phone never asked for; dropped');
    }
  }

  // ===== The re-signal of a browser's lost WebRTC path =====
  //
  // GNA Section 4.2, "Re-signalling a browser's path", and Implementation
  // Notes, "The re-signal" (decision 51, Dan, 2026-12-18).  A phone never
  // rings: it answers a browser's ring, which its rendezvous server passed
  // on, with its card, and completes the connection from the browser's card.

  /// Each step of the re-signal this layer takes, with the key it concerns:
  /// `ring-answered` and `card-completed`.  For tests.
  @visibleForTesting
  void Function(String event, Uint8List key)? debugOnResignal;

  /// The pieces of the cards the re-signal brings, put together by sender.
  final WebRtcCardPieces _cardPieces = WebRtcCardPieces();

  /// The card this side made to answer a ring, by the ringer's pubkey hex,
  /// sent again, not made afresh, while it waits for the ringer's.
  final Map<String, String> _ringAnswers = {};

  /// [ringer] rang this phone through [server]: answer with this side's card
  /// toward it, made now, which replaces any connection to it, the ringer
  /// holding none; or, while the card made for an earlier ring of its waits,
  /// that card again.  A ring from a key that is not known is dropped.
  Future<void> _answerRing(Uint8List server, Uint8List ringer) async {
    final hex = _pubkeyToHex(ringer);
    final webRtc = _webRtc;
    if (webRtc == null ||
        !_isKnownPeerPubkey(ringer) ||
        _isRendezvousPubkeyHex(hex)) {
      debugPrint('[resignal] a ring from ${hex.substring(0, 8)}, not a known '
          'peer or no WebRTC here; dropped');
      return;
    }
    var card = _ringAnswers[hex];
    if (card == null || !webRtc.isPending(hex)) {
      _ringAnswers.remove(hex);
      try {
        card = await _webRtcCard(ringer);
      } on Object catch (e) {
        debugPrint('[resignal] no card for ${hex.substring(0, 8)}: $e');
        return;
      }
      _ringAnswers[hex] = card;
    }
    debugOnResignal?.call('ring-answered', ringer);
    for (final piece in WebRtcCardMessage.cut(ringer, card)) {
      await _sendSignalingTo(server, piece);
    }
  }

  /// The whole [card] of [from] arrived: where this side's card toward
  /// [from] waits, it completes it; otherwise it is dropped, a phone
  /// starting no connection on a card.
  Future<void> _onResignalCard(Uint8List from, String card) async {
    final hex = _pubkeyToHex(from);
    final webRtc = _webRtc;
    if (webRtc == null || !_isKnownPeerPubkey(from) || !webRtc.isPending(hex)) {
      debugPrint('[resignal] a card from ${hex.substring(0, 8)} that nothing '
          'waits for; dropped');
      return;
    }
    _ringAnswers.remove(hex);
    try {
      await _punchWebRtc(from, card);
      debugOnResignal?.call('card-completed', from);
    } on Object catch (e) {
      debugPrint('[resignal] the card from ${hex.substring(0, 8)} completes '
          'nothing: $e');
    }
  }

  /// Send [message] to the rendezvous server [server] inside this layer's
  /// session with it, on the IP underlay it stands on; false where none
  /// stands.
  Future<bool> _sendSignalingTo(
      Uint8List server, SignalingMessage message) async {
    for (final transport in ipSessions) {
      if (!_noiseSessions.hasSession(transport, server)) continue;
      final pathId =
          UdpTransportService.pathId(transport, _pubkeyToHex(server));
      final bytes = await _packetBytesForTransport(
        packet: GrassrootsPacket(
          type: PacketType.signaling,
          payload: const SignalingCodec().encode(message),
        ),
        transport: transport,
        recipientPubkey: server,
        peerId: pathId,
      );
      if (bytes == null) return false;
      return _sendIp(pathId, bytes);
    }
    return false;
  }

  /// Address reflection: a rendezvous server told us the address it observes
  /// us at — the NAT-translated address, external port included (spec
  /// §Connectivity and Address).
  void _onAddrReflected(Uint8List senderPubkey, String ip, int port) {
    debugPrint(
      '[rendezvous] Server ${_pubkeyToHex(senderPubkey).substring(0, 8)}... '
      'reflected our address',
    );

    final reflectedIp = IpAddress.tryParse(ip);
    if (reflectedIp == null) return;

    // Always update the display IP with the reflected address (IPv6 > IPv4).
    final currentIp = store.state.transports.publicIp;
    final isUpgrade =
        reflectedIp.type == IpAddressType.ipv6 || currentIp == null;
    if (isUpgrade || ip == currentIp) {
      store.dispatch(PublicIpUpdatedAction(ip));
    }

    if (_udpService == null ||
        !_udpAvailable ||
        !_udpService!.canDialAddress(reflectedIp)) {
      debugPrint(
        'Reflected ${reflectedIp.type == IpAddressType.ipv6 ? "IPv6" : "IPv4"} '
        'address $ip:$port — noted for display, but the current UDP '
        'socket cannot use that family.',
      );
      return;
    }

    _reflectedPublicIps[reflectedIp.type] = reflectedIp;
    final reflected = AddressInfo(reflectedIp, port).toAddressString();
    final previous = _publicAddress;
    if (reflected == previous) return; // No change

    debugPrint(
      'Public address updated via reflection: $previous → $reflected',
    );
    _publicAddress = reflected;
    store.dispatch(PublicAddressUpdatedAction(reflected));
    _resetRendezvousLogSuppression();
    unawaited(_syncDeclaredRendezvous(reason: 'reflected-address-updated'));
    // Spec onConnectivityStatus: RV-reflection-driven address change.
    wan?.onConnectivityStatusChanged?.call(previous, reflected);
  }

  /// Diff each peer's set of reachable transports against the previous store
  /// tick and fire the per-transport `onPeerConnected` / `onPeerDisconnected`
  /// callbacks for every medium that came up or went down. Delegates to the
  /// testable top-level [processReachabilityTransitions] function so the diff
  /// logic is unit-testable without a full `GrassrootsNetwork` harness.
  void _processReachabilityTransitions(PeersState peersState) {
    processReachabilityTransitions(
      peersState: peersState,
      lastKnownUnderlays: _lastKnownUnderlays,
      onConnected: onPeerConnected,
      onDisconnected: onPeerDisconnected,
    );
  }

  /// Set up callbacks for BLE transport service
  void _setupBleServiceCallbacks() {
    if (_bleService == null) return;

    // Forward BLE packets to the MessageRouter, preserving each device
    // connection's arrival order through async processing (spec §Session
    // Establishment).
    _bleService!.onBlePacketReceived =
        (packet, {String? bleDeviceId, int? rssi, BleRole? bleRole}) {
      _enqueueRx('ble:${bleDeviceId ?? "?"}', () async {
        await _messageRouter.processPacket(
          packet,
          transport: PeerTransport.bleDirect,
          bleDeviceId: bleDeviceId,
          bleRole: bleRole,
          rssi: rssi,
        );
      });
    };

    // A clear ANNOUNCE is a first contact's, under Open trust; under Closed
    // trust it "is ignored and its connection dropped" (GNA §2.5, Trust
    // gating), the PAN level alone governing a PAN encounter (§2.7). A known
    // peer is contacted with IK, and needs no ANNOUNCE.
    _messageRouter.shouldAcceptBleAnnounce =
        (senderPubkey, {String? bleDeviceId, BleRole? bleRole}) =>
            _acceptsClearAnnounce(PeerTransport.bleDirect);

    _messageRouter.onBleAnnounceRejected = (senderPubkey, bleDeviceId) {
      if (bleDeviceId == null) return;
      // Not a leg that carries the pair's session.
      final carrier = _bleService?.getPubkeyForPeerId(bleDeviceId);
      if (carrier != null &&
          _noiseSessions.hasSession(PeerTransport.bleDirect, carrier)) {
        return;
      }
      unawaited(_bleService?.disconnectDevice(bleDeviceId));
    };

    // BLE-level disconnect cleans up the per-transport Noise session.
    // The application-level onPeerDisconnected for the BLE medium is fired by
    // the reachability subscriber when this peer's BLE session drops.
    _bleService!.onPeerDisconnected = (peer) {
      debugPrint('BLE Peer disconnected: ${peer.displayName}');
      _noiseSessions.reset(PeerTransport.bleDirect, peer.publicKey);
    };

    // A GATT leg came up (GNA §3.3, Connection and Identity): "Upon BLE
    // connection to a recognized presence, the peers establish the IK session
    // ... over the GATT connection directly; to an unrecognized presence
    // under Open trust, they first exchange ANNOUNCE".
    _bleService!.connectionStream.listen((event) {
      if (event.connected) {
        _onBleLegReady(event.peerId);
      } else {
        debugPrint('BLE device disconnected: ${event.peerId}');
        _logLinkDropped(event.peerId);
        _clearAnnouncedOn.remove('ble:${event.peerId}');
        _joiningLegs.remove(event.peerId)?.cancel();
        _joinFellBack.remove(event.peerId);
      }
    });
  }

  /// Set up callbacks for UDP transport service
  void _setupUdpServiceCallbacks() {
    if (_udpService == null) return;

    // The record of a clear ANNOUNCE sent on a UDP connection goes with the
    // connection: a later contact at the same address is a new connection,
    // and its ANNOUNCE is answered.
    _udpService!.onPathClosed =
        (addressKey) => _clearAnnouncedOn.remove('udp:$addressKey');

    // A datagram from a cached LAN address is its answer: its count of
    // unanswered handshakes is cleared ([_closeLanRound]).
    _udpService!.onDatagramFrom = _lanAddressAnswered;

    // Forward UDP data to the MessageRouter, preserving each connection's
    // arrival order through async processing (spec §Session Establishment).
    _udpService!.onUdpDataReceived = (session, peerId, data) {
      _enqueueRx('udp:$peerId', () async {
        try {
          final packet = GrassrootsPacket.deserialize(data);
          // Observed source address: the path's remote address, if known.
          // Used by the signaling matcher to learn cold-call senders' public
          // addresses.
          final remote = _udpService?.getRemoteAddress(peerId);
          await _messageRouter.processPacket(
            packet,
            transport: session,
            ipPeerId: peerId,
            observedIp: remote?.ip.address,
            observedPort: remote?.port,
          );
        } catch (e) {
          debugPrint('Failed to process UDP packet from $peerId: $e');
        }
      });
    };

    // A clear ANNOUNCE over IP is a first contact's on the LAN under Open
    // trust; any other "is ignored and its connection dropped" (GNA §2.5,
    // Trust gating): WAN contact runs IK with the expected key and sends no
    // ANNOUNCE before it.
    _messageRouter.shouldAcceptIpAnnounce = (senderPubkey, {ipPeerId}) {
      final session = ipPeerId == null ? null : _sessionOfIpPath(ipPeerId);
      return session != null && _acceptsClearAnnounce(session);
    };

    _messageRouter.onIpAnnounceRejected = (senderPubkey, ipPeerId) {
      if (ipPeerId == null) return;
      // Not a path that carries a session.
      final carrier = _pubkeyOfConnection(PeerTransport.wan, ipPeerId);
      final session = _sessionOfIpPath(ipPeerId);
      if (carrier != null &&
          session != null &&
          _noiseSessions.hasSession(session, carrier)) {
        return;
      }
      unawaited(_disconnectIpPath(ipPeerId));
    };

    // Listen to connection events — update Redux state and log
    _udpService!.connectionStream.listen((event) {
      // A temp path — its id is the address, not a public key — belongs to a
      // peer the layer has not identified yet: an unsolicited inbound datagram,
      // or an outbound LAN cold call. There is no identity to record against,
      // and the Redux state is a projection of what the transports report, not
      // an inference from it, so nothing identity-keyed happens here. The
      // handshake or the ANNOUNCE that names the peer re-keys the path and
      // fires a second connection event under the real key, and that one does
      // this work.
      final identified = UdpTransportService.parsePathId(event.peerId);
      if (identified == null) {
        debugPrint(
          'UDP path ${event.connected ? "opened" : "closed"} for the '
          'unidentified ${event.peerId}',
        );
        return;
      }
      // The path is one IP session's — the LAN's or the WAN's — and what it
      // reports concerns that session alone.
      final session = identified.session;
      final pubkeyHex = identified.pubkeyHex;
      if (event.connected) {
        debugPrint('UDP peer connected: ${event.peerId}');
        // Opening a path is not traffic from the peer: no datagram of its
        // may have come (an outbound association sends nothing).  The path
        // ages from its opening, which the carrier records when it sets the
        // path, until one does ([computeStaleIpPeerPubkeys]).
        {
          // Incoming: a peer reached us at our public address without us
          // first opening a NAT mapping for them. Record that our current
          // address accepted unsolicited inbound.
          //
          // Outgoing: we reached the peer at their advertised address
          // without any punch coordination. Record that their address
          // accepted unsolicited inbound.
          final peer = _peersState.getPeerByPubkeyHex(pubkeyHex);
          final observedRemote = _udpService!.getRemoteAddress(event.peerId);
          final peerCandidates = _udpCandidatesForPeer(peer);
          final matchedAdvertisedAddress = observedRemote != null &&
              peerCandidates.any((candidate) {
                final parsed = parseAddressString(candidate);
                return parsed != null &&
                    observedRemote.ip.address == parsed.ip.address &&
                    observedRemote.port == parsed.port;
              });

          if (event.isIncoming) {
            // Only record inbound reachability if the peer reached us on the same
            // address they advertise publicly. This avoids treating LAN or
            // link-local paths as unsolicited public reachability.
            if (peer?.hasPublicUdpAddress == true && matchedAdvertisedAddress) {
              store.dispatch(UnsolicitedInboundObservedAction());
            } else {
              debugPrint(
                'Ignoring inbound reachability observation for ${event.peerId}: '
                'peer advertised=${peer?.udpAddress}, observed=$observedRemote',
              );
            }
          } else if (peer != null) {
            // Bind peer reachability observation to the exact advertised address
            // that succeeded, not just any direct path.
            if (peer.hasPublicUdpAddress && matchedAdvertisedAddress) {
              final remote = _udpService!.getRemoteAddress(event.peerId);
              final reachedAdvertisedAddress = remote != null &&
                  peerCandidates.any((candidate) {
                    final advertised = parseAddressString(candidate);
                    return advertised != null &&
                        remote.port == advertised.port &&
                        remote.ip.address == advertised.ip.address;
                  });
              if (reachedAdvertisedAddress) {
                store.dispatch(PeerDirectReachObservedAction(peer.publicKey));
              } else {
                debugPrint(
                  'Skipping direct-reach observation for ${event.peerId}: connected to '
                  '${remote?.ip.address ?? "unknown"}:${remote?.port ?? 0} '
                  'but advertised ${peer.udpAddress ?? "none"}',
                );
              }
            } else {
              debugPrint(
                'Ignoring peer direct-reach observation for ${event.peerId}: '
                'peer advertised=${peer.udpAddress}, observed=$observedRemote',
              );
            }
          }
        }
      } else {
        debugPrint('UDP peer disconnected: ${event.peerId}');
        final disconnectedPeer = _peersState.getPeerByPubkeyHex(pubkeyHex);
        if (disconnectedPeer != null) {
          _onUdpPeerDisconnected(disconnectedPeer, session);
        }
      }
      if (!event.connected) {
        // Disconnect is immediate — drop reachability over this underlay now.
        store.dispatch(
          PeerIpSessionChangedAction(
            pubkeyHex: pubkeyHex,
            underlay: session.underlay,
            connected: false,
          ),
        );
      }
      if (event.connected) {
        _drainQueuedMessagesForPeer(_hexToBytes(pubkeyHex));
      }
    });
  }

  /// Fired when a UDP path of the IP [session] ended or its ANNOUNCE
  /// keepalive timed out: that session goes with it, and the peer's session
  /// on the other IP underlay stands.  Reachability per underlay is tracked
  /// by the reachability subscriber on the store, which fires
  /// onPeerDisconnected for the underlay that went down; recovery is the
  /// heartbeat sweep's and the social graph's (spec §Connectivity and
  /// Address, "Address-change recovery").
  void _onUdpPeerDisconnected(PeerState peer, PeerTransport session) {
    _noiseSessions.reset(session, peer.publicKey);
  }

  /// Called by the host app when it returns to the foreground.
  ///
  /// Two steps, in order:
  ///   1. Probe the raw UDP sockets and rebind the transport if the OS
  ///      poisoned them while we were backgrounded (Android in particular
  ///      EPERMs background sends and leaves the socket FD in a permanently
  ///      broken state — fixable only by close + bind).
  ///   2. Re-sync the declared rendezvous servers (an existing path may be
  ///      bound to a NAT mapping that lapsed in the background, or the rebind
  ///      in step 1 just dropped every path).
  Future<void> onAppResumed() async {
    debugPrint('[lifecycle] App resumed — probing sockets, re-syncing RVs');
    if (_udpService != null && _udpAvailable) {
      final rebound = await _udpService!.probeAndRebindIfDead();
      if (rebound) {
        debugPrint('[lifecycle] UDP transport rebound after foreground probe');
      }
    }
    unawaited(_syncDeclaredRendezvous(reason: 'app-resumed'));
    _drainQueuedMessagesForLivePeers();
  }

  /// Clean up resources
  Future<void> dispose() async {
    // Release every place declaration: platforms bound how many geofences an
    // application may register, so none may outlive the layer.
    await _places?.dispose();
    _connectivitySubscription?.cancel();
    _connectivitySubscription = null;
    _storeSubscription?.cancel();
    _storeSubscription = null;
    _announceTimer?.cancel();
    _scanTimer?.cancel();

    // Wait for any in-flight transport update to finish before disposing
    if (_transportUpdateLock != null) {
      await _transportUpdateLock;
      _transportUpdateLock = null;
    }

    await stop();

    _outboundMessageQueue.clear();
    _outboundQueueDrainsInProgress.clear();

    for (final deadline in _attestationDeadlines.values) {
      deadline.timer.cancel();
    }
    _attestationDeadlines.clear();
    for (final beside in _lanBesideSession.values) {
      beside.timer.cancel();
    }
    _lanBesideSession.clear();
    for (final timer in _handshakeRetransmits.values) {
      timer.cancel();
    }
    _handshakeRetransmits.clear();

    _noiseSessions.dispose();

    if (_bleService != null) {
      await _bleService!.dispose();
    }

    for (final service in _holePunchServices.values) {
      service.dispose();
    }
    _holePunchServices.clear();

    if (_udpService != null) {
      await _udpService!.dispose();
    }

    // Every save of the queue begun so far, so that a layer instantiated
    // next with the same store reads the queue as this one left it.
    await _persistedQueue.flush();
  }

  /// Re-dial each declared rendezvous server with no connection standing
  /// (GNA §4.3, Address-change recovery: "The heartbeat sweep therefore
  /// re-initiates connections to the known peers and the declared rendezvous
  /// servers"; §2.5, Heartbeat): one attempt per server per tick, an attempt
  /// in flight not repeated ([_syncDeclaredRendezvous]).
  void _holdRendezvousSessions() {
    if (_udpService == null || !_udpAvailable) return;
    final down = [
      for (final server in _rendezvousServers.values)
        if (!ipSessions.any((s) => _hasIpPath(s, server.pubkeyHex))) server,
    ];
    if (down.isEmpty) return;
    unawaited(_syncDeclaredRendezvous(configs: down, reason: 'heartbeat'));
  }

  /// Re-initiate a connection to each unreachable known peer at its recorded
  /// address (GNA §2.5, Heartbeat: "The same heartbeat tick drives
  /// reconnection attempts towards unreachable known peers ... and the replay
  /// of queued messages once a recipient is live again"; §4.3, Address-change
  /// recovery: "The heartbeat sweep therefore re-initiates connections to the
  /// known peers").  Sessions are per underlay (spec §Session Establishment),
  /// so the recorded address is dialed whenever the peer is not reachable
  /// over the session that address falls under (decision 8) — the WAN's, for
  /// a WAN address — whatever its other sessions: a live LAN session does not
  /// stand in for the WAN one.  A recorded address under no underlay this
  /// layer runs is not dialed, nor, where the layer runs the LAN, a WAN
  /// address behind the agent's own public IP (decision 52).  A dial in flight is not repeated
  /// ([_connectToPeerViaUdp]); one that failed is made again on the next
  /// tick.  The session's
  /// attestation exchange makes the peer reachable, and that drains its
  /// queue.
  ///
  /// A peer known only from its LAN instance has no recorded address, so the
  /// dial book does not reach it; [_redialLanMatches] redials it from the
  /// instance cache instead. Completes when its dials, by recorded address
  /// and by LAN instance, have; the heartbeat does not wait for it.
  Future<void> _sweepKnownPeers() async {
    if (_udpService == null || !_udpAvailable) return;
    final dials = <Future<void>>[];
    for (final entry in store.state.knownPeers.dialBook.entries) {
      final peer = _peersState.getPeerByPubkeyHex(entry.key);
      final address = peer?.udpAddress ?? entry.value;
      final parsed = parseAddressString(address);
      final session = parsed == null ? null : _ipSessionFor(parsed.ip.toInternetAddress());
      // An address under no underlay this layer runs has no session to be
      // had: it is not dialed, on this tick or any other.
      if (session == null) continue;
      if (peer != null && peer.reachableUnderlays.contains(session.underlay)) {
        continue;
      }
      // Behind the agent's own public IP: the LAN covers the peer, not the
      // WAN (decision 52).
      if (_behindOwnPublicIp(entry.key, parsed!.ip)) continue;
      dials.add(_connectToPeerViaUdp(entry.key, address));
    }
    dials.add(_redialLanMatches());
    // LAN browsing the platform failed to start, or to start again, is
    // started again on the tick, as a failed dial is.
    final lan = _lanDiscovery;
    if (lan != null) dials.add(lan.ensureBrowsing());
    await Future.wait(dials);
  }

  /// Redial each known peer with no LAN session whose LAN instance resolved
  /// within the cache window (two slots), by the deterministic initiator only,
  /// as [_tryLanContact] does on resolution — whatever its other sessions: a
  /// live WAN session does not stand in for the LAN one. One dial per peer,
  /// its path at the address resolved last and its handshake sent to every
  /// address the peer's instances resolved to ([_lanAddressesOf]), so a
  /// port the peer has left, resolved after the one it holds, does not keep
  /// it unreached. Unmatched instances are not dialed here: that would
  /// cold-call them on every tick.
  Future<void> _redialLanMatches() async {
    final udp = _udpService;
    if (udp == null) return;
    final cutoff =
        DateTime.now().subtract(GrassrootsIdentity.bleSlotDuration * 2);
    final known = store.state.knownPeers.known.keys.map(_hexToBytes).toList();
    final myHex = _pubkeyToHex(_identity.publicKey);
    // Each matched peer's address resolved last.
    final latest = <String, ({String address, DateTime at})>{};
    for (final entry in _lanResolvedInstances.entries) {
      if (entry.value.at.isBefore(cutoff)) continue;
      final matched = matchLanToken(entry.value.token, known);
      if (matched == null) continue;
      final pubkeyHex = _pubkeyToHex(matched);
      final previous = latest[pubkeyHex];
      if (previous == null || !entry.value.at.isBefore(previous.at)) {
        latest[pubkeyHex] = (address: entry.key, at: entry.value.at);
      }
    }
    final dials = <Future<void>>[];
    for (final MapEntry(key: pubkeyHex, value: entry) in latest.entries) {
      final parsed = parseAddressString(entry.address);
      if (parsed == null) continue;
      final session = _ipSessionFor(parsed.ip.toInternetAddress());
      if (session == null) continue;
      final peer = _peersState.getPeerByPubkeyHex(pubkeyHex);
      if (peer != null && peer.reachableUnderlays.contains(session.underlay)) {
        continue;
      }
      if (_hasIpPath(session, pubkeyHex)) continue;
      if (myHex.compareTo(pubkeyHex) >= 0) continue;
      dials.add(_dialLanMatch(pubkeyHex, parsed));
    }
    await Future.wait(dials);
  }

  /// Start the periodic ANNOUNCE timer
  void _startAnnounceTimer() {
    _announceTimer?.cancel();
    _announceTimer = Timer.periodic(config.announceInterval, (_) {
      _broadcastAnnounce();
      _broadcastAnnounceOverIp();
      _holdRendezvousSessions();
      unawaited(_sweepKnownPeers());
      _removeStalePeers();
      _drainQueuedMessagesForLivePeers();
      unawaited(_refreshLocalNetwork());
      // The same tick catches an interface address the platform reported
      // through no event at all; a dial needs one for its local end.
      unawaited(_refreshLocalHostAddresses());
    });
  }

  /// Start the periodic scan timer
  void _startScanTimer() {
    _scanTimer?.cancel();
    if (config.scanDuration == null) {
      // BLE start() already requested a continuous scan. Do not replace it
      // with the finite default scan window from BleTransportService.scan().
      return;
    }
    _scanTimer = Timer.periodic(config.scanInterval, (_) {
      // debugPrint('Scan timer is up! Scanning for new devices 📡');
      _periodicScan();
    });
  }

  /// Perform a periodic scan for new BLE devices
  Future<void> _periodicScan() async {
    if (!_bleAvailable) return;
    try {
      store.dispatch(BleScanningChangedAction(true));
      await _bleService!.scan(timeout: config.scanDuration);
    } catch (e) {
      debugPrint('Periodic scan failed: $e');
    } finally {
      store.dispatch(BleScanningChangedAction(false));
    }
  }

  /// The heartbeat over the PAN (GNA §2.5, Heartbeat): ANNOUNCE inside the
  /// session of each GATT leg that carries one, "on every live connection";
  /// on a leg that carries none, its contact afresh ([_contactBleLeg]).
  Future<void> _broadcastAnnounce() async {
    final service = _bleService;
    if (service == null || !_bleAvailable) return;
    for (final deviceId in service.connectedPeerIds) {
      _contactBleLeg(deviceId);
    }
  }

  /// The heartbeat over IP (GNA §2.5, Heartbeat): ANNOUNCE inside every IP
  /// session, the LAN's and the WAN's alike, over UDP or WebRTC; on an
  /// identified path that carries no session, toward a key this side
  /// expects, the IK handshake afresh.
  Future<void> _broadcastAnnounceOverIp() async {
    final udp = _udpAvailable ? _udpService : null;
    final webRtc = _webRtc;
    if (udp == null && webRtc == null) return;
    for (final peer in _peersState.peersList) {
      final pubkey = peer.publicKey;
      for (final session in ipSessions) {
        final pathId = UdpTransportService.pathId(session, peer.pubkeyHex);
        if (!(webRtc?.hasPath(pathId) ?? false) &&
            !(udp?.hasPath(session, peer.pubkeyHex) ?? false)) {
          continue;
        }
        if (_noiseSessions.hasSession(session, pubkey)) {
          await _announceInSession(session, pubkey);
        } else if (_patternToward(session, pubkey) == NoisePattern.ik) {
          unawaited(_ensureNoiseSession(
            transport: session,
            recipientPubkey: pubkey,
            peerId: pathId,
          ));
        }
      }
    }
  }

  /// How long a peripheral GATT leg under Open trust waits for the central's
  /// handshake before it sends the ANNOUNCE of a first contact: the central
  /// sees our advertisement and may recognize our token, and a central under
  /// Closed trust drops a connection an ANNOUNCE arrives on before the
  /// handshake (GNA §2.5, Trust gating), while the peripheral end of a leg
  /// cannot tell who dialed it until something arrives.
  static const Duration _peripheralAnnounceDelay =
      Duration(milliseconds: 1500);

  /// A GATT leg came up (GNA §3.3, Connection and Identity).
  void _onBleLegReady(String deviceId) {
    debugPrint('[stage 2] Connection established: GATT link $deviceId');
    if (deviceId.startsWith('peripheral:') &&
        store.state.settings.isOpenOn(ProximityUnderlay.pan) &&
        _bleService?.getPubkeyForPeerId(deviceId) == null) {
      Timer(_peripheralAnnounceDelay, () {
        if (_bleService?.isDeviceConnected(deviceId) ?? false) {
          _contactBleLeg(deviceId);
        }
      });
      return;
    }
    _contactBleLeg(deviceId);
  }

  /// Contact over the GATT leg [deviceId] (GNA §3.3): on a leg of a peer the
  /// pair holds a session with, ANNOUNCE inside it, which identifies the leg
  /// to the other side; on a leg to a recognized presence the pair holds a
  /// live PAN session with, that session, joined by the ANNOUNCE it carries
  /// ([_joinPanSession]), no handshake run on it (GNA §3.3, decision 50;
  /// [recognizedLegContact]);
  /// on a leg to a recognized presence with no live PAN session, the IK session
  /// with the key its token names, "over the GATT connection directly" (GNA
  /// §3.3), so the handshake that completes on the leg identifies it on both
  /// sides; on any other leg, under Open trust, the
  /// ANNOUNCE of a first contact, before XX. Under Closed trust "no ANNOUNCE
  /// is sent or answered before the handshake" (GNA §2.5), and an
  /// unrecognized leg is left to the other side.
  void _contactBleLeg(String deviceId) {
    final service = _bleService;
    if (service == null || !_bleAvailable) return;
    final mapped = service.getPubkeyForPeerId(deviceId);
    if (mapped != null &&
        _noiseSessions.hasSession(PeerTransport.bleDirect, mapped)) {
      final short = _pubkeyToHex(mapped).substring(0, 8);
      switch (mappedLegContact(
        panSessionLastSeen: _peersState.getPeerByPubkey(mapped)?.lastBleSeen,
        staleThreshold: config.announceInterval * 2,
      )) {
        case MappedLegContact.announceInSession:
          debugPrint('[stage 4] Session holds on GATT link $deviceId with '
              '$short: in-session ANNOUNCE');
          unawaited(_announceInSession(PeerTransport.bleDirect, mapped,
              peerId: deviceId));
        case MappedLegContact.ikHandshake:
          debugPrint('[stage 4] The PAN session with $short is not live (no '
              'authenticated traffic within '
              '${(config.announceInterval * 2).inSeconds} s): IK handshake '
              'on GATT link $deviceId');
          unawaited(_ensureNoiseSession(
            transport: PeerTransport.bleDirect,
            recipientPubkey: mapped,
            peerId: deviceId,
            besideSession: true,
          ));
      }
      return;
    }
    final recognized = service.getKnownPeerPubkeyHintForPeerId(deviceId);
    if (recognized != null &&
        recognizedLegContact(
              panSessionHeld:
                  _noiseSessions.hasSession(PeerTransport.bleDirect, recognized),
              panSessionLastSeen:
                  _peersState.getPeerByPubkey(recognized)?.lastBleSeen,
              joinFellBack: _joinFellBack.contains(deviceId),
              staleThreshold: config.announceInterval * 2,
            ) ==
            RecognizedLegContact.joinPanSession) {
      _joinPanSession(deviceId, recognized);
      return;
    }
    if (recognized != null) {
      if (_noiseSessions.hasSession(PeerTransport.bleDirect, recognized) &&
          !_joinFellBack.contains(deviceId)) {
        debugPrint('[stage 3] The PAN session with '
            '${_pubkeyToHex(recognized).substring(0, 8)} is not live (no '
            'authenticated traffic within '
            '${(config.announceInterval * 2).inSeconds} s): GATT link '
            '$deviceId does not join it and runs IK');
      }
      if (_stage3Links.add(deviceId)) {
        debugPrint('[stage 3] Peer identified: GATT link $deviceId is '
            '${_pubkeyToHex(recognized).substring(0, 8)}, by its recognition '
            'token; IK handshake on it');
      }
      unawaited(_ensureNoiseSession(
        transport: PeerTransport.bleDirect,
        recipientPubkey: recognized,
        peerId: deviceId,
        besideSession: true,
      ));
      return;
    }
    if (!store.state.settings.isOpenOn(ProximityUnderlay.pan)) {
      debugPrint('[ble-announce] No ANNOUNCE to the unrecognized $deviceId '
          '(closed PAN trust)');
      return;
    }
    unawaited(_sendClearAnnounce(PeerTransport.bleDirect, deviceId));
  }

  /// Connections this side sent the clear ANNOUNCE of a first contact on, by
  /// medium and by GATT leg or by the peer's address: an ANNOUNCE is answered
  /// once per connection, so two sides answering each other do not repeat it
  /// without end.  An entry goes with its connection: a GATT leg's when the
  /// leg disconnects, a UDP path's when no path stands at its address
  /// ([UdpTransportService.onPathClosed]).
  final Set<String> _clearAnnouncedOn = {};

  /// GATT legs this side joined to a standing PAN session by the in-session
  /// ANNOUNCE, each with its fallback timer: a leg on which nothing opens
  /// under the session within one heartbeat interval runs IK as a first leg
  /// does (GNA Implementation Notes, "Dual-role BLE", decision 50).
  final Map<String, Timer> _joiningLegs = {};

  /// GATT legs whose join fell back to IK: the heartbeat's contact of such a
  /// leg runs IK, not the join again.
  final Set<String> _joinFellBack = {};

  /// The GATT leg [deviceId], dialled to the recognized presence [pubkey]
  /// while the pair's PAN session stands, carries that session and runs no
  /// handshake (GNA §3.3; Implementation Notes, "Dual-role BLE", decision
  /// 50): the in-session ANNOUNCE on it at once, the peer mapping the leg by
  /// the session whose keys open it and answering with its own, which maps
  /// it here ([_onBleLegJoined]).  The session is not replaced, so packets
  /// in flight under it on the other leg still open.  The leg is not this
  /// side's peer's until the answer opens under the session: the token alone
  /// is a hint, which a spoofed advertisement could carry.
  void _joinPanSession(String deviceId, Uint8List pubkey) {
    if (_joiningLegs.containsKey(deviceId)) return;
    final short = _pubkeyToHex(pubkey).substring(0, 8);
    debugPrint('[stage 3] Peer identified: GATT link $deviceId is $short, by '
        'its recognition token; joins the PAN session by the in-session '
        'ANNOUNCE');
    _stage3Links.add(deviceId);
    _joiningLegs[deviceId] = Timer(config.announceInterval, () {
      _joiningLegs.remove(deviceId);
      final service = _bleService;
      if (service == null || !service.isDeviceConnected(deviceId)) return;
      if (service.getPubkeyForPeerId(deviceId) != null) return;
      debugPrint('[stage 3] Nothing opened under the PAN session on GATT '
          'link $deviceId within ${config.announceInterval.inSeconds} s: IK '
          'handshake on it');
      _joinFellBack.add(deviceId);
      _contactBleLeg(deviceId);
    });
    unawaited(_announceInSession(PeerTransport.bleDirect, pubkey,
        peerId: deviceId));
  }

  /// The ANNOUNCE [pubkey]'s PAN session carried mapped the GATT leg
  /// [deviceId] to it, the leg running no handshake (decision 50).  The
  /// peripheral end answers with its own in-session ANNOUNCE, which maps the
  /// leg at the central; the central, whose join this answer is, does not
  /// answer again.
  void _onBleLegJoined(Uint8List pubkey, String deviceId) {
    final joining = _joiningLegs.remove(deviceId);
    joining?.cancel();
    _logLegJoined(pubkey, deviceId);
    if (joining == null) {
      unawaited(_announceInSession(PeerTransport.bleDirect, pubkey,
          peerId: deviceId));
    }
  }

  // ===== Link-stage logging (TUM thesis, "Link states") =====

  /// GATT links logged at stage 3, Peer identified.
  final Set<String> _stage3Links = {};

  /// The GATT links at stage 4, Noise handshake complete, by peer key hex.
  final Map<String, Set<String>> _stage4Links = {};

  /// Peers whose pair is at stage 6, Link settled.
  final Set<String> _settledPeers = {};

  /// Peers with a GATT link at stage 4 and no PAN message settled since:
  /// the next one settled is stage 5, Link usable.
  final Set<String> _awaitingStage5 = {};

  /// Stage 4 on the GATT link [deviceId] with [pubkey] (stage 3 too, where
  /// the handshake is what identified it), and stage 6 once the pair holds
  /// a link at stage 4 in each direction.
  void _logHandshakeComplete(Uint8List pubkey, String deviceId) {
    final hex = _pubkeyToHex(pubkey);
    final short = hex.substring(0, 8);
    if (_stage3Links.add(deviceId)) {
      debugPrint('[stage 3] Peer identified: GATT link $deviceId is $short, '
          'by the Noise handshake');
    }
    debugPrint('[stage 4] Noise handshake complete: GATT link $deviceId '
        'with $short');
    _logLegSecured(hex, deviceId);
  }

  /// Stage 4 on a GATT link that joined the pair's standing PAN session
  /// (decision 50): it is secured by that session, with no handshake of its
  /// own.
  void _logLegJoined(Uint8List pubkey, String deviceId) {
    final hex = _pubkeyToHex(pubkey);
    final short = hex.substring(0, 8);
    if (_stage3Links.add(deviceId)) {
      debugPrint('[stage 3] Peer identified: GATT link $deviceId is $short, '
          'by the ANNOUNCE its session carried');
    }
    debugPrint('[stage 4] Joined the PAN session: GATT link $deviceId with '
        '$short, no handshake run on it');
    _logLegSecured(hex, deviceId);
  }

  void _logLegSecured(String hex, String deviceId) {
    final short = hex.substring(0, 8);
    _awaitingStage5.add(hex);
    final links = _stage4Links.putIfAbsent(hex, () => <String>{})
      ..add(deviceId);
    final central = links.where((l) => l.startsWith('central:'));
    final peripheral = links.where((l) => l.startsWith('peripheral:'));
    if (central.isNotEmpty &&
        peripheral.isNotEmpty &&
        _settledPeers.add(hex)) {
      debugPrint('[stage 6] Link settled with $short: GATT links '
          '${central.join(',')} and ${peripheral.join(',')}, under the '
          'pair\'s PAN session');
    }
  }

  /// The GATT link [deviceId] dropped: it leaves every stage, and a pair it
  /// settled is settled no longer.
  void _logLinkDropped(String deviceId) {
    _stage3Links.remove(deviceId);
    for (final entry in _stage4Links.entries) {
      if (!entry.value.remove(deviceId)) continue;
      final hex = entry.key;
      final settled = entry.value.any((l) => l.startsWith('central:')) &&
          entry.value.any((l) => l.startsWith('peripheral:'));
      if (!settled && _settledPeers.remove(hex)) {
        debugPrint('[stage 6] Link settled no longer with '
            '${hex.substring(0, 8)}: GATT link $deviceId dropped');
      }
    }
  }

  String? _clearAnnounceKey(PeerTransport transport, String connection) {
    switch (transport) {
      case PeerTransport.bleDirect:
        return 'ble:$connection';
      case PeerTransport.lan:
      case PeerTransport.wan:
        final remote = _udpService?.getRemoteAddress(connection);
        return remote == null
            ? null
            : 'udp:${AddressInfo(remote.ip, remote.port).toAddressString()}';
    }
  }

  /// Send our ANNOUNCE in clear on [connection], the identity bootstrap of a
  /// first contact under Open trust (GNA §2.5); with [reply], only where this
  /// side has not sent one on that connection yet.  A LAN cold call ([call])
  /// is not recorded: the instance called may have ignored it under Closed
  /// trust, and a recorded call would leave the ANNOUNCE that instance sends
  /// once it opens unanswered, and its handshake refused for want of ours.
  Future<bool> _sendClearAnnounce(
    PeerTransport transport,
    String connection, {
    bool reply = false,
    bool call = false,
  }) async {
    final key = _clearAnnounceKey(transport, connection);
    if (key != null && !call && !_clearAnnouncedOn.add(key) && reply) {
      return false;
    }
    final bytes = _announcePacket().serialize();
    final sent = switch (transport) {
      PeerTransport.bleDirect =>
        await _bleService?.sendToPeer(connection, bytes) ?? false,
      PeerTransport.lan || PeerTransport.wan => await _sendIp(connection, bytes),
    };
    if (!sent) {
      debugPrint('[announce] Failed to send ANNOUNCE on $connection');
    }
    return sent;
  }

  /// Send our ANNOUNCE inside the session with [pubkey] on [transport] (GNA
  /// §2.5: "Once the session is established, ANNOUNCE is sent inside it, and
  /// repeats periodically ... on every live connection"), over [peerId] or
  /// the peer's connection on that medium.
  Future<bool> _announceInSession(
    PeerTransport transport,
    Uint8List pubkey, {
    String? peerId,
  }) async {
    if (!_noiseSessions.hasSession(transport, pubkey)) return false;
    final connection = peerId ??
        switch (transport) {
          PeerTransport.bleDirect => _bleService?.getPeerIdForPubkey(pubkey),
          PeerTransport.lan || PeerTransport.wan =>
            UdpTransportService.pathId(transport, _pubkeyToHex(pubkey)),
        };
    if (connection == null) return false;
    final bytes = await _packetBytesForTransport(
      packet: _announcePacket(),
      transport: transport,
      recipientPubkey: pubkey,
      peerId: connection,
    );
    if (bytes == null) return false;
    return switch (transport) {
      PeerTransport.bleDirect =>
        await _bleService?.sendToPeer(connection, bytes) ?? false,
      PeerTransport.lan || PeerTransport.wan => await _sendIp(connection, bytes),
    };
  }

  /// Our ANNOUNCE — the irreducible identity record (spec §ANNOUNCE and
  /// Liveness): key + version + trailing signature.
  GrassrootsPacket _announcePacket() => GrassrootsPacket(
        type: PacketType.announce,
        payload: _protocolHandler.createAnnouncePayload(),
      );

  /// Tear down links silent for two announce intervals, and forget unprotected
  /// peers silent on every carrier.
  ///
  /// BLE staleness uses [PeerState.lastBleSeen]. Each IP session's liveness
  /// is tracked independently, the LAN session's via [PeerState.lastLanSeen]
  /// and the WAN session's via [PeerState.lastWanSeen], so a silent session
  /// is torn down alone while the peer's other sessions stand (spec §ANNOUNCE
  /// and Liveness: "stale on that underlay, independently per underlay").
  /// [PeerState.lastSeen], the latest of all, only decides when an
  /// unprotected peer's entry is forgotten.
  void _removeStalePeers({Duration? staleThreshold, DateTime? now}) {
    staleThreshold ??= config.announceInterval * 2; // Give 2x grace period

    // Tear down quiet IP sessions, over UDP or WebRTC, that have missed 2
    // announce cycles, each IP session by its own clock.
    if (_udpService != null || _webRtc != null) {
      for (final session in ipSessions) {
        final stale = computeStaleIpPeerPubkeys(
          peers: _peersState.peersList,
          underlay: session.underlay,
          connectedPubkeys: {
            for (final peer in _peersState.peersList)
              if (_hasIpPath(session, peer.pubkeyHex)) peer.pubkeyHex,
          },
          pathOpenedAt: {
            for (final peer in _peersState.peersList)
              if (_udpService?.pathOpenedAt(
                      UdpTransportService.pathId(session, peer.pubkeyHex))
                  case final opened?)
                peer.pubkeyHex: opened,
          },
          staleThreshold: staleThreshold,
          now: now,
        );
        for (final pubkeyHex in stale) {
          final peer = _peersState.getPeerByPubkeyHex(pubkeyHex);
          if (peer == null) continue;

          debugPrint(
            '[udp-stale] No ${session.name.toUpperCase()} traffic from '
            '${peer.displayName} for ${staleThreshold.inSeconds}s; '
            'disconnecting stale session',
          );
          _pathScores.sessionSilent(pubkeyHex, session.underlay,
              interval: staleThreshold ~/ 2);
          // The session goes with its path, here and not on the path's
          // disconnect event, which finds no peer once the stale peers are
          // removed below: a session left standing would be announced into
          // for ever, and the sweep would re-dial no rendezvous server whose
          // session went stale (GNA ip.tex, "Address-change recovery").
          _noiseSessions.reset(session, peer.publicKey);
          _disconnectStaleIp(peer, session);
        }
      }
    }

    // Sweep stale BLE attachments. The BLE plugin can fail to surface a
    // disconnect when the path drifts through `failed`/`subscribed` instead
    // of cleanly dropping from `ready`. Without this safety net the peer's
    // `bleCentralDeviceId` / `blePeripheralDeviceId` stay set indefinitely
    // and `nearbyBlePeers` keeps showing them. Friends and strangers are
    // treated identically — both should fall off "Connected Peers" once
    // they've been silent over BLE for two announce cycles.
    final staleBlePeers = computeStaleBlePeerPubkeys(
      peers: _peersState.peersList,
      staleThreshold: staleThreshold,
      now: now,
    );
    for (final pubkeyHex in staleBlePeers) {
      final peer = _peersState.getPeerByPubkeyHex(pubkeyHex);
      if (peer == null) continue;
      debugPrint(
        '[ble-stale] No BLE traffic from ${peer.displayName} for '
        '${staleThreshold.inSeconds}s; synthesizing disconnect',
      );
      // Redux is a strict projection of transport facts — so when we
      // synthesize a disconnect, make it a fact: physically tear down any
      // plugin paths still attached to this peer. An ANNOUNCE-quiet link is
      // often still alive at the radio level; clearing only the Redux
      // attachment blinds the identity-keyed dial guards, and the recovery
      // dial then opens a doomed SECOND link to a device we are still
      // linked with (20s connecting-wedge on iOS, GATT-133 churn on
      // Android). Tearing the radio down first makes the recovery dial a
      // legitimate first link.
      _pathScores.sessionSilent(pubkeyHex, Underlay.pan,
          interval: staleThreshold ~/ 2);
      _disconnectStaleBle(peer);
    }

    // Dispatch action to remove stale peers via Redux
    store.dispatch(StaleDiscoveredBlePeersRemovedAction(staleThreshold));
    // Known peers are kept, so that their clocks and recorded addresses
    // survive a silence on every underlay and reconnection stays possible.
    store.dispatch(StalePeersRemovedAction(
      staleThreshold,
      protectedPubkeyHexes: store.state.knownPeers.knownPubkeyHexes,
    ));
  }

  /// Tear down a silent session of the IP [session], over UDP or WebRTC:
  /// the liveness sweep's teardown, also taken when a message's attempts are
  /// exhausted on it. The peer's session on the other IP underlay is
  /// untouched.
  void _disconnectStaleIp(PeerState peer, PeerTransport session) {
    store.dispatch(PeerIpDisconnectedAction(peer.publicKey, session.underlay));
    unawaited(_disconnectIpPath(
        UdpTransportService.pathId(session, peer.pubkeyHex)));
  }

  /// Tear down a silent BLE attachment: the liveness sweep's teardown, also
  /// taken when a message's attempts are exhausted on the BLE path.  The
  /// pair's PAN session ends with the legs ([endStaleBleAttachment]).
  void _disconnectStaleBle(PeerState peer) {
    // Redux is a strict projection of transport facts — so when we
    // synthesize a disconnect, make it a fact: physically tear down any
    // plugin paths still attached to this peer. An ANNOUNCE-quiet link is
    // often still alive at the radio level; clearing only the Redux
    // attachment blinds the identity-keyed dial guards, and the recovery
    // dial then opens a doomed SECOND link to a device we are still
    // linked with (20s connecting-wedge on iOS, GATT-133 churn on
    // Android). Tearing the radio down first makes the recovery dial a
    // legitimate first link.
    // The pair's PAN session ends with its legs ([endStaleBleAttachment]).
    for (final leg in endStaleBleAttachment(peer, _noiseSessions)) {
      unawaited(_bleService?.disconnectDevice(leg, forget: true));
    }
    // role: null clears both central and peripheral attachments.
    store.dispatch(PeerBleDisconnectedAction(peer.publicKey));
  }

}

/// The `pan` or `lan` sub-object of a [GrassrootsNetwork] (GNA §2.2, §3.1):
/// discovery and the trust level of one proximity underlay, with no underlay
/// parameter.
class _GrassrootsProximity implements ProximityApi {
  _GrassrootsProximity(this._layer, this.underlay);

  final GrassrootsNetwork _layer;

  @override
  final ProximityUnderlay underlay;

  @override
  List<Uint8List> getPeers() => _layer._peersOn(underlay);

  @override
  void Function(Uint8List pk)? onPeerDiscovered;

  @override
  void Function(Uint8List pk)? onPeerLost;

  @override
  Future<void> setTrustLevel(ColdCallTrustLevel level) =>
      _layer._setTrustLevel(underlay, level);
}

/// The `wan` sub-object of a [GrassrootsNetwork] (GNA §2.2, §4.3, §4.4).
class _GrassrootsWan implements WanApi {
  _GrassrootsWan(this._layer);

  final GrassrootsNetwork _layer;

  @override
  void Function(String? oldAddress, String? newAddress)?
      onConnectivityStatusChanged;

  /// The agent's current public `ip:port`, as a rendezvous server observed
  /// it, or null if not yet known (GNA §4.3).
  @override
  String? getPublicAddress() => _layer.store.state.transports.publicAddress;

  /// The fingerprint of the attached local network (GNA §4.4).  The same
  /// interface enumeration also yields the agent's own local address
  /// prefixes, held in `store.state.localNetwork`; they stay inside the
  /// layer, deciding whether an inbound source address is LAN contact (GNA
  /// §2.7), and GLP is given the fingerprint, never the addresses.
  @override
  String? networkIdentity() => _layer.store.state.localNetwork.networkId;

  @override
  void Function(String? oldId, String? newId)? onNetworkChanged;

  @override
  void putPeerAddress(Uint8List pk, String address) =>
      _layer._putPeerAddress(pk, address);

  @override
  ObservedAddress? observedPeerAddress(Uint8List pk) =>
      _layer._observedPeerAddress(pk);

  @override
  void Function(Uint8List pk, String address, PeerAddressStatus status)?
      onPeerAddress;

  @override
  void punchUdp(String address) => _layer._punchUdp(address);

  @override
  void putRendezvousServer(Uint8List pk, String address) =>
      _layer._putRendezvousServer(pk, address);

  @override
  void removeRendezvousServer(Uint8List pk) =>
      _layer._removeRendezvousServer(pk);

  @override
  Future<String> webRtcCard(Uint8List pk) => _layer._webRtcCard(pk);

  @override
  Future<void> punchWebRtc(Uint8List pk, String card) =>
      _layer._punchWebRtc(pk, card);
}

/// Diff each peer's set of reachable underlays against the previous tick and
/// fire the per-underlay reachability callbacks for every underlay that came
/// up or went down. Pure-ish: the only side effects are calling [onConnected]
/// / [onDisconnected] and mutating [lastKnownUnderlays] in place.
///
/// Semantics (per underlay, independently — the PAN and IP sessions never
/// interfere):
///   - an underlay reachable now but not last tick: fire [onConnected] with
///     the peer's public key and that underlay. (Discovery — onPeerDiscovered
///     — is surfaced separately at ANNOUNCE receipt, because a peer's identity
///     is known before its Noise session authenticates.)
///   - an underlay reachable last tick but not now: fire [onDisconnected] with
///     the public key and that underlay. A peer that loses one of two live
///     underlays fires a disconnect for the lost one while staying reachable
///     over the other.
///   - a peer removed from [peersState.peersList] entirely (e.g.
///     PeerRemovedAction): fire [onDisconnected] for each underlay it still
///     held.
///   - no underlay changed: no fire.
@visibleForTesting
void processReachabilityTransitions({
  required PeersState peersState,
  required Map<String, Set<Underlay>> lastKnownUnderlays,
  required void Function(
    Uint8List pk,
    Underlay underlay,
    Application? application,
  )? onConnected,
  required void Function(Uint8List pk, Underlay underlay)? onDisconnected,
}) {
  final seenPubkeys = <String>{};

  for (final peer in peersState.peersList) {
    final pk = peer.pubkeyHex;
    seenPubkeys.add(pk);
    final previous = lastKnownUnderlays[pk] ?? const <Underlay>{};
    final current = peer.reachableUnderlays;
    if (setEquals(previous, current)) continue;

    for (final u in current.difference(previous)) {
      onConnected?.call(
        peer.publicKey,
        u,
        peer.attestationFor(u)?.application,
      );
    }
    for (final u in previous.difference(current)) {
      onDisconnected?.call(peer.publicKey, u);
    }

    // Retain only non-empty sets so an unreachable peer holds no entry and the
    // removed-while-reachable sweep below stays simple.
    if (current.isEmpty) {
      lastKnownUnderlays.remove(pk);
    } else {
      lastKnownUnderlays[pk] = current;
    }
  }

  // Removed-while-reachable: the peer's entry vanished entirely, so surface a
  // disconnect on each underlay it still held.
  final missing = lastKnownUnderlays.keys
      .where((pk) => !seenPubkeys.contains(pk))
      .toList(growable: false);
  for (final pk in missing) {
    final underlays = lastKnownUnderlays.remove(pk)!;
    final cb = onDisconnected;
    if (cb == null) continue;
    final pubkey = Uint8List.fromList([
      for (var i = 0; i < pk.length; i += 2)
        int.parse(pk.substring(i, i + 2), radix: 16)
    ]);
    for (final u in underlays) {
      cb(pubkey, u);
    }
  }
}

/// Whether [peer]'s presence or session on the proximity underlay
/// [underlay] is observed: a session on it, or, on the PAN, a BLE path to
/// the peer, the link its advertisement was answered on; on the LAN the
/// layer observes no presence apart from the session, an mDNS instance
/// carrying no removal it reports.
@visibleForTesting
bool observedOn(PeerState peer, ProximityUnderlay underlay) =>
    switch (underlay) {
      ProximityUnderlay.pan =>
        peer.reachableUnderlays.contains(Underlay.pan) || peer.hasBleConnection,
      ProximityUnderlay.lan => peer.reachableUnderlays.contains(Underlay.lan),
    };

/// Fire `onPeerLost(pk)` on each proximity underlay for every agent reported
/// discovered there that is no longer discovered on it: "Callback when an
/// agent reported discovered on this underlay is no longer discovered on it:
/// its presence is no longer observed and it holds no session on the
/// underlay" (GNA cfbfeac §3.1).  An agent is lost where an earlier tick
/// observed its presence or session on the underlay ([observedOn]) and this
/// one observes neither, or where its entry left the store; a discovered
/// agent whose presence was never observed beyond the ANNOUNCE that
/// discovered it is lost only when its entry leaves the store.  A lost agent
/// leaves [discoveredOn], so it is discovered again on its return.  The only
/// side effects are calling [onLost] and mutating the two maps in place.
@visibleForTesting
void processProximityLoss({
  required PeersState peersState,
  required Map<ProximityUnderlay, Set<String>> discoveredOn,
  required Map<ProximityUnderlay, Set<String>> presentOn,
  required void Function(Uint8List pk, ProximityUnderlay underlay)? onLost,
}) {
  for (final underlay in ProximityUnderlay.values) {
    final discovered = discoveredOn[underlay]!;
    final present = presentOn[underlay]!;
    for (final hex in discovered.toList()) {
      final peer = peersState.peers[hex];
      if (peer != null && observedOn(peer, underlay)) {
        present.add(hex);
        continue;
      }
      if (peer != null && !present.contains(hex)) continue; // never observed
      discovered.remove(hex);
      present.remove(hex);
      final pk = peer?.publicKey ??
          Uint8List.fromList([
            for (var i = 0; i < hex.length; i += 2)
              int.parse(hex.substring(i, i + 2), radix: 16)
          ]);
      onLost?.call(pk, underlay);
    }
  }
}

/// A LAN IK handshake this side initiated: the addresses its transmissions
/// reached, and those of them that answered while it ran.
class _LanRound {
  final Set<String> reached = {};
  final Set<String> answered = {};
}
