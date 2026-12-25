import 'dart:async';
import 'dart:io' show InternetAddressType, RawDatagramSocket;
import 'dart:typed_data';

import 'package:redux/redux.dart';
import 'package:sodium/sodium_sumo.dart';
import 'package:uuid/uuid.dart';

import '../models/identity.dart';
import '../models/packet.dart';
import '../models/peer.dart';
import '../models/rendezvous_server.dart';
import '../models/underlay.dart';
import '../models/underlay_api.dart';
import '../platform/compat.dart';
import '../protocol/fragment_handler.dart';
import '../protocol/message_transport.dart';
import '../protocol/other_family_announce.dart';
import '../protocol/outbound_queue_store.dart';
import '../protocol/protocol_handler.dart';
import '../routing/message_router.dart';
import '../session/application.dart';
import '../session/noise_session_manager.dart';
import '../session/platform_attestation.dart';
import '../signaling/signaling_codec.dart';
import '../store/store.dart';
import '../transport/address_utils.dart';
import '../transport/hole_punch_service.dart';
import '../transport/ip_address.dart';
import '../transport/ip_address_io.dart';
import '../transport/local_network.dart';
import '../transport/peer_address.dart';
import '../transport/udp_transport_service.dart';
import '../transport/webrtc_carrier.dart';
import '../transport/webrtc_engine.dart';
import '../transport/websocket_client_carrier.dart';
import '../transport/websocket_server_carrier.dart';
import 'known_peers_persistence.dart';

/// A server's listen port and static public `ip:port`, one optional pair (GNA
/// §Instantiation, "Server address: listen port and static public ip:port, or
/// none --- A rendezvous server's; none on a smartphone, which learns its
/// public address from a rendezvous server").  Only the headless profile takes
/// it (GNA, 2026-10-11, Q4).
@immutable
class ServerAddress {
  /// The UDP port the server binds: the port of its published address.
  final int listenPort;

  /// The server's static public `ip:port`, canonical; what the layer's
  /// `wan.getPublicAddress()` returns.
  final String publicAddress;

  const ServerAddress._(this.listenPort, this.publicAddress);

  /// Throws [ArgumentError] on a port outside 0..65535 or an unparseable
  /// address.
  factory ServerAddress({
    required int listenPort,
    required String publicAddress,
  }) {
    if (listenPort < 0 || listenPort > 65535) {
      throw ArgumentError.value(listenPort, 'listenPort', 'not a UDP port');
    }
    final parsed = parseAddressString(publicAddress);
    if (parsed == null) {
      throw ArgumentError.value(
          publicAddress, 'publicAddress', 'not a valid ip:port');
    }
    return ServerAddress._(listenPort, parsed.toAddressString());
  }
}

/// What carries an agent's WAN sessions (WebRTC transport design, Section 3).
enum WanCarrier {
  /// UDP datagrams, hole punching included: a phone's or a server's.
  udp,

  /// A WebSocket to each declared rendezvous server, and nothing else: a
  /// browser's, which cannot send UDP.  The session with a server is held over
  /// a WebSocket to the URL its declared address gives ([rendezvousUrl]); no
  /// UDP socket is bound, and no peer is dialed by address.
  websocket,
}

/// The URL of a rendezvous server's WebSocket endpoint, derived from its
/// declared `ip:port` (WebRTC transport design, Section 3: "the host and the
/// path being fixed by the protocol"): `wss://<ip>/rv`, the port being TCP
/// 443 behind the server's reverse proxy, an IPv6 address bracketed.  Throws
/// [ArgumentError] on an unparseable address.
Uri defaultRendezvousUrl(String address) {
  final parsed = parseAddressString(address);
  if (parsed == null) {
    throw ArgumentError.value(address, 'address', 'not a valid ip:port');
  }
  return Uri(scheme: 'wss', host: parsed.ip.address, path: '/rv');
}

/// Pure-Dart, IP-only server profile of the Grassroots networking layer
/// (spec `GLP_Networking_API`; GPW cross-project request, Answer 2).
///
/// A headless embedding of the same session, framing, and router internals
/// the Flutter package runs — no reimplementation and no fork — exposing the
/// spec's API for the WAN underlay (GNA, 2026-10-11, Task C): construction
/// with identity, [getIdentity]; [putKnownPeer] / [removeKnownPeer];
/// [onPeerConnected] / [onPeerDisconnected], [isPeerReachable],
/// [peerUnderlays]; [send], [onMessageReceived]; [sign], [verify]; and on the
/// [wan] sub-object (GNA §2.2) `onConnectivityStatusChanged`,
/// `getPublicAddress`, `networkIdentity`, `onNetworkChanged`,
/// `putPeerAddress`, `observedPeerAddress`, `punchUdp`,
/// `putRendezvousServer`, `removeRendezvousServer`, `webRtcCard` and
/// `punchWebRtc`, the [pan] and [lan] sub-objects being null. It realizes
/// the WAN underlay alone (spec §Networking API: "a server-side agent ...
/// realizes the WAN underlay alone, headless, with proximity discovery
/// absent"), so every callback reports [Underlay.wan], but for a session on a
/// LAN WebRTC path (below): no BLE, no mDNS, no connectivity plugin.
///
/// Its WAN sessions are carried over UDP, or, with the [wanCarrier]
/// [WanCarrier.websocket], over a WebSocket to each declared rendezvous server
/// (WebRTC transport design, Section 3: a browser cannot send UDP); a
/// rendezvous server given a [webSocketPort] accepts those WebSockets beside
/// its UDP port.  Inside either, the same packets: the Noise IK handshake to
/// the server's key, then the session.
///
/// Given a [webRtcEngine], it also holds a session with a known peer over a
/// WebRTC data channel, made from cards GLP swaps (GNA §4.3,
/// `wan.webRtcCard(pk)` and `wan.punchWebRtc(pk, card)`), beside its UDP or
/// WebSocket sessions; only where GLP calls them, the layer never choosing
/// WebRTC itself.  Inside the channel, the same packets again, the side whose
/// key (hex) is the smaller starting the Noise IK handshake.  The session is
/// the WAN's, unless [webRtcIsLan] takes the connection's selected pair for
/// the LAN's: the profile then holds its one session with the peer on the
/// LAN path and reports it on [Underlay.lan] (GNA, Implementation Notes, the
/// browser profile).
///
/// GNA sections are numbered as on GNA's branch `webrtc-browsers` (e8b6671),
/// where §4.2 is "WAN in a Browser", §4.3 "Connectivity and Address" and
/// §4.4 "Local Network Identity", as in `underlay_api.dart`.
///
/// Instantiation (GNA §2.2): the key pair, the attestation, a server's listen
/// port and static public address as one optional pair ([ServerAddress]), and
/// whether the agent is a rendezvous server ([rendezvousServer]).  It runs
/// [Underlay.wan] alone, so it takes no underlays; it has no location service,
/// so it takes none (GNA, 2026-10-11, Q3).  It is given no rendezvous server:
/// GLP declares and removes them while the layer runs, on the [wan]
/// sub-object (GNA §4.3), and the layer holds a session with each declared
/// server, dialing it when it is declared, at [start], and again on the
/// heartbeat tick while none stands.
///
/// This profile has no proximity underlay and therefore no trust level (GNA
/// §2.7 — a level is held per `ProximityUnderlay`, and this profile has none).
/// Every connection is over the WAN, so every handshake is Noise IK, the
/// initiator expecting the responder's key (GNA §2.6): a dial runs IK with the
/// dialed key, and no ANNOUNCE precedes it; ANNOUNCE is sent inside the
/// session, as the heartbeat (GNA §2.5).  The responder answers an IK first
/// message only from a key in the known-peer set, except on a rendezvous
/// server, which answers any key, and answers no XX first message (GNA §2.6,
/// §2.7); a clear ANNOUNCE, which only an Open first contact on a proximity
/// underlay sends, is ignored and its connection dropped.  [putKnownPeer]
/// registers a key, [removeKnownPeer] revokes it; a service that must accept a
/// caller registers its key first.
///
/// Known peers persist through [HeadlessKnownPeersStore] — file-backed
/// ([FileKnownPeersStore]) or in-memory ([MemoryKnownPeersStore]) — replacing
/// the Flutter package's SharedPreferences persistence.  The fair-delivery
/// queue persists through the [OutboundQueueStore] the layer is given, which
/// it cannot be constructed without, so that the queue survives the
/// termination of the application (GNA §2.11, Networking Assumptions: "the
/// queue survives the termination of the application"): each embedder names
/// its file ([FileOutboundQueueStore]); a test may give memory
/// ([MemoryOutboundQueueStore]), which lasts as long as the process.
class HeadlessGrassrootsNetwork {
  HeadlessGrassrootsNetwork({
    required GrassrootsIdentity identity,
    this.attestation = const NoPlatformAttestation(),
    this.serverAddress,
    this.rendezvousServer = false,
    required this.sodium,
    HeadlessKnownPeersStore? knownPeersStore,
    required OutboundQueueStore outboundQueueStore,
    this.wanCarrier = WanCarrier.udp,
    this.rendezvousUrl = defaultRendezvousUrl,
    this.webSocketPort,
    this.heartbeatInterval = defaultHeartbeatInterval,
    this.webRtcEngine,
    bool Function(WebRtcSelectedPair pair)? webRtcIsLan,
    this.bindUdpSocket = RawDatagramSocket.bind,
  }) : _identity = identity,
       _webRtcIsLan = webRtcIsLan ?? _neverLan,
       _knownPeersStore = knownPeersStore ?? MemoryKnownPeersStore() {
    _persistedQueue = PersistentOutboundQueue(
      store: outboundQueueStore,
      ownerHex: _hex(_identity.publicKey),
    );
    _restoreOutboundQueue();
    // GNA §2.2: a rendezvous server is one having a server address.
    if (rendezvousServer && serverAddress == null) {
      throw ArgumentError.value(rendezvousServer, 'rendezvousServer',
          'a rendezvous server has a server address, and none was given');
    }
    if (webSocketPort != null && !rendezvousServer) {
      throw ArgumentError.value(webSocketPort, 'webSocketPort',
          'a rendezvous server\'s only, and this agent is none');
    }
    if (wanCarrier == WanCarrier.websocket && serverAddress != null) {
      throw ArgumentError.value(wanCarrier, 'wanCarrier',
          'the WebSocket carrier is a client\'s only, and binds no UDP port '
          'for a server address');
    }
    store = Store<AppState>(appReducer, initialState: const AppState());
    _protocolHandler = ProtocolHandler(identity: _identity, sodium: sodium);
    _fragmentHandler = FragmentHandler();
    _noiseSessions = NoiseSessionManager(identity: _identity, sodium: sodium);
    _messageRouter = MessageRouter(
      store: store,
      protocolHandler: _protocolHandler,
      fragmentHandler: _fragmentHandler,
    );
    _setupRouterCallbacks();
    _restoreKnownPeers();
    _storeSubscription = store.onChange.listen((state) {
      if (!identical(state.knownPeers.known, _lastPersistedKnown)) {
        _lastPersistedKnown = state.knownPeers.known;
        _persistKnownPeers();
      }
    });
  }

  final GrassrootsIdentity _identity;
  final SodiumSumo sodium;

  /// The rendezvous servers GLP declared, by public key hex (GNA §4.3: "The
  /// rendezvous servers the layer connects to are those GLP has declared,
  /// each by its public key and its address, and GLP adds and removes them
  /// while the layer runs"), through [WanApi.putRendezvousServer] and
  /// [WanApi.removeRendezvousServer]; a rendezvous server declares none.
  final Map<String, RendezvousServer> _rendezvousServers = {};

  /// A server's listen port and static public address, or null: then an
  /// ephemeral port is bound and `wan.getPublicAddress()` answers null until a
  /// rendezvous server reflects an address.
  final ServerAddress? serverAddress;

  /// Whether this agent is a rendezvous server (GNA §2.2, "Rendezvous server,
  /// yes or no"): one having a [serverAddress], whose layer answers
  /// unsolicited WAN contact from any key (GNA §2.5, §2.7), since it cannot
  /// know its clients in advance (GNA §6).
  final bool rendezvousServer;

  /// This profile's platform attestation service. A headless server has none
  /// to offer (spec §Rendezvous Server: "Having no platform attestation to
  /// offer, a rendezvous server is reported unattested"), which is the
  /// default; the default still verifies what a peer offers.
  final PlatformAttestation attestation;

  /// What carries this agent's WAN sessions: UDP, or, on a browser, a
  /// WebSocket to each declared rendezvous server (WebRTC transport design,
  /// Section 3).  The WebSocket carrier is a client's only.
  final WanCarrier wanCarrier;

  /// The WebSocket URL of a rendezvous server declared at an `ip:port`, which
  /// the [WanCarrier.websocket] carrier dials; [defaultRendezvousUrl] unless a
  /// test points it elsewhere.
  final Uri Function(String address) rendezvousUrl;

  /// The TCP port a rendezvous server accepts browsers' WebSockets on, beside
  /// its UDP port, or null for none (WebRTC transport design, Section 3: TLS is
  /// terminated by the reverse proxy in front, so the carrier listens plain on
  /// loopback); 0 binds an ephemeral one.  A rendezvous server's only.
  final int? webSocketPort;

  /// The WebRTC implementation the [WebRtcCarrier] runs on, or null for
  /// none: then `wan.webRtcCard` and `wan.punchWebRtc` throw [StateError].
  final WebRtcEngine? webRtcEngine;

  /// Whether a WebRTC connection's selected pair makes its session the
  /// LAN's ([isLanWebRtcPair]); never, by default, this profile running the
  /// WAN only.
  final bool Function(WebRtcSelectedPair pair) _webRtcIsLan;

  /// What binds the layer's UDP sockets: the system, unless a test gives its
  /// own.
  final UdpSocketBinder bindUdpSocket;

  static bool _neverLan(WebRtcSelectedPair pair) => false;

  /// The peers (hex) whose session runs on a WebRTC connection the carrier
  /// keyed as the LAN's: the session is reported on [Underlay.lan] and sent
  /// on that path.  Every other peer's is the WAN's.
  final Set<String> _lanPeers = {};

  /// The underlay of the peer [hex]'s session: [Underlay.lan] on a LAN
  /// WebRTC path, [Underlay.wan] otherwise.
  Underlay _underlayOfHex(String hex) =>
      _lanPeers.contains(hex) ? Underlay.lan : Underlay.wan;

  Underlay _underlayOf(Uint8List pubkey) => _underlayOfHex(_hex(pubkey));

  late final Store<AppState> store;
  late final ProtocolHandler _protocolHandler;
  late final FragmentHandler _fragmentHandler;
  late final NoiseSessionManager _noiseSessions;
  late final MessageRouter _messageRouter;
  UdpTransportService? _udpService;

  /// A rendezvous server's carrier of browsers' sessions, beside UDP, while
  /// the layer runs with a [webSocketPort].
  WebSocketServerCarrier? _webSocketServer;

  /// The [WanCarrier.websocket] carrier of the sessions with the declared
  /// rendezvous servers, while the layer runs.
  WebSocketClientCarrier? _webSocketClient;

  /// The carrier of the sessions over WebRTC data channels, while the layer
  /// runs with a [webRtcEngine]; beside the UDP or WebSocket client carrier.
  WebRtcCarrier? _webRtc;

  /// Whether the layer runs: between [start] and [stop], one carrier of WAN
  /// sessions stands, UDP or the WebSocket client's.
  bool get _started => _udpService != null || _webSocketClient != null;

  /// The IP carrier of the shared message transport (spec §Message
  /// Transport): fragments sized to a datagram, per-fragment ACK,
  /// retransmit with backoff under a bounded per-peer window.
  late final MessageTransportSender _wanMessageSender = MessageTransportSender(
    maxChunk: FragmentHandler.ipMaxChunk,
    sendPacket: (peerHex, packet) async {
      final bytes = await _sessionPacketBytes(packet, _bytes(peerHex));
      if (bytes == null) return false;
      return await _sendRaw(_pathOfHex(peerHex), bytes);
    },
    // A message's attempts ran out on the session: tear that session down, as
    // the silence sweep does, so reachability is reported. The message stays
    // in the queue. A signal from a session already gone concerns nothing that
    // stands, and is dropped.
    onAttemptsExhausted: (peerHex) {
      final pubkey = _bytes(peerHex);
      if (!_noiseSessions.hasSession(PeerTransport.wan, pubkey)) return;
      _tearDownSession(pubkey);
    },
  );
  StreamSubscription<AppState>? _storeSubscription;
  StreamSubscription<dynamic>? _connectionSub;
  Timer? _heartbeatTimer;

  /// The heartbeat (spec §ANNOUNCE and Liveness, Heartbeat): "ANNOUNCE is
  /// exchanged upon connection establishment and then repeats periodically
  /// (every 10 s in the implementation) on every live connection of every
  /// underlay."  The same tick drives the sweep and the queue's replay.
  static const Duration defaultHeartbeatInterval = Duration(seconds: 10);

  /// This layer's heartbeat interval, [defaultHeartbeatInterval] unless a
  /// test sets it long, so that the silence sweep cannot be what reports a
  /// close.
  final Duration heartbeatInterval;

  /// When authenticated traffic was last heard from each peer with a
  /// session, by pubkey hex: a verified ANNOUNCE or a packet its session
  /// decrypted (spec §ANNOUNCE and Liveness: "The staleness clock counts any
  /// authenticated traffic").
  final Map<String, DateTime> _lastHeard = {};

  final HeadlessKnownPeersStore _knownPeersStore;
  Map<String, String?>? _lastPersistedKnown;

  /// The known peers a session has authenticated with over WebRTC, by pubkey
  /// hex, kept with the known set ([KnownPeerRecord.webRtc]): the peers a
  /// browser rings once its path to them is lost (GNA Section 4.2,
  /// "Re-signalling a browser's path"; Implementation Notes, "The
  /// re-signal"; decision 51).
  final Set<String> _webRtcPeers = {};

  /// The pieces of the cards the re-signal brings, put together by sender.
  final WebRtcCardPieces _cardPieces = WebRtcCardPieces();

  /// The card this side made to answer a ring, by the ringer's pubkey hex,
  /// sent again, not made afresh, while it waits for the ringer's: a ring
  /// repeated before the answer arrived does not replace the card the answer
  /// carries.
  final Map<String, String> _ringAnswers = {};

  /// The heartbeat ticks so far; the re-signal takes the servers in turn by
  /// it.
  int _ticks = 0;

  /// Each step of the re-signal this layer takes, with the key it concerns:
  /// `ring-sent`, `ring-answered`, `card-completed`, `card-started`,
  /// `absent`, `refused`; and on a server, `ring-relayed` and `card-relayed`
  /// with the key of the client passed to, and `absent` and `refused` with
  /// the key of the client answered.  For tests.
  @visibleForTesting
  void Function(String event, Uint8List key)? debugOnResignal;

  /// Called at the end of each heartbeat tick.  For tests.
  @visibleForTesting
  void Function()? debugOnHeartbeat;

  /// Whether this layer rings its lost WebRTC peers: the profile whose WAN
  /// rides WebSockets to its servers, the browser profile (Implementation
  /// Notes, "The re-signal").  A layer over UDP, a phone's, never rings.
  bool get _rings => wanCarrier == WanCarrier.websocket;

  static const _uuid = Uuid();

  /// Peers with a live authenticated (Noise) IP session, by pubkey hex —
  /// drives [onPeerConnected]/[onPeerDisconnected] transitions.
  final Set<String> _reachablePeers = {};

  /// Sender-side fair-delivery queue: our own outbound messages awaiting a
  /// path to their recipient (spec §Networking Assumptions). Never holds
  /// another peer's traffic.
  final Map<String, List<({String messageId, Uint8List payload})>>
      _outboundQueue = {};

  /// Every message [send] accepted and its recipient has not yet
  /// acknowledged — those in [_outboundQueue] and those the message
  /// transport is carrying — saved before [send] returns and dropped once
  /// acknowledged, so that the queue survives the termination of the
  /// application (GNA §2.11).
  late final PersistentOutboundQueue _persistedQueue;

  /// Read the persisted queue back into [_outboundQueue], where the
  /// heartbeat replays it (GNA §2.5, Heartbeat).  [send] and [start] wait
  /// for it.
  void _restoreOutboundQueue() {
    unawaited(_persistedQueue.restored.then((entries) {
      for (final entry in entries) {
        _outboundQueue
            .putIfAbsent(entry.recipientHex, () => [])
            .add((messageId: entry.messageId, payload: entry.payload));
      }
      if (entries.isNotEmpty) {
        debugPrint('[headless] Restored ${entries.length} queued '
            'message(s)');
      }
      _queueRead = true;
      _redeliverKept();
    }, onError: (Object e) {
      debugPrint('[headless] Could not read the persisted queue: $e');
    }));
  }

  // ===== Spec API surface =====

  /// Callback for incoming payloads (spec §Point-to-Point Communication,
  /// `onMessageReceived(sender, payload, messageId, senderMessageId,
  /// underlay)`): the sender's public key, the byte payload, a layer-assigned
  /// `messageId`, which [acknowledge] takes, the `senderMessageId` the
  /// sender's [send] returned for the message, and the underlay over which
  /// the message was delivered — [Underlay.wan] in this profile, or
  /// [Underlay.lan] for a session on a LAN WebRTC path.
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
    debugPrint('[headless] Delivering ${kept.length} unacknowledged '
        'message(s) again');
    Timer.run(() {
      for (final entry in kept) {
        _onMessageReceived?.call(_bytes(entry.senderHex), entry.payload,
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

  /// Fired when a peer becomes reachable (its session authenticated and its
  /// attestation exchange completed). Receives the peer's public key, the
  /// underlay over which it connected — [Underlay.wan] in this profile, or
  /// [Underlay.lan] for a session on a LAN WebRTC path — and,
  /// for an attested identity, the attested application: its developer, its
  /// name and its version number; null for an unattested identity (GNA §2.3,
  /// `onPeerConnected(pk, underlay, application?)`).
  void Function(
    Uint8List pk,
    Underlay underlay,
    Application? application,
  )? onPeerConnected;

  /// Fired when a peer is no longer reachable over an underlay —
  /// [Underlay.wan] in this profile, or [Underlay.lan] for a session on a
  /// LAN WebRTC path (spec §Connection and Reachability,
  /// `onPeerDisconnected(pk, underlay)`).
  void Function(Uint8List pk, Underlay underlay)? onPeerDisconnected;

  /// The `pan` sub-object (GNA §2.2): null, this profile running no PAN
  /// ("a server-side agent ... realizes the WAN underlay alone, headless,
  /// with proximity discovery absent", GNA §2).
  ProximityApi? get pan => null;

  /// The `lan` sub-object (GNA §2.2): null, this profile running no LAN.
  ProximityApi? get lan => null;

  /// The `wan` sub-object (GNA §2.2): the public address, peer addresses,
  /// hole punching and the local network identity (GNA §4.3, §4.4), this
  /// profile's one underlay.
  late final WanApi wan = _HeadlessWan(this);

  /// The agent's current public `ip:port`: the static address of its
  /// [serverAddress], or else the address a declared rendezvous server last
  /// reflected (spec §Connectivity and Address: "an agent learns it from a
  /// rendezvous server, which observes the source address of the agent's
  /// packets"), or null when there is neither; behind
  /// [WanApi.getPublicAddress].
  String? _publicAddress() =>
      serverAddress?.publicAddress ?? _reflectedAddress?.toAddressString();

  /// The address a declared rendezvous server last reflected of each IP
  /// family, or null while none has reflected one.
  PeerAddress? _reflectedAddress;

  /// The agent's own public key (spec §Identity, `getIdentity() → PubKey`).
  Uint8List getIdentity() => _identity.publicKey;

  /// The underlays [pubkey] is reachable over (spec §Connection and
  /// Reachability, `peerUnderlays(pk)`): the underlay of its one session,
  /// [Underlay.wan], or [Underlay.lan] on a LAN WebRTC path, while the
  /// session stands attested; empty otherwise.
  List<Underlay> peerUnderlays(Uint8List pubkey) =>
      isPeerReachable(pubkey) ? [_underlayOf(pubkey)] : const [];

  /// What the layer observes of the connected peer — the public `ip:port` of
  /// its live session, and on a rendezvous server the one it was last heard at
  /// of the other family beside it ([_otherFamily]), [ObservedAddress.webrtc]
  /// for a browser's session on the server's WebSocket, or null when it is not
  /// connected (spec §Connectivity and Address, `observedPeerAddress(pk)`);
  /// behind [WanApi.observedPeerAddress].
  ///
  /// A session over a WebSocket has no address the layer observes: the
  /// browser's connection reaches this process through the reverse proxy.
  ObservedAddress? _observedPeerAddress(Uint8List pubkey) {
    if (!isPeerReachable(pubkey)) return null;
    if (_webSocketServer?.hasPath(_path(pubkey)) ?? false) {
      return ObservedAddress.webrtc;
    }
    final path = _udpPathAddress(pubkey);
    if (path == null) return null;
    final other = _otherFamily[_hex(pubkey)];
    final observed = other != null &&
            other.address.ip.type != path.ip.type &&
            _isCurrentSession(pubkey, other.session)
        ? PeerAddress.of(path).withAddress(other.address)
        : PeerAddress.of(path);
    return ObservedAddress.ip(observed.toAddressString());
  }

  /// The address the UDP path of [pubkey]'s session stands at, or null where
  /// it has none.
  AddressInfo? _udpPathAddress(Uint8List pubkey) {
    final udp = _udpService;
    final peerId = udp?.pathIdFor(PeerTransport.wan, _hex(pubkey));
    if (udp == null || peerId == null) return null;
    final remote = udp.getRemoteAddress(peerId);
    return remote == null
        ? null
        : parseAddressString(observedAddressString(remote.ip, remote.port));
  }

  /// Record the address at which the layer observes a known peer's
  /// authenticated session as that peer's recorded WAN address (spec
  /// `docs/GLP_Networking_API/sections/ip.tex` §Connectivity and Address: "the
  /// latest, whether GLP supplied it or the layer observed it, replaces the
  /// earlier"). Recorded through the path [_putPeerAddress] uses, so it is
  /// persisted the same way. Only a key already in the known set is recorded
  /// (never created here). This profile runs no LAN, so every IP session is WAN.
  /// The address replaces the recorded one of its own family: a session over
  /// one says nothing of where the peer is in the other.
  void _recordObservedWanAddress(Uint8List pubkey) {
    final pubkeyHex = _hex(pubkey);
    final known = store.state.knownPeers.known;
    if (!known.containsKey(pubkeyHex)) return;
    if (_observedPeerAddress(pubkey) is! ObservedIp) return;
    final observed = _udpPathAddress(pubkey);
    if (observed == null) return;
    final recorded = PeerAddress.tryParse(known[pubkeyHex] ?? '');
    final address =
        (recorded?.withAddress(observed) ?? PeerAddress.of(observed))
            .toAddressString();
    if (known[pubkeyHex] == address) return;
    store.dispatch(AssociateUdpAddressAction(
      publicKey: pubkey,
      address: address,
    ));
    store.dispatch(KnownPeerAddressUpdatedAction(
      pubkeyHex: pubkeyHex,
      udpAddress: address,
    ));
  }

  /// Detached Ed25519 signature over [message] under the agent's key (spec
  /// §The Seam, Signatures, `sign(bytes)`).
  Uint8List sign(Uint8List message) => _protocolHandler.signBytes(message);

  /// Whether [signature] is [signer]'s Ed25519 signature over [message]
  /// (spec, `verify(pk, bytes, signature)`); false on malformed input.
  bool verify(Uint8List signer, Uint8List message, Uint8List signature) =>
      _protocolHandler.verifyBytes(
        signature: signature,
        message: message,
        publicKey: signer,
      );

  /// Hole-punch services, one per IP family the UDP socket is bound to.
  final Map<InternetAddressType, HolePunchService> _holePunchServices = {};

  /// Send a short burst of UDP datagrams toward [address], opening the NAT
  /// mapping, and return at once (spec §Connectivity and Address,
  /// `punchUdp(address)`, behind `punch_udp/1`); toward an address of each
  /// family, a burst to each. Throws [ArgumentError] on an unparseable
  /// address; toward a family this layer has no socket for it is a no-op.
  /// Behind [WanApi.punchUdp].
  void _punchUdp(String address) {
    final parsed = PeerAddress.tryParse(address);
    if (parsed == null) {
      throw ArgumentError.value(address, 'address', 'not a valid ip:port');
    }
    for (final one in parsed.addresses) {
      final service = _holePunchServices[one.ip.type.toInternetAddressType()];
      if (service == null) {
        debugPrint('[headless][punch-udp] No socket for ${one.ip.type.name}; '
            'ignoring punch toward ${one.toAddressString()}');
        continue;
      }
      unawaited(service.punch(one.ip, one.port));
    }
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
  /// reported here, as [_disconnect] reports one.  Throws [StateError] with
  /// no [webRtcEngine], when the layer does not run, or for a key not in the
  /// known-peer set, then or once the card is made, the connection then
  /// closed.  Behind [WanApi.webRtcCard].
  Future<String> _webRtcCard(Uint8List pubkey) async {
    final webRtc = _webRtcCarrier();
    if (!_isKnown(pubkey)) {
      throw StateError('${_hex(pubkey)} is not a known peer');
    }
    final hex = _hex(pubkey);
    final path = _path(pubkey);
    final replaced = webRtc.hasPath(path);
    final making = webRtc.makeCard(hex);
    if (replaced) _onWanPathClosed(path);
    final card = await making;
    // Removed while the card was made: its removal found no connection to
    // close.
    if (!_isKnown(pubkey)) {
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
    if (!_isKnown(pubkey)) {
      throw StateError('${_hex(pubkey)} is not a known peer');
    }
    await webRtc.complete(_hex(pubkey), card);
  }

  /// A WebRTC connection opened, keyed by the peer's key and its underlay
  /// ([peerId], `lan/<hex>` or `wan/<hex>`): the side
  /// whose key (hex) is the smaller, the DTLS client, starts the Noise IK
  /// handshake in it, as a dial does, and the other waits for it.  A
  /// connection to a key no longer in the known-peer set is closed, and
  /// nothing is started in it.
  void _onWebRtcOpened(String peerId) {
    final identified = UdpTransportService.parsePathId(peerId);
    if (identified == null) return;
    final pubkey = _bytes(identified.pubkeyHex);
    if (!_isKnown(pubkey)) {
      unawaited(_webRtc?.close(peerId));
      return;
    }
    // The session that follows runs on this path, and is reported on its
    // underlay, the LAN's where the carrier keyed the path so.
    if (identified.session == PeerTransport.lan) {
      _lanPeers.add(identified.pubkeyHex);
    } else {
      _lanPeers.remove(identified.pubkeyHex);
    }
    if (_hex(_identity.publicKey).compareTo(identified.pubkeyHex) >= 0) return;
    unawaited(_ensureWanSession(pubkey));
  }

  /// A signaling payload arrived over a session.  From a declared rendezvous
  /// server: the address the server observes this agent at (spec
  /// §Connectivity and Address), and the re-signal of a browser's lost
  /// WebRTC path (GNA Section 4.2, "Re-signalling a browser's path";
  /// Implementation Notes, "The re-signal").  On a rendezvous server, from a
  /// client: a ring or a card of that re-signal, to pass on.  Anything else
  /// is dropped.
  void _onSignalingReceived(Uint8List senderPubkey, Uint8List payload) {
    final SignalingMessage message;
    try {
      message = const SignalingCodec().decode(payload);
    } catch (e) {
      debugPrint('[headless][signaling] Undecodable signaling: $e');
      return;
    }
    if (rendezvousServer && !_isRendezvousServer(senderPubkey)) {
      switch (message) {
        case WebRtcRingMessage():
        case WebRtcCardMessage():
          _relayResignal(senderPubkey, message as ResignalMessage);
        case AddrReflectMessage():
        case WebRtcAbsentMessage():
        case WebRtcRefusedMessage():
          debugPrint('[headless][signaling] $message from a client; dropped');
      }
      return;
    }
    switch (message) {
      case AddrReflectMessage():
        _onAddressReflected(senderPubkey, message);
      case ResignalMessage():
        if (!_isRendezvousServer(senderPubkey)) {
          debugPrint('[headless][resignal] $message from a sender that is no '
              'declared rendezvous server; dropped');
          return;
        }
        _onResignal(senderPubkey, message);
    }
  }

  // ===== The re-signal of a browser's lost WebRTC path =====
  //
  // GNA Section 4.2, "Re-signalling a browser's path", and Implementation
  // Notes, "The re-signal" (decision 51, Dan, 2026-12-18): a browser rings,
  // through one declared rendezvous server, each known peer it has held a
  // WebRTC session with and holds no WebRTC connection to; the server passes
  // the ring on only from a browser; the peer answers with its card, the
  // browser makes its own, completes the connection and sends its card, and
  // the peer completes it.  Between two phones nothing of it happens.

  /// Whether [pubkey]'s session with this server runs over the server's
  /// WebSocket: a browser's (GNA §4.3, "Observed address": `webrtc`).
  bool _isBrowserClient(Uint8List pubkey) =>
      _observedPeerAddress(pubkey) == ObservedAddress.webrtc;

  /// On a rendezvous server: pass a ring or a card piece from the client
  /// [from] to the party it names, or answer [from] absent or refused.
  void _relayResignal(Uint8List from, ResignalMessage message) {
    final to = message.key;
    final fromBrowser = _isBrowserClient(from);
    final refused = switch (message) {
      // A ring comes only from a browser, and between two browsers only from
      // the one with the smaller key.
      WebRtcRingMessage() => !fromBrowser ||
          (_isBrowserClient(to) && _hex(to).compareTo(_hex(from)) < 0),
      // A card passes only between two clients of which one is a browser.
      _ => !fromBrowser && !_isBrowserClient(to),
    };
    if (refused) {
      debugOnResignal?.call('refused', from);
      unawaited(_sendSignaling(from, WebRtcRefusedMessage(to)));
      return;
    }
    if (_sameBytes(to, from) || !isPeerReachable(to)) {
      debugOnResignal?.call('absent', from);
      unawaited(_sendSignaling(from, WebRtcAbsentMessage(to)));
      return;
    }
    switch (message) {
      case WebRtcRingMessage():
        debugOnResignal?.call('ring-relayed', to);
        unawaited(_sendSignaling(to, WebRtcRingMessage(from)));
      case WebRtcCardMessage():
        debugOnResignal?.call('card-relayed', to);
        unawaited(_sendSignaling(to, message.naming(from)));
      case WebRtcAbsentMessage():
      case WebRtcRefusedMessage():
        break;
    }
  }

  /// A re-signal message from the declared rendezvous server [server].
  void _onResignal(Uint8List server, ResignalMessage message) {
    switch (message) {
      case WebRtcRingMessage(:final key):
        unawaited(_answerRing(server, key));
      case WebRtcCardMessage(:final key):
        final card = _cardPieces.add(_hex(key), message);
        if (card != null) unawaited(_onResignalCard(server, key, card));
      case WebRtcAbsentMessage(:final key):
        debugPrint('[headless][resignal] ${_hex(key).substring(0, 8)} is not '
            'on the server; rung again at the next tick');
        debugOnResignal?.call('absent', key);
      case WebRtcRefusedMessage(:final key):
        debugPrint('[headless][resignal] the server refused to pass a ring or '
            'a card to ${_hex(key).substring(0, 8)}');
        debugOnResignal?.call('refused', key);
    }
  }

  /// [ringer] rang this layer through [server]: answer with this side's card
  /// toward it, made now, which replaces any connection to it, the ringer
  /// holding none; or, while the card made for an earlier ring of its waits,
  /// that card again.  A ring from a key that is not known is dropped.
  Future<void> _answerRing(Uint8List server, Uint8List ringer) async {
    final hex = _hex(ringer);
    final webRtc = _webRtc;
    if (webRtc == null || !_isKnown(ringer) || _isRendezvousServer(ringer)) {
      debugPrint('[headless][resignal] a ring from ${hex.substring(0, 8)}, '
          'not a known peer or no WebRTC here; dropped');
      return;
    }
    var card = _ringAnswers[hex];
    if (card == null || !webRtc.isPending(hex)) {
      _ringAnswers.remove(hex);
      try {
        card = await _webRtcCard(ringer);
      } on Object catch (e) {
        debugPrint('[headless][resignal] no card for ${hex.substring(0, 8)}: '
            '$e');
        return;
      }
      _ringAnswers[hex] = card;
    }
    debugOnResignal?.call('ring-answered', ringer);
    await _sendCard(server, ringer, card);
  }

  /// The whole [card] of [from] arrived through [server].  Where this side's
  /// card toward [from] waits, the card completes it.  Where none does, on
  /// the profile that rings and while no connection to [from] stands, this
  /// side makes its own card, completes the connection from [from]'s and
  /// sends its card back.  Otherwise the card is dropped.
  Future<void> _onResignalCard(
      Uint8List server, Uint8List from, String card) async {
    final hex = _hex(from);
    final webRtc = _webRtc;
    if (webRtc == null || !_isKnown(from)) return;
    try {
      if (webRtc.isPending(hex)) {
        _ringAnswers.remove(hex);
        await _punchWebRtc(from, card);
        debugOnResignal?.call('card-completed', from);
        return;
      }
      if (!_rings || webRtc.hasConnection(hex)) {
        debugPrint('[headless][resignal] a card from ${hex.substring(0, 8)} '
            'that nothing waits for; dropped');
        return;
      }
      final mine = await _webRtcCard(from);
      await _punchWebRtc(from, card);
      debugOnResignal?.call('card-started', from);
      await _sendCard(server, from, mine);
    } on Object catch (e) {
      debugPrint('[headless][resignal] the card from ${hex.substring(0, 8)} '
          'completes nothing: $e');
    }
  }

  /// Send [card] to [to] through [server], in pieces.
  Future<void> _sendCard(Uint8List server, Uint8List to, String card) async {
    for (final piece in WebRtcCardMessage.cut(to, card)) {
      await _sendSignaling(server, piece);
    }
  }

  /// At a heartbeat tick, on the profile that rings: ring each known peer
  /// this layer has held a WebRTC session with and holds no WebRTC
  /// connection to, through one declared rendezvous server with which a
  /// session stands, the servers taken in turn by the tick.  No backoff: a
  /// ring that found no peer is made again at the next tick.
  void _ringLostWebRtcPeers() {
    final webRtc = _webRtc;
    if (webRtc == null || _webRtcPeers.isEmpty) return;
    final servers = [
      for (final server in _rendezvousServers.values)
        if (_noiseSessions.hasSession(PeerTransport.wan, server.publicKey))
          server.publicKey,
    ]..sort((a, b) => _hex(a).compareTo(_hex(b)));
    if (servers.isEmpty) return;
    final server = servers[_ticks % servers.length];
    for (final hex in _webRtcPeers.toList()) {
      if (_rendezvousServers.containsKey(hex)) continue;
      if (webRtc.hasConnection(hex)) continue;
      final peer = _bytes(hex);
      debugOnResignal?.call('ring-sent', peer);
      unawaited(_sendSignaling(server, WebRtcRingMessage(peer)));
    }
  }

  /// Send [message] to [pubkey] inside this layer's session with it; false
  /// where no session stands.
  Future<bool> _sendSignaling(Uint8List pubkey, SignalingMessage message) async {
    if (!_hasPath(_hex(pubkey))) return false;
    final bytes = await _sessionPacketBytes(
      GrassrootsPacket(
          type: PacketType.signaling,
          payload: const SignalingCodec().encode(message)),
      pubkey,
    );
    if (bytes == null) return false;
    return _sendRaw(_path(pubkey), bytes);
  }

  /// A declared rendezvous server reflected the address it observes this
  /// agent at: on an agent with no server address of its own, that is its
  /// public address (spec §Connectivity and Address).  From any other sender
  /// it is dropped.
  void _onAddressReflected(Uint8List senderPubkey, AddrReflectMessage message) {
    if (!_isRendezvousServer(senderPubkey)) {
      debugPrint('[headless][reflect] an address reflected by a sender that '
          'is no declared rendezvous server; dropped');
      return;
    }
    if (serverAddress != null) return;
    final ip = IpAddress.tryParse(message.ip);
    if (ip == null) return;
    if (_udpPathAddress(senderPubkey)?.ip.type != ip.type) {
      // The answer to our announce from the other family.
      _otherFamilyRetries.stop(senderPubkey);
    }
    final reflected = AddressInfo(ip, message.port);
    final previous = _reflectedAddress;
    final address =
        previous?.withAddress(reflected) ?? PeerAddress.of(reflected);
    if (address == previous) return;
    _reflectedAddress = address;
    debugPrint('[headless][reflect] public address '
        '${previous?.toAddressString()} → ${address.toAddressString()}');
    wan.onConnectivityStatusChanged
        ?.call(previous?.toAddressString(), address.toAddressString());
  }

  /// The first announces to each server from the other family.
  late final OtherFamilyAnnounceRetries _otherFamilyRetries =
      OtherFamilyAnnounceRetries(_announceFromOtherFamily);

  /// Whether an announce from the other family is to be sent to [server]
  /// again before the heartbeat's, for tests.
  @visibleForTesting
  bool debugAnnouncesAgain(Uint8List server) =>
      _otherFamilyRetries.isPending(server);

  /// Send the rendezvous server [server], with which a session stands, its
  /// ANNOUNCE from this agent's socket of the other family than the
  /// session's path, at the first address of that family the server is
  /// declared at ([OtherFamilyAnnounce]).  False where there is none to
  /// send: no session over UDP, or no such address or socket.
  Future<bool> _announceFromOtherFamily(Uint8List server) async {
    final udp = _udpService;
    final path = _udpPathAddress(server);
    if (udp == null || path == null) return false;
    for (final text in _rendezvousServers[_hex(server)]?.addresses ??
        const <String>[]) {
      final address = parseAddressString(text)!;
      if (address.ip.type == path.ip.type || !udp.canDialAddress(address.ip)) {
        continue;
      }
      final announce = await _otherFamilyAnnounce(server);
      return announce != null && await udp.sendToAddress(address, announce);
    }
    return false;
  }

  /// An [OtherFamilyAnnounce] under the session with [pubkey], or null where
  /// none stands.
  Future<Uint8List?> _otherFamilyAnnounce(Uint8List pubkey) async =>
      (await OtherFamilyAnnounce.seal(_announcePacket(),
              sessions: _noiseSessions,
              transport: PeerTransport.wan,
              server: pubkey))
          ?.serialize();

  /// A fresh announce of the other family under the session with [pubkey],
  /// for a test to send from where it likes.
  @visibleForTesting
  Future<Uint8List> debugOtherFamilyAnnounce(Uint8List pubkey) async =>
      (await _otherFamilyAnnounce(pubkey))!;

  /// On a rendezvous server: where each client, by pubkey hex, was last heard
  /// at of the other family than its session's path, under which session (its
  /// handshake hash), and when.
  final Map<String, ({Uint8List session, AddressInfo address, DateTime at})>
      _otherFamily = {};

  /// Called with each announce of the other family that arrived, the address
  /// it came from, and whether that address was taken for its sender's.  For
  /// tests.
  @visibleForTesting
  void Function(String from, bool taken)? debugOnOtherFamilyAnnounce;

  /// An announce of the other family arrived from [from]: on a rendezvous
  /// server, one that a client's session opens records where the client is in
  /// that family, and is answered with the address, as the session itself was
  /// ([_completeAttestation]).
  Future<void> _onOtherFamilyAnnounce(AddressInfo from, Uint8List data) async {
    final address =
        parseAddressString(observedAddressString(from.ip, from.port))!;
    final client = await _clientAtOtherFamily(address, data);
    if (client != null) unawaited(_reflectAddressTo(client, address));
    debugOnOtherFamilyAnnounce?.call(address.toAddressString(), client != null);
  }

  /// The client whose session opens the announce [data], now recorded at
  /// [address] in that family; null where none does, or where the session's
  /// path is of the same family and itself says where the client is.
  ///
  /// It is no traffic of the session for the staleness clock: the path may be
  /// silent, and is then to be torn down, while the other family is heard.
  Future<Uint8List?> _clientAtOtherFamily(
      AddressInfo address, Uint8List data) async {
    if (!rendezvousServer) return null;
    final announce = OtherFamilyAnnounce.tryParse(data);
    if (announce == null) return null;
    final client = _noiseSessions.peerOfSession(
        PeerTransport.wan, announce.handshakeHash);
    if (client == null) return null;
    try {
      await _noiseSessions.decryptPacket(announce.sealed,
          transport: PeerTransport.wan, remotePubkey: client);
    } on Object catch (e) {
      debugPrint('[headless][reflect] an announce of the other family that '
          'its session does not open: $e');
      return null;
    }
    final path = _udpPathAddress(client);
    if (path == null ||
        path.ip.type == address.ip.type ||
        !_isCurrentSession(client, announce.handshakeHash)) {
      return null;
    }
    _otherFamily[_hex(client)] = (
      session: announce.handshakeHash,
      address: address,
      at: DateTime.now(),
    );
    return client;
  }

  /// Forget each client's address of the other family silent for two
  /// consecutive intervals, as a session is torn down
  /// ([_tearDownSilentSessions]), or whose session is gone.
  void _forgetSilentOtherFamilies() {
    final now = DateTime.now();
    _otherFamily.removeWhere((hex, heard) =>
        now.difference(heard.at) > heartbeatInterval * 2 ||
        !_isCurrentSession(_bytes(hex), heard.session));
  }

  /// Whether a session with a declared rendezvous server stands.
  bool _rendezvousSessionStands() {
    for (final server in _rendezvousServers.values) {
      if (_noiseSessions.hasSession(PeerTransport.wan, server.publicKey)) {
        return true;
      }
    }
    return false;
  }

  /// The address a reflection gave is lost with the last live session with a
  /// declared rendezvous server: this profile has no platform connectivity
  /// event, so the teardown of that session is the fact it observes. Called
  /// after a session ends, with [standing] whether a rendezvous session stood
  /// before it ended; while one stays live nothing is reported.
  void _onRendezvousSessionsEnded(bool standing) {
    if (!standing || _rendezvousSessionStands()) return;
    final previous = _reflectedAddress?.toAddressString();
    if (previous == null) return;
    _reflectedAddress = null;
    debugPrint('[headless][reflect] public address $previous lost with its '
        'last rendezvous session');
    wan.onConnectivityStatusChanged?.call(previous, null);
  }

  /// On a rendezvous server: reflect to [pubkey] an [address] it is observed
  /// at, so that an agent learns its public address from the server (spec
  /// §Rendezvous Server, "Address observation"; §Connectivity and Address).
  Future<void> _reflectAddressTo(Uint8List pubkey, AddressInfo address) =>
      _sendSignaling(pubkey,
          AddrReflectMessage(ip: address.ip.address, port: address.port));

  /// Send a signaling payload to a peer over this layer's session with it;
  /// for tests that stand a rendezvous server up on a headless layer.
  @visibleForTesting
  Future<bool> debugSendSignaling(Uint8List pubkey, Uint8List payload) async {
    if (!_hasPath(_hex(pubkey))) return false;
    final bytes = await _sessionPacketBytes(
      GrassrootsPacket(type: PacketType.signaling, payload: payload),
      pubkey,
    );
    if (bytes == null) return false;
    return _sendRaw(_path(pubkey), bytes);
  }

  /// Read the attached local network and, if it differs from the held one,
  /// record it and tell the runtime (spec §Local Network Identity). At
  /// [start] and on the heartbeat tick.  A change of the prefixes alone, the
  /// fingerprint the same, is recorded and not told, the callback being
  /// "when the fingerprint changes" (Dan, 2026-12-20: loopback and link-local
  /// prefixes are left out of the fingerprint; the Flutter profile's
  /// `_refreshLocalNetwork`).
  Future<void> _refreshLocalNetwork() async {
    final network = await readLocalNetwork();
    final previous = store.state.localNetwork.network;
    if (network == previous) return;
    store.dispatch(LocalNetworkChangedAction(network));
    if (network.networkId == previous.networkId) return;
    wan.onNetworkChanged?.call(previous.networkId, network.networkId);
  }

  /// The actually bound UDP port (after [start]); useful when no
  /// [serverAddress] was given and an ephemeral port was bound.
  int? get boundPort =>
      _udpService?.localPortForAddressType(InternetAddressType.IPv4) ??
      _udpService?.localPortForAddressType(InternetAddressType.IPv6);

  /// The UDP port bound in the family [type], or null, for a test: each
  /// family's socket has a port of its own where none was asked for.
  @visibleForTesting
  int? debugLocalPort(InternetAddressType type) =>
      _udpService?.localPortForAddressType(type);

  /// The actually bound WebSocket port of a rendezvous server given a
  /// [webSocketPort] (after [start]), or null.
  int? get webSocketBoundPort => _webSocketServer?.boundPort;

  /// Supply a peer's public key: the peer joins the known set, which Closed
  /// trust recognizes (spec §Known Peers).
  void putKnownPeer(Uint8List pubkey) {
    store.dispatch(KnownPeerPutAction(_hex(pubkey)));
    store.dispatch(PeerIdentityRegisteredAction(publicKey: pubkey));
  }

  /// Withdraw a peer's key from the known set; under Closed trust the layer
  /// stops accepting its contact. Revocation is immediate: the session is
  /// reset, the connection torn down, and reachability dropped now — not
  /// when the transport's disconnect event arrives.
  void removeKnownPeer(Uint8List pubkey) {
    _webRtcPeers.remove(_hex(pubkey));
    store.dispatch(KnownPeerRemovedAction(_hex(pubkey)));
    // Clear the peer's recorded address too (an empty address clears it), so
    // neither a send nor a re-supplied key dials it again.
    store.dispatch(AssociateUdpAddressAction(publicKey: pubkey, address: ''));
    _endSession(pubkey);
  }

  /// End the session with [pubkey] now, and its path: the session is reset,
  /// the message transport gives up the messages it carries to the peer,
  /// which return to the queue, the connection is torn down, a WebRTC
  /// connection to the peer not yet open ended too (a pending card, or one
  /// answered and still connecting), and reachability dropped now, not when
  /// the transport's disconnect event arrives.
  void _endSession(Uint8List pubkey) {
    final hex = _hex(pubkey);
    final standing = _rendezvousSessionStands();
    _handshakeRetransmits.remove(hex)?.cancel();
    _attestationDeadlines.remove(hex)?.timer.cancel();
    _attestedOn.remove(hex);
    _noiseSessions.reset(PeerTransport.wan, pubkey);
    _wanMessageSender.abandonPeer(hex);
    store.dispatch(PeerIpSessionChangedAction(
      pubkeyHex: hex,
      underlay: _underlayOfHex(hex),
      connected: false,
    ));
    unawaited(_disconnect(_pathOfHex(hex)));
    unawaited(_webRtc?.closePeer(hex));
    if (_reachablePeers.remove(hex)) {
      onPeerDisconnected?.call(pubkey, _underlayOfHex(hex));
    }
    _lanPeers.remove(hex);
    _onRendezvousSessionsEnded(standing);
  }

  /// Declare the rendezvous server holding [pubkey] at [address] (GNA §4.3,
  /// `putRendezvousServer(pk, address)`, behind `declare(rendezvous(P, A))`): add
  /// it to the servers the layer connects to, or, for a key declared before,
  /// replace its address.  A session standing with the server is kept; where
  /// none stands, a path toward the replaced address is dropped, so that the
  /// layer dials the address declared.  Throws [ArgumentError] on an
  /// unparseable address or a key that is not 32 bytes.  Behind
  /// [WanApi.putRendezvousServer].
  void _putRendezvousServer(Uint8List pubkey, String address) {
    final server = RendezvousServer(address, pubkey);
    final hex = server.pubkeyHex;
    final previous = _rendezvousServers[hex];
    _rendezvousServers[hex] = server;
    if (previous != null &&
        previous.address != server.address &&
        !_noiseSessions.hasSession(PeerTransport.wan, server.publicKey)) {
      _endSession(server.publicKey);
    }
    final inFlight = _connecting[hex];
    if (inFlight != null) {
      unawaited(inFlight.whenComplete(_holdRendezvousSessions));
    } else {
      _holdRendezvousSessions();
    }
  }

  /// Remove the rendezvous server holding [pubkey] from those the layer
  /// connects to, and end the layer's session with it (GNA §4.3,
  /// `removeRendezvousServer(pk)`, behind `remove(rendezvous(P))`); a key not
  /// declared does nothing.  The heartbeat dials it no more.  Behind
  /// [WanApi.removeRendezvousServer].
  void _removeRendezvousServer(Uint8List pubkey) {
    if (!_rendezvousServers.containsKey(_hex(pubkey))) return;
    // The session ends while the server is still declared, so that its
    // teardown counts as a rendezvous session's end (see _endSession).
    _endSession(pubkey);
    _rendezvousServers.remove(_hex(pubkey));
  }

  /// Inform the layer of a peer's current public `ip:port`, or one of each
  /// family (spec §Connectivity and Address). Supplying an address also
  /// supplies the key. Throws [ArgumentError] on an unparseable address.
  /// Behind [WanApi.putPeerAddress].
  void _putPeerAddress(Uint8List pubkey, String address) {
    final parsed = PeerAddress.tryParse(address);
    if (parsed == null) {
      throw ArgumentError.value(address, 'address', 'not a valid ip:port');
    }
    store.dispatch(AssociateUdpAddressAction(
      publicKey: pubkey,
      address: parsed.toAddressString(),
    ));
    store.dispatch(KnownPeerAddressUpdatedAction(
      pubkeyHex: _hex(pubkey),
      udpAddress: parsed.toAddressString(),
    ));
  }

  /// Whether the peer currently has an authenticated IP session.
  bool isPeerReachable(Uint8List pubkey) => _reachablePeers.contains(_hex(pubkey));

  // ===== Lifecycle =====

  /// Bind the UDP socket(s) (on the [serverAddress]'s listen port, or an
  /// ephemeral one), and with a [webSocketPort] the WebSocket listener beside
  /// them, and start accepting and dialing; dial each declared rendezvous
  /// server. With the [WanCarrier.websocket] carrier nothing is bound: each
  /// declared rendezvous server is dialed over a WebSocket. Returns false when
  /// no socket could be bound. The persisted queue is read back first, and the
  /// heartbeat replays it; a queue that cannot be read is thrown.
  Future<bool> start() async {
    await _persistedQueue.restored;
    if (_started) return true;
    if (wanCarrier == WanCarrier.websocket) {
      _webSocketClient = WebSocketClientCarrier()
        ..onData = ((peerId, data) =>
            _receivePacket(PeerTransport.wan, peerId, data))
        ..onClosed = _onWanPathClosed;
    } else {
      final udp = UdpTransportService(
        identity: _identity,
        store: store,
        protocolHandler: _protocolHandler,
        // The WAN alone (decision 18): every path is a WAN session's.
        sessionOf: (_) => PeerTransport.wan,
        listenPort: serverAddress?.listenPort ?? 0,
        answerStun: rendezvousServer,
        bindSocket: bindUdpSocket,
      );
      if (!await udp.initialize()) {
        return false;
      }
      final port = webSocketPort;
      if (port != null) {
        final carrier = WebSocketServerCarrier(port: port)
          ..onData = ((peerId, data) =>
              _receivePacket(PeerTransport.wan, peerId, data))
          ..onClosed = _onWanPathClosed;
        if (!await carrier.start()) {
          await udp.dispose();
          return false;
        }
        _webSocketServer = carrier;
      }
      _udpService = udp;
      _setupUdpCallbacks(udp);
      await udp.start();
      for (final entry in udp.rawSocketsByType.entries) {
        _holePunchServices[entry.key] = HolePunchService(socket: entry.value);
      }
    }
    final engine = webRtcEngine;
    if (engine != null) {
      _webRtc = WebRtcCarrier(
        ownPubkeyHex: _hex(_identity.publicKey),
        engine: engine,
        // The ICE servers: the declared rendezvous servers, each as a STUN
        // server at each of its declared addresses, read at each card; no
        // TURN.
        stunUrls: () => [
          for (final server in _rendezvousServers.values)
            for (final address in server.addresses) 'stun:$address',
        ],
        // The WAN's, but where a profile on this code takes the pair for the
        // LAN's (the browser profile).
        isLan: _webRtcIsLan,
      )
        ..onData = ((peerId, data) =>
            _receivePacket(PeerTransport.wan, peerId, data))
        ..onOpened = _onWebRtcOpened
        ..onClosed = _onWanPathClosed;
    }
    _heartbeatTimer = Timer.periodic(heartbeatInterval, (_) {
      _announceOnLiveSessions();
      _tearDownSilentSessions();
      _forgetSilentOtherFamilies();
      _holdRendezvousSessions();
      _sweepKnownPeers();
      unawaited(_refreshLocalNetwork());
      for (final hex in _outboundQueue.keys.toList()) {
        _drainQueueFor(_bytes(hex));
      }
      if (_rings) _ringLostWebRtcPeers();
      _ticks++;
      debugOnHeartbeat?.call();
    });
    // "Fired on startup" (spec §Connectivity and Address): the static
    // address, or none.
    wan.onConnectivityStatusChanged?.call(null, _publicAddress());
    await _refreshLocalNetwork();
    final listening = wanCarrier == WanCarrier.websocket
        ? 'over WebSockets to its rendezvous servers'
        : 'listening on UDP port $boundPort'
            '${webSocketPort == null ? '' : ', WebSocket port '
                '$webSocketBoundPort'}';
    debugPrint('[headless] $listening '
        '(${_hex(_identity.publicKey).substring(0, 8)}…)');
    _holdRendezvousSessions();
    return true;
  }

  /// ANNOUNCE inside every live session (GNA §2.5, Heartbeat: "Once the
  /// session is established, ANNOUNCE is sent inside it, and repeats
  /// periodically ... on every live connection of every underlay"), which is
  /// the floor of authenticated traffic an idle session has.
  void _announceOnLiveSessions() {
    if (!_started) return;
    for (final pubkey in _noiseSessions.sessionPeers(PeerTransport.wan)) {
      unawaited(_announceInSession(pubkey));
      if (_isRendezvousServer(pubkey)) {
        unawaited(_announceFromOtherFamily(pubkey));
      }
    }
  }

  /// Send our ANNOUNCE inside the session with [pubkey] (GNA §2.5).
  Future<void> _announceInSession(Uint8List pubkey) async {
    if (!_started || !_noiseSessions.hasSession(PeerTransport.wan, pubkey)) {
      return;
    }
    final bytes = await _sessionPacketBytes(_announcePacket(), pubkey);
    if (bytes == null) return;
    await _sendRaw(_path(pubkey), bytes);
  }

  /// Tear down each session silent for two consecutive intervals (spec
  /// §ANNOUNCE and Liveness, Over LAN and WAN: "a session silent for two
  /// consecutive intervals is torn down, feeding onPeerDisconnected").
  void _tearDownSilentSessions() {
    final now = DateTime.now();
    for (final hex in _reachablePeers.toList()) {
      final heard = _lastHeard[hex];
      if (heard != null && now.difference(heard) <= heartbeatInterval * 2) {
        continue;
      }
      debugPrint('[headless][liveness] ${hex.substring(0, 8)} silent for two '
          'intervals; tearing the session down');
      _tearDownSession(_bytes(hex));
    }
  }

  /// Re-initiate a connection to each known peer with a recorded address
  /// that is not reachable (spec §Connectivity and Address, Address-change
  /// recovery: "The heartbeat sweep therefore re-initiates connections to
  /// the known peers and the declared rendezvous servers"; §ANNOUNCE and
  /// Liveness, Heartbeat: the tick "drives reconnection attempts towards
  /// unreachable known peers").
  /// A peer is dialed by address over UDP alone: with no UDP, none is.
  void _sweepKnownPeers() {
    if (_udpService == null) return;
    for (final entry in store.state.knownPeers.known.entries) {
      if (entry.value == null) continue;
      if (_reachablePeers.contains(entry.key)) continue;
      if (_connecting.containsKey(entry.key)) continue;
      unawaited(_connect(_bytes(entry.key)));
    }
  }

  /// The peer ran a new handshake, replacing the session the pair held: it
  /// restarted, or its address changed and it dialed afresh from the new one
  /// (GNA §4.3, Address-change recovery: "its established UDP paths break and
  /// their sessions are torn down"; §2.6: "a peer that restarts proves itself
  /// again before it is reachable").  What the old session established is
  /// dropped, and the peer is reported unreachable until the new session's
  /// attestation exchange completes.
  void _onSessionReplaced(Uint8List pubkey) {
    final hex = _hex(pubkey);
    debugPrint('[headless][noise] ${hex.substring(0, 8)} ran a new '
        'handshake; its earlier session is gone');
    _attestedOn.remove(hex);
    _attestationDeadlines.remove(hex)?.timer.cancel();
    store.dispatch(PeerIpSessionChangedAction(
      pubkeyHex: hex,
      underlay: _underlayOfHex(hex),
      connected: false,
    ));
    if (_reachablePeers.remove(hex)) {
      onPeerDisconnected?.call(pubkey, _underlayOfHex(hex));
    }
  }

  /// Dial each declared rendezvous server with no session standing (GNA
  /// §4.2, Address-change recovery: "The heartbeat sweep therefore
  /// re-initiates connections to the known peers and the declared rendezvous
  /// servers"; §2.5, Heartbeat), running IK with the key GLP declared the
  /// server by (GNA §2.6).  A server removed while its dial ran has its
  /// session ended.
  void _holdRendezvousSessions() {
    if (!_started) return;
    for (final server in _rendezvousServers.values.toList()) {
      if (_noiseSessions.hasSession(PeerTransport.wan, server.publicKey)) {
        continue;
      }
      final hex = server.pubkeyHex;
      if (_connecting.containsKey(hex)) continue;
      _connecting[hex] = () async {
        try {
          await _connectRendezvousServer(server);
          if (!_rendezvousServers.containsKey(hex)) {
            _endSession(server.publicKey);
          }
        } finally {
          _connecting.remove(hex);
        }
      }();
    }
  }

  /// Bring the session with [server] up at the first of its addresses that
  /// answers, tried in the order declared: a path to the address, then the
  /// handshake on it.  A path on which no handshake completes is dropped, so
  /// that the next address, or the next heartbeat, starts from none.  A path
  /// already standing is tried first.
  Future<void> _connectRendezvousServer(RendezvousServer server) async {
    final hex = server.pubkeyHex;
    for (final address in server.addresses) {
      // Stopped, or the server removed or declared at other addresses, while
      // the address before was tried.
      if (!_started || _rendezvousServers[hex] != server) return;
      if (!_hasPath(hex) && !await _dial(server.publicKey, address)) {
        debugPrint('[headless][rendezvous] could not dial $server at $address');
        continue;
      }
      if (await _ensureWanSession(server.publicKey)) return;
      debugPrint('[headless][rendezvous] no session with $server at $address');
      if (_noiseSessions.hasSession(PeerTransport.wan, server.publicKey)) return;
      await _disconnect(_pathOfHex(hex));
    }
  }

  /// Open a UDP path to [pubkey] at [address], the first of its addresses
  /// that is of a family this layer has a socket for, or with the
  /// [WanCarrier.websocket] carrier a WebSocket to the URL [address] gives
  /// ([rendezvousUrl]). The handshake follows on it, Noise IK with [pubkey]
  /// as the expected key (GNA §2.6: "a WAN connection is initiated by address
  /// with the peer's key already expected").  An address [rendezvousUrl]
  /// gives no URL for is a failed dial, as an unparseable one is over UDP.
  Future<bool> _dial(Uint8List pubkey, String address) async {
    final client = _webSocketClient;
    if (client != null) {
      final Uri url;
      try {
        url = rendezvousUrl(address);
      } on ArgumentError catch (e) {
        debugPrint('[headless][rendezvous] no URL for $address: $e');
        return false;
      } on FormatException catch (e) {
        debugPrint('[headless][rendezvous] no URL for $address: $e');
        return false;
      }
      return client.connect(_hex(pubkey), url);
    }
    final udp = _udpService;
    if (udp == null) return false;
    final parsed = PeerAddress.tryParse(address);
    if (parsed == null) return false;
    for (final one in parsed.addresses) {
      if (await udp.connectToPeer(_hex(pubkey), one.ip, one.port) != null) {
        return true;
      }
    }
    return false;
  }

  Future<void> stop() async {
    final udp = _udpService;
    _udpService = null;
    final webSocketServer = _webSocketServer
      ?..onData = null
      ..onClosed = null;
    _webSocketServer = null;
    final webSocketClient = _webSocketClient
      ?..onData = null
      ..onClosed = null;
    _webSocketClient = null;
    final webRtc = _webRtc
      ?..onData = null
      ..onOpened = null
      ..onClosed = null;
    _webRtc = null;
    _heartbeatTimer?.cancel();
    _heartbeatTimer = null;
    _otherFamilyRetries.stopAll();
    _otherFamily.clear();
    for (final service in _holePunchServices.values) {
      service.dispose();
    }
    _holePunchServices.clear();
    await _connectionSub?.cancel();
    _connectionSub = null;
    final standing = _rendezvousSessionStands();
    _noiseSessions.resetTransport(PeerTransport.wan);
    for (final hex in _reachablePeers.toList()) {
      onPeerDisconnected?.call(_bytes(hex), _underlayOfHex(hex));
    }
    _onRendezvousSessionsEnded(standing);
    _reachablePeers.clear();
    _lanPeers.clear();
    _lastHeard.clear();
    _attestedOn.clear();
    for (final timer in _handshakeRetransmits.values) {
      timer.cancel();
    }
    _handshakeRetransmits.clear();
    for (final deadline in _attestationDeadlines.values) {
      deadline.timer.cancel();
    }
    _attestationDeadlines.clear();
    await udp?.dispose();
    await webSocketServer?.stop();
    await webSocketClient?.dispose();
    await webRtc?.dispose();
  }

  /// Stop, and wait for every save of the queue begun so far, so that a layer
  /// instantiated next with the same store reads the queue as this one left
  /// it.
  Future<void> dispose() async {
    await stop();
    await _storeSubscription?.cancel();
    _storeSubscription = null;
    _noiseSessions.dispose();
    await _persistedQueue.flush();
  }

  // ===== Send =====

  /// Send [payload] to the peer with [recipientPubkey] (spec §Point-to-Point
  /// Communication). Held until the peer is reachable — its session
  /// established, authenticated and attested (spec §Session Establishment;
  /// GNA, 2026-10-11, Task A) — and delivered then: a peer not reachable is
  /// dialed at its dial-book address on demand, and the message queues
  /// (fair delivery, §Networking Assumptions) until the attestation exchange
  /// completes. The message is saved in the persisted queue before this
  /// returns, and dropped from it once acknowledged, so that the queue
  /// survives the termination of the application (GNA §2.11); a save that
  /// fails is thrown. Returns the id the layer gave the message, which the
  /// recipient's [onMessageReceived] receives as `senderMessageId`, or null
  /// for invalid input.
  Future<String?> send(Uint8List recipientPubkey, Uint8List payload) async {
    if (recipientPubkey.length != 32) {
      debugPrint('[headless] Cannot send: recipient key must be 32 bytes');
      return null;
    }
    final messageId = _uuid.v4();
    await _persistedQueue.add(OutboundQueueEntry(
      recipientHex: _hex(recipientPubkey),
      messageId: messageId,
      payload: payload,
    ));
    if (await _trySendNow(recipientPubkey, payload, messageId)) {
      return messageId;
    }
    _outboundQueue
        .putIfAbsent(_hex(recipientPubkey), () => [])
        .add((messageId: messageId, payload: payload));
    debugPrint('[headless] Queued message $messageId for '
        '${_hex(recipientPubkey).substring(0, 8)}…');
    return messageId;
  }

  /// Hand [payload] to the message transport if the peer is reachable, and
  /// answer whether it did. A peer not reachable is connected to in the
  /// background — dialed, its session established, the exchange run — and
  /// the reachability that follows drains the queue ([_completeAttestation]).
  Future<bool> _trySendNow(
    Uint8List recipientPubkey,
    Uint8List payload,
    String messageId,
  ) async {
    if (!_started) return false;
    final hex = _hex(recipientPubkey);

    if (!_reachablePeers.contains(hex)) {
      unawaited(_connect(recipientPubkey));
      return false;
    }

    unawaited(
      _wanMessageSender.sendMessage(hex, messageId, payload).then((ok) {
        if (ok) {
          // Every fragment acknowledged by the recipient, the last one only
          // once it had reassembled and saved the message: the message is
          // settled (GNA, 2026-11-08), and never sent again. The lane is the
          // recipient's, so only its acknowledgments got here.
          debugPrint('[headless] $messageId settled');
          unawaited(_persistedQueue.remove(messageId));
          _outboundQueue[hex]?.removeWhere((e) => e.messageId == messageId);
          return;
        }
        // Still outstanding, so back to the queue, also when the layer has
        // stopped: a later start replays it from there.
        _outboundQueue
            .putIfAbsent(hex, () => [])
            .add((messageId: messageId, payload: payload));
        debugPrint('[headless] Transport gave up on $messageId; re-queued');
      }),
    );
    return true;
  }

  /// Encrypt a session-secured packet, establishing the Noise session first
  /// if needed (the recipient's key is the expected one; no other responder
  /// can answer the handshake).
  ///
  /// Where the session exists the packet is encrypted in the caller's
  /// synchronous step, with no await before the session is read: the message
  /// transport asks a bound message whether its session is still current in
  /// that same step (the attestation exchange), and an await between the two
  /// would let a session that replaced it carry the fragment.
  Future<Uint8List?> _sessionPacketBytes(
    GrassrootsPacket packet,
    Uint8List recipientPubkey,
  ) async {
    if (!packet.type.hasSecureVariant) return packet.serialize();
    if (!_noiseSessions.hasSession(PeerTransport.wan, recipientPubkey) &&
        !await _ensureWanSession(recipientPubkey)) {
      return null;
    }
    final encrypted = await _noiseSessions.encryptPacket(
      packet,
      transport: PeerTransport.wan,
      remotePubkey: recipientPubkey,
    );
    return encrypted.serialize();
  }

  /// Establish the Noise session with [recipientPubkey] if none exists: run
  /// Noise IK with [recipientPubkey] as the expected key, as on every WAN
  /// connection (GNA §2.6), retransmitting message 1 until message 2
  /// arrives. Where both ends dial, as two known peers' heartbeat sweeps may,
  /// the first messages cross and "the deterministic initiator is the
  /// endpoint with the lexicographically smaller public key" (GNA §4.1): the
  /// session manager keeps that end's handshake.
  Future<bool> _ensureWanSession(Uint8List recipientPubkey) async {
    if (_noiseSessions.hasSession(PeerTransport.wan, recipientPubkey)) {
      return true;
    }
    if (!_hasPath(_hex(recipientPubkey))) return false;
    final sent = await _serializedHandshake(_handshakeChain, () async {
      final payload = await _noiseSessions.startHandshake(
        PeerTransport.wan,
        recipientPubkey,
        pattern: NoisePattern.ik,
        peerId: _path(recipientPubkey),
      );
      if (payload == null) return true;
      if (!await _sendHandshake(
          recipientPubkey, _path(recipientPubkey), payload)) {
        _noiseSessions.reset(PeerTransport.wan, recipientPubkey);
        return false;
      }
      _scheduleHandshakeRetransmit(recipientPubkey);
      return true;
    });
    if (!sent) return false;
    final established =
        await _noiseSessions.waitForSession(PeerTransport.wan, recipientPubkey);
    return established;
  }

  /// Send the handshake message [payload] to [pubkey] on its path [peerId];
  /// the first message of a dial, each time it is sent, also to every other
  /// recorded address of the peer, with no path of its own: a peer recorded
  /// at an address of each family may be reached at one alone, and its reply
  /// completes the handshake and keys the path to the address it answers from
  /// (as a LAN dial of the Flutter profile does).  Answers whether it was
  /// sent anywhere.
  Future<bool> _sendHandshake(
      Uint8List pubkey, String peerId, Uint8List payload) async {
    final bytes =
        GrassrootsPacket(type: PacketType.noiseHandshake, payload: payload)
            .serialize();
    final sending = [
      _sendRaw(peerId, bytes),
      for (final address in _otherRecordedAddresses(pubkey, peerId))
        _udpService!.sendToAddress(address, bytes),
    ];
    return (await Future.wait(sending)).contains(true);
  }

  /// The recorded addresses of [pubkey] beside the one its UDP path [peerId]
  /// stands at, while this side's dial of it is in flight; none otherwise.
  List<AddressInfo> _otherRecordedAddresses(Uint8List pubkey, String peerId) {
    if (peerId != _path(pubkey) ||
        (_webRtc?.hasPath(peerId) ?? false) ||
        !_noiseSessions.initiatesIk(PeerTransport.wan, pubkey)) {
      return const [];
    }
    final standing = _udpService?.getRemoteAddress(peerId);
    if (standing == null) return const [];
    final at = AddressInfo(standing.ip, standing.port);
    return [
      for (final address
          in PeerAddress.tryParse(_recordedAddress(_hex(pubkey)) ?? '')
                  ?.addresses ??
              const <AddressInfo>[])
        if (address != at) address,
    ];
  }

  /// The recorded address of the peer [hex], or null.
  String? _recordedAddress(String hex) =>
      store.state.peers.getPeerByPubkeyHex(hex)?.udpAddress ??
      store.state.knownPeers.known[hex];

  /// Connections in progress, by pubkey hex: one at a time per peer.
  final Map<String, Future<void>> _connecting = {};

  /// Bring the session with [pubkey] up: dial its dial-book address if no
  /// path stands, then run Noise IK with it. The attestation exchange follows
  /// the session ([_onSessionEstablished]), and its completion makes the peer
  /// reachable.
  Future<void> _connect(Uint8List pubkey) {
    final hex = _hex(pubkey);
    final inFlight = _connecting[hex];
    if (inFlight != null) return inFlight;
    final connecting = () async {
      if (!_started) return;
      if (!_hasPath(hex)) {
        // A peer is dialed by address over UDP alone.
        if (_udpService == null) return;
        final address = _recordedAddress(hex);
        if (address == null) return;
        if (!await _dial(pubkey, address)) return;
      }
      await _ensureWanSession(pubkey);
    }();
    _connecting[hex] = connecting;
    return connecting.whenComplete(() {
      if (identical(_connecting[hex], connecting)) _connecting.remove(hex);
    });
  }

  void _drainQueueFor(Uint8List pubkey) {
    final queued = _outboundQueue.remove(_hex(pubkey));
    if (queued == null || queued.isEmpty) return;
    unawaited(() async {
      for (final entry in queued) {
        if (!await _trySendNow(pubkey, entry.payload, entry.messageId)) {
          _outboundQueue
              .putIfAbsent(_hex(pubkey), () => [])
              .add(entry);
        }
      }
    }());
  }

  // ===== Trust =====

  bool _isKnown(Uint8List pubkey) =>
      store.state.knownPeers.known.containsKey(_hex(pubkey));

  bool _isRendezvousServer(Uint8List pubkey) =>
      _rendezvousServers.containsKey(_hex(pubkey));

  /// The responder's trust check on a handshake's first message (GNA §2.6:
  /// "on the WAN except on a rendezvous server, it answers an IK first message
  /// only from a key in the known-peer set, and answers no XX first message";
  /// §2.7: "Unsolicited inbound WAN contact ... is refused unless the peer is
  /// in the known-peer set", and a rendezvous server "answers unsolicited WAN
  /// contact from any key").  This profile has no proximity underlay, so no XX
  /// handshake is answered, there being no Open first contact.
  ///
  /// On a WebRTC path ([peerId]), keyed by the peer's key from the card, only
  /// that key is answered: a handshake of another key in its channel is
  /// refused and the path closed.  A UDP path is not checked so: one dialed
  /// by address has no key until its handshake.  This side initiates on a
  /// WebRTC path only toward its key ([_ensureWanSession] sends on
  /// [_path] of the key it expects).
  bool _acceptsHandshakeFrom(
      NoisePattern pattern, Uint8List pubkey, String? peerId) {
    if (peerId != null && _isWebRtcPathOfAnother(peerId, pubkey)) {
      debugPrint('[headless][noise] A handshake of ${_hex(pubkey)} on the '
          'WebRTC path $peerId: refused, and the path closed');
      unawaited(_disconnect(peerId));
      return false;
    }
    if (pattern != NoisePattern.ik) return false;
    return rendezvousServer || _isKnown(pubkey);
  }

  /// Whether [peerId] is a path the WebRTC carrier holds, and its key, the
  /// one of the card, is not [pubkey].
  bool _isWebRtcPathOfAnother(String peerId, Uint8List pubkey) {
    if (!(_webRtc?.hasPath(peerId) ?? false)) return false;
    return UdpTransportService.parsePathId(peerId)?.pubkeyHex != _hex(pubkey);
  }

  // ===== Wiring (mirrors the Flutter coordinator's IP path) =====

  void _setupRouterCallbacks() {
    // A message is kept before it is delivered and its last fragment
    // acknowledged to its sender, until the runtime acknowledges it (GNA
    // §2.9, §2.11).
    _messageRouter.keepDelivered = (messageId, senderMessageId, senderPubkey,
            payload, arrivalTransport) =>
        _persistedQueue.keep(DeliveredQueueEntry(
          senderHex: _hex(senderPubkey),
          messageId: messageId,
          senderMessageId: senderMessageId,
          payload: payload,
          underlay: _underlayOf(senderPubkey),
        ));
    _messageRouter.isKeptDelivered = (id) => _persistedQueue.isKept(id);
    _messageRouter.onMessageReceived = (messageId, senderMessageId,
        senderPubkey, payload, arrivalTransport) {
      onMessageReceived?.call(
          senderPubkey, payload, messageId, senderMessageId,
          _underlayOf(senderPubkey));
    };

    // A clear ANNOUNCE precedes only the XX handshake of a first contact
    // under Open trust on a proximity underlay (GNA §2.5), which this profile
    // has none of: it is ignored, and its connection dropped, unless that
    // connection carries a session.
    _messageRouter.shouldAcceptIpAnnounce = (senderPubkey, {ipPeerId}) =>
        false;

    _messageRouter.onIpAnnounceRejected = (senderPubkey, ipPeerId) {
      if (ipPeerId == null) return;
      final carrier = UdpTransportService.parsePathId(ipPeerId);
      if (carrier != null &&
          _hasPathId(ipPeerId) &&
          _noiseSessions.hasSession(
              PeerTransport.wan, _bytes(carrier.pubkeyHex))) {
        return;
      }
      unawaited(_disconnect(ipPeerId));
    };

    _messageRouter.onIpPeerIdentified = (senderPubkey, ipPeerId) {
      _mapIncoming(ipPeerId, _hex(senderPubkey));
      _recordObservedWanAddress(senderPubkey);
    };

    // The ANNOUNCE a session carried, the heartbeat: liveness traffic, as
    // every packet its session decrypts is.
    _messageRouter.onPeerAnnounced = (data, transport,
        {String? ipPeerId, bool inSession = false}) {
      _lastHeard[_hex(data.publicKey)] = DateTime.now();
    };

    _messageRouter.onNoiseHandshakeReceived =
        (packet, transport, {String? peerId}) async {
      try {
        // Serialized with every initiation on the medium: an IK first
        // message names its sender only once it is read.
        final result = await _serializedHandshake(
          _handshakeChain,
          () => _noiseSessions.handleHandshakePacket(
            packet,
            transport: transport,
            peerId: peerId,
            // The responder's trust check, before any response or state:
            // no handshake response ever goes to a key it does not answer.
            acceptFirstMessage: (pattern, pubkey) =>
                _acceptsHandshakeFrom(pattern, pubkey, peerId),
            // The manager sends the response itself, before releasing
            // session waiters.
            sendResponse: (payload, remotePubkey) async {
              final bytes = GrassrootsPacket(
                type: PacketType.noiseHandshake,
                payload: payload,
              ).serialize();
              await _sendRaw(peerId ?? _path(remotePubkey), bytes);
            },
          ),
        );
        if (result.sessionEstablished) {
          if (peerId != null) {
            _mapIncoming(peerId, _hex(result.remotePubkey));
          }
          if (result.replacedSession) _onSessionReplaced(result.remotePubkey);
          _onSessionEstablished(result.remotePubkey);
          if (result.sentFinal) {
            _retransmitFinalUntilAttestation(result.remotePubkey);
          }
        }
      } catch (e) {
        debugPrint('[headless][noise] Dropping handshake packet: $e');
      }
    };

    // A new IK handshake answered while a session stood completes when the
    // initiator's first packet opens under it, and only then ends the
    // standing session (GNA §2.6).
    _noiseSessions.onSessionCompleted = (transport, pubkey, peerId) {
      if (peerId != null) _mapIncoming(peerId, _hex(pubkey));
      _onSessionReplaced(pubkey);
      _onSessionEstablished(pubkey);
    };

    _messageRouter.onSignalingReceived =
        (senderPubkey, payload, {observedIp, observedPort}) =>
            _onSignalingReceived(senderPubkey, payload);

    _messageRouter.onAttestationReceived =
        (senderPubkey, payload, transport, handshakeHash) {
      unawaited(_onAttestationReceived(senderPubkey, payload, handshakeHash));
    };

    _messageRouter.isSessionAttested = (senderPubkey, transport, handshakeHash) =>
        _sameBytes(_attestedOn[_hex(senderPubkey)], handshakeHash);

    _messageRouter.decryptSessionPacket =
        (packet, transport, {String? peerId}) async {
      try {
        final identified =
            peerId == null ? null : UdpTransportService.parsePathId(peerId);
        final remotePubkey =
            identified == null ? null : _bytes(identified.pubkeyHex);
        final decrypted = await _noiseSessions.decryptPacket(
          packet,
          transport: transport,
          peerId: peerId,
          remotePubkey: remotePubkey,
        );
        _lastHeard[_hex(decrypted.$2)] = DateTime.now();
        return decrypted;
      } catch (e) {
        debugPrint('[headless][noise] Failed to decrypt packet: $e');
        return null;
      }
    };

    // A fragment acknowledgment acts on the lane of the peer it comes from
    // alone: it settles only a message sent to that peer.
    _messageRouter.onFragmentAckReceived =
        (senderPubkey, messageId, index, transport) {
      _wanMessageSender.handleFragmentAck(
          _hex(senderPubkey), messageId, index);
    };

    _messageRouter.onFragmentAckRequested =
        (transport, peerId, messageId, index) async {
      final identified =
          peerId == null ? null : UdpTransportService.parsePathId(peerId);
      if (peerId == null || identified == null) return;
      final bytes = await _sessionPacketBytes(
        GrassrootsPacket(
          type: PacketType.fragmentAck,
          payload: FragmentHandler.encodeFragmentAck(
              messageId: messageId, index: index),
        ),
        _bytes(identified.pubkeyHex),
      );
      // On the peer's session's path: the router names the path a packet
      // came on by the session that decrypted it, which is the WAN's for
      // every IP path here, and a LAN WebRTC path is keyed `lan/` by its
      // carrier (_pathOfHex), so `wan/` would reach no carrier.
      if (bytes != null) {
        await _sendRaw(_pathOfHex(identified.pubkeyHex), bytes);
      }
    };
  }

  /// Per-connection receive chains (spec §Session Establishment: a
  /// receiver processes each connection's inbound bytes in arrival order).
  /// Without this, a handshake packet's async handler can suspend while
  /// the connection's next packet — its first session-encrypted message —
  /// is processed, and decryption fails because the session is not yet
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
  /// the deterministic rule.  An IK first message names its sender only once
  /// it is read, so the chain is one for the medium, [_handshakeChain]; the
  /// wait for a session happens outside it.
  final Map<String, Future<void>> _handshakeChains = {};

  static const String _handshakeChain = 'udp';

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

  void _setupUdpCallbacks(UdpTransportService udp) {
    udp.onUdpDataReceived = _receivePacket;
    udp.onOtherFamilyAnnounce =
        (from, data) => unawaited(_onOtherFamilyAnnounce(from, data));

    _connectionSub = udp.connectionStream.listen((event) {
      if (!event.connected) _onWanPathClosed(event.peerId);
    });
  }

  /// A packet arrived on the path [peerId] of any carrier: processed in the
  /// path's arrival order ([_enqueueRx]).
  void _receivePacket(PeerTransport session, String peerId, Uint8List data) {
    _enqueueRx(peerId, () async {
      try {
        final packet = GrassrootsPacket.deserialize(data);
        await _messageRouter.processPacket(
          packet,
          transport: session,
          ipPeerId: peerId,
        );
      } catch (e) {
        debugPrint('[headless] Failed to process packet from $peerId: $e');
      }
    });
  }

  /// The path [peerId] of any carrier is gone, a UDP path dropped, a
  /// WebSocket closed or a WebRTC connection ended: an identified path's
  /// session is reset, the store told so, the handshake's retransmission and
  /// the attestation's deadline stopped, and its peer reported unreachable
  /// now (WebRTC transport design, Section 3: a browser's close is reported
  /// from the close, not from the silence sweep), as [_endSession] does for
  /// an end the layer decides.  A temp path names no peer, and nothing is
  /// reported.
  void _onWanPathClosed(String peerId) {
    final identified = UdpTransportService.parsePathId(peerId);
    if (identified == null) return;
    final hex = identified.pubkeyHex;
    final pubkey = _bytes(hex);
    final standing = _rendezvousSessionStands();
    _handshakeRetransmits.remove(hex)?.cancel();
    _attestationDeadlines.remove(hex)?.timer.cancel();
    _noiseSessions.reset(PeerTransport.wan, pubkey);
    // The underlay of the path that closed: a LAN WebRTC path's is the LAN.
    final underlay = identified.session == PeerTransport.lan
        ? Underlay.lan
        : Underlay.wan;
    if (underlay == Underlay.lan) _lanPeers.remove(hex);
    store.dispatch(PeerIpSessionChangedAction(
      pubkeyHex: hex,
      underlay: underlay,
      connected: false,
    ));
    if (_reachablePeers.remove(hex)) {
      onPeerDisconnected?.call(pubkey, underlay);
    }
    _onRendezvousSessionsEnded(standing);
  }

  /// Send one framed packet on the path [peerId]: over the WebSocket server
  /// carrier if it holds the path, else the WebSocket client carrier if it
  /// does, else the WebRTC carrier if it does, else over UDP; a peer holding
  /// a WebRTC path is reached over it, a UDP path to it notwithstanding.
  /// False when no carrier holds it.
  Future<bool> _sendRaw(String peerId, Uint8List bytes) {
    final server = _webSocketServer;
    if (server != null && server.hasPath(peerId)) {
      return server.sendToPeer(peerId, bytes);
    }
    final client = _webSocketClient;
    if (client != null && client.hasPath(peerId)) {
      return client.sendToPeer(peerId, bytes);
    }
    final webRtc = _webRtc;
    if (webRtc != null && webRtc.hasPath(peerId)) {
      return webRtc.sendToPeer(peerId, bytes);
    }
    return _udpService?.sendToPeer(peerId, bytes) ?? Future.value(false);
  }

  /// Key the incoming path [peerId] by [pubkeyHex], on the carrier that holds
  /// it: the WebSocket server carrier's temp `ws:<n>`, or UDP's.  A
  /// WebSocket client's paths are keyed by the server's key from the dial,
  /// and a WebRTC path by the peer's from the card.
  void _mapIncoming(String peerId, String pubkeyHex) {
    final server = _webSocketServer;
    if (server != null && server.hasPath(peerId)) {
      server.mapIncomingConnectionToPubkey(peerId, pubkeyHex);
      return;
    }
    _udpService?.mapIncomingConnectionToPubkey(peerId, pubkeyHex);
  }

  /// Whether a carrier holds the path [peerId].
  bool _hasPathId(String peerId) =>
      (_webSocketServer?.hasPath(peerId) ?? false) ||
      (_webSocketClient?.hasPath(peerId) ?? false) ||
      (_webRtc?.hasPath(peerId) ?? false) ||
      (_udpService?.sessionOfPath(peerId) != null);

  /// Whether a carrier holds an identified WAN path to the peer [pubkeyHex].
  bool _hasPath(String pubkeyHex) => _hasPathId(_pathOfHex(pubkeyHex));

  /// Drop the path [peerId].  A UDP path is dropped by the UDP service, whose
  /// disconnect event reports it ([_onWanPathClosed]).  A WebSocket or a
  /// WebRTC connection is closed by its carrier, which does not report a
  /// close it was asked for, so it is reported here, at once: a report
  /// awaiting the close could reset a session a new dial had begun meanwhile.
  Future<void> _disconnect(String peerId) async {
    final server = _webSocketServer;
    if (server != null && server.hasPath(peerId)) {
      final closing = server.close(peerId);
      _onWanPathClosed(peerId);
      await closing;
      return;
    }
    final client = _webSocketClient;
    if (client != null && client.hasPath(peerId)) {
      final closing = client.close(peerId);
      _onWanPathClosed(peerId);
      await closing;
      return;
    }
    final webRtc = _webRtc;
    if (webRtc != null && webRtc.hasPath(peerId)) {
      final closing = webRtc.close(peerId);
      _onWanPathClosed(peerId);
      await closing;
      return;
    }
    await _udpService?.disconnectFromPeer(peerId);
  }

  /// The retransmission timer of each pair's handshake, by pubkey hex: one at
  /// a time, a new one replacing the old.
  final Map<String, Timer> _handshakeRetransmits = {};

  /// Retransmit the in-flight handshake message with backoff until its
  /// reply arrives (GNA §2.6: "over a lossy carrier each handshake message is
  /// retransmitted on a timer until the next one arrives").
  void _scheduleHandshakeRetransmit(Uint8List pubkey, {String? peerId}) {
    final hex = _hex(pubkey);
    _handshakeRetransmits.remove(hex)?.cancel();
    var attempt = 0;
    void tick() {
      _handshakeRetransmits.remove(hex);
      final payload = _noiseSessions.handshakeRetransmitPayload(
          PeerTransport.wan, pubkey);
      // GNA Implementation Notes, "The handshake": message 1 of a dial
      // "retransmitted 0.8 s after it is sent and then after intervals of
      // 1.2 and 2.4 s, at 0.8, 2.0 and 4.4 s, the dial's wait for the session
      // ending it unanswered at 5 s, before the next interval, 4.8 s, runs
      // out: four transmissions within the 5 s wait".
      // Since the final review, M1 (2026-12-19): over a lossy carrier, UDP
      // or a WebRTC data channel, which a browser's is (`ordered: false,
      // maxRetransmits: 0`, browser_webrtc_engine.dart), so that a browser,
      // which runs no UDP, retransmits too.  Was: `_udpService == null` in
      // place of `!_lossyPath(path)`, which ended the retransmission on any
      // start with no UDP, a browser's.
      final path = peerId ?? _path(pubkey);
      if (payload == null || attempt >= 4 || !_started || !_lossyPath(path)) {
        return;
      }
      attempt++;
      debugPrint('[headless][noise] Retransmitting handshake to '
          '${hex.substring(0, 8)} (attempt $attempt)');
      unawaited(_sendHandshake(pubkey, path, payload));
      _handshakeRetransmits[hex] =
          Timer(Duration(milliseconds: 600 * (1 << attempt)), tick);
    }

    _handshakeRetransmits[hex] = Timer(const Duration(milliseconds: 800), tick);
  }

  /// Whether a handshake message sent on [peerId] may be lost on the way, a
  /// lossy carrier's (GNA §2.6): where this layer runs UDP, as before the
  /// final review's M1, whichever carrier holds the path; and a WebRTC
  /// path, whose data channel is unreliable, where it runs none.
  bool _lossyPath(String peerId) {
    if (_udpService != null) return true;
    final webRtc = _webRtc;
    return webRtc != null && webRtc.hasPath(peerId);
  }

  /// Retransmit this side's final handshake message, which has no reply (IK
  /// message 2), "until the other side's attestation message arrives" (GNA
  /// §2.6), with backoff, as long as the peer's attempts to deliver it last
  /// ([_awaitPeerAttestation] tears the session down after that).
  void _retransmitFinalUntilAttestation(Uint8List pubkey) {
    final hash = _noiseSessions.handshakeHashFor(PeerTransport.wan, pubkey);
    if (hash == null) return;
    final hex = _hex(pubkey);
    _handshakeRetransmits.remove(hex)?.cancel();
    final window = Stopwatch()..start();
    var interval = const Duration(milliseconds: 800);
    void tick() {
      _handshakeRetransmits.remove(hex);
      if (!_started || !_isCurrentSession(pubkey, hash)) return;
      if (_sameBytes(_attestationArrivedOn[hex], hash)) return;
      if (window.elapsed > _wanMessageSender.attemptWindow) return;
      final payload =
          _noiseSessions.finalHandshakePayload(PeerTransport.wan, pubkey);
      if (payload == null) return;
      debugPrint('[headless][noise] Retransmitting the final handshake '
          'message to ${hex.substring(0, 8)}: no attestation yet');
      unawaited(_sendRaw(
        _path(pubkey),
        GrassrootsPacket(type: PacketType.noiseHandshake, payload: payload)
            .serialize(),
      ));
      final next = interval * 2;
      interval = next > const Duration(seconds: 5)
          ? const Duration(seconds: 5)
          : next;
      _handshakeRetransmits[hex] = Timer(interval, tick);
    }

    _handshakeRetransmits[hex] = Timer(interval, tick);
  }

  /// The session each peer's attestation message arrived on, by its
  /// handshake hash: what ends the retransmission of our final handshake
  /// message (GNA §2.6).
  final Map<String, Uint8List> _attestationArrivedOn = {};

  void _onSessionEstablished(Uint8List pubkey) {
    _lastHeard[_hex(pubkey)] = DateTime.now();
    // The handshake identified the peer (GNA §2.6), at this protocol version,
    // the only one its envelope accepts: the peer is recorded as seen under
    // the session before the session is, as the Flutter profile records it
    // (_recordHandshakeIdentity), so that the store holds the peer whose
    // session it marks.  A rendezvous server's client, and a rendezvous
    // server to its client, is otherwise first held from the ANNOUNCE inside
    // the session, after the session's action has found no peer to mark.
    store.dispatch(PeerAnnounceReceivedAction(
      publicKey: pubkey,
      protocolVersion: ProtocolHandler.protocolVersion,
      underSession: true,
      transport: PeerTransport.wan,
    ));
    store.dispatch(PeerIpSessionChangedAction(
      pubkeyHex: _hex(pubkey),
      underlay: _underlayOf(pubkey),
      connected: true,
    ));
    // "Once the session is established, ANNOUNCE is sent inside it" (GNA
    // §2.5).
    unawaited(_announceInSession(pubkey));
    if (_isRendezvousServer(pubkey)) _otherFamilyRetries.start(pubkey);
    // The handshake is followed by the mutual attestation exchange, and
    // neither peer is reported reachable until it succeeds (spec §Session
    // Establishment). A profile with no platform attestation to offer sends
    // the absence — which the peer reports as unattested rather than
    // refusing, absence and failure being distinct.
    unawaited(_sendAttestation(pubkey));
    _awaitPeerAttestation(pubkey);
  }

  /// The session each peer's attestation was verified on, by its handshake
  /// hash: what decides whether a payload on a session is delivered (Task A)
  /// and what a later attestation on the same session is checked against.
  final Map<String, Uint8List> _attestedOn = {};

  /// The deadline by which each peer's attestation must arrive on its current
  /// session, by pubkey hex.
  final Map<String, ({Uint8List hash, Timer timer})> _attestationDeadlines =
      {};

  /// Wait for the peer's attestation on [pubkey]'s current session as long as
  /// the sender's attempts last, then tear the session down if it has not
  /// come (GNA, 2026-10-11, Attestation Q1). An attestation is never queued
  /// for the next session: the next session sends its own.
  void _awaitPeerAttestation(Uint8List pubkey) {
    final hash = _noiseSessions.handshakeHashFor(PeerTransport.wan, pubkey);
    if (hash == null) return;
    final hex = _hex(pubkey);
    final standing = _attestationDeadlines[hex];
    // A session is reported established by both the handshake handler and
    // the dial that awaited it: one deadline per session.
    if (standing != null && _sameBytes(standing.hash, hash)) return;
    standing?.timer.cancel();
    late final ({Uint8List hash, Timer timer}) deadline;
    deadline = (
      hash: hash,
      timer: Timer(_wanMessageSender.attemptWindow, () {
        if (identical(_attestationDeadlines[hex], deadline)) {
          _attestationDeadlines.remove(hex);
        }
        if (!_started || !_isCurrentSession(pubkey, hash)) return;
        if (_sameBytes(_attestedOn[hex], hash)) return;
        debugPrint('[headless][attest] No attestation from '
            '${hex.substring(0, 8)} within the sender\'s attempts; tearing '
            'the session down');
        _tearDownSession(pubkey);
      }),
    );
    _attestationDeadlines[hex] = deadline;
  }

  /// The session each peer's attestation was last sent on, by its handshake
  /// hash: the exchange is once per session (spec §Session Establishment),
  /// and a session is reported established by both the handshake handler and
  /// the dial that awaited it.
  final Map<String, Uint8List> _attestationSentOn = {};

  /// Whether [pubkey]'s current session is the one whose handshake hash is
  /// [handshakeHash].
  bool _isCurrentSession(Uint8List pubkey, Uint8List handshakeHash) =>
      _sameBytes(
        _noiseSessions.handshakeHashFor(PeerTransport.wan, pubkey),
        handshakeHash,
      );

  /// Send this profile's attestation over the session's digest, or the
  /// explicit absence where it has none, as a message of the Message
  /// Protocol after handshake message 3 (spec §Session Establishment): its
  /// fragments acknowledged and retransmitted as a payload's are (§Message
  /// Protocol), and outside the fair-delivery queue, which waits on the
  /// reachability this exchange decides.
  ///
  /// The message is bound to its session: the signature names that session's
  /// handshake hash, so a fragment carried into a later session would be
  /// found invalid there and tear it down. Once its session is gone the
  /// message fails untransmitted; the next session sends its own, nothing
  /// being cached. When its attempts are exhausted while its session stands,
  /// the session is torn down (§Message Protocol).
  Future<void> _sendAttestation(Uint8List pubkey) async {
    final handshakeHash =
        _noiseSessions.handshakeHashFor(PeerTransport.wan, pubkey);
    if (handshakeHash == null) return;
    final hex = _hex(pubkey);
    if (_sameBytes(_attestationSentOn[hex], handshakeHash)) return;
    _attestationSentOn[hex] = handshakeHash;
    // All three or none: a platform with no attestation key has no
    // attestation, no version number to sign and no signature to give, and
    // sends the explicit absence.  The digest names the application's
    // version number (GNA §2.6).
    AttestationEvidence? evidence;
    try {
      final offered = await attestation.attestationFor(_identity.publicKey);
      final version =
          offered == null ? null : await attestation.applicationVersion();
      final signature = version == null
          ? null
          : await attestation.signSessionDigest(
              identityPublicKey: _identity.publicKey,
              digest: attestationDigest(
                identityPublicKey: _identity.publicKey,
                version: version,
                handshakeHash: handshakeHash,
              ),
            );
      if (offered != null && version != null && signature != null) {
        evidence = AttestationEvidence(
          attestation: offered,
          version: version,
          signature: signature,
        );
      }
    } catch (e) {
      // A platform that errs offers nothing; the peer reports us unattested
      // rather than refusing us, as the Flutter profile does.
      debugPrint('[headless][attest] Platform attestation failed: $e');
      evidence = null;
    }
    final delivered = await _wanMessageSender.sendMessage(
      hex,
      _uuid.v4(),
      encodeAttestationPayload(evidence),
      fragmentType: PacketType.attestationFragment,
      isCurrent: () => _started && _isCurrentSession(pubkey, handshakeHash),
    );
    if (delivered || !_isCurrentSession(pubkey, handshakeHash)) return;
    debugPrint('[headless][attest] Our attestation to ${hex.substring(0, 8)} '
        'went unacknowledged; tearing the session down');
    _tearDownSession(pubkey);
  }

  /// Signal that a message to [pubkey] exhausted its attempts, as the sender
  /// does when a fragment runs out of retransmissions: the test seam for the
  /// exhaustion teardown, the sender's own signal being reached only after a
  /// heartbeat-scale wait.
  @visibleForTesting
  void debugExhaustAttempts(Uint8List pubkey) =>
      _wanMessageSender.debugExhaust(_hex(pubkey));

  /// The identifiers of the messages to [pubkey] in the in-memory replay queue,
  /// for tests.
  @visibleForTesting
  List<String> debugQueuedMessageIds(Uint8List pubkey) => [
        for (final entry in _outboundQueue[_hex(pubkey)] ?? const [])
          entry.messageId,
      ];

  /// Tear the UDP session with [pubkey] down: an attestation found invalid,
  /// or ours undeliverable on it. The disconnect event drops reachability
  /// where the peer had it.
  void _tearDownSession(Uint8List pubkey) {
    final standing = _rendezvousSessionStands();
    _attestedOn.remove(_hex(pubkey));
    _noiseSessions.reset(PeerTransport.wan, pubkey);
    store.dispatch(PeerIpSessionChangedAction(
      pubkeyHex: _hex(pubkey),
      underlay: _underlayOf(pubkey),
      connected: false,
    ));
    unawaited(_disconnect(_path(pubkey)));
    _onRendezvousSessionsEnded(standing);
  }

  /// A peer's attestation arrived on the session whose handshake hash is
  /// [handshakeHash], the session that decrypted it (GNA, 2026-10-11, Task A).
  /// It is judged against that session's digest; an attestation that fails
  /// verification tears that session down and onPeerConnected does not fire.
  /// A verdict on a session no longer current concerns nothing that stands,
  /// and is dropped.
  Future<void> _onAttestationReceived(
    Uint8List senderPubkey,
    Uint8List payload,
    Uint8List handshakeHash,
  ) async {
    final peerShort = _hex(senderPubkey).substring(0, 8);
    if (!_isCurrentSession(senderPubkey, handshakeHash)) {
      debugPrint('[headless][attest] $peerShort attestation arrived on a '
          'session no longer current; dropped');
      return;
    }
    // It arrived: our final handshake message has been read (GNA §2.6).
    _attestationArrivedOn[_hex(senderPubkey)] = handshakeHash;
    // Delivery is at least once, so a re-sent attestation can arrive again;
    // on a session already attested it is ignored (GNA, 2026-10-11, Task B).
    if (_sameBytes(_attestedOn[_hex(senderPubkey)], handshakeHash)) {
      debugPrint('[headless][attest] $peerShort attestation again on a '
          'session already attested; ignored');
      return;
    }
    AttestationVerdict verdict;
    try {
      verdict = await attestation.verify(
        evidence: decodeAttestationPayload(payload),
        handshakeHash: handshakeHash,
        peerIdentityKey: senderPubkey,
      );
    } on FormatException catch (e) {
      verdict = InvalidAttestation('malformed payload: $e');
    } catch (e) {
      verdict = InvalidAttestation('verification threw: $e');
    }
    // Verification awaits; the session it judged may have gone meanwhile.
    if (!_isCurrentSession(senderPubkey, handshakeHash)) return;

    switch (verdict) {
      case InvalidAttestation(:final reason):
        debugPrint('[headless][attest] $peerShort failed verification: '
            '$reason; tearing the session down');
        _tearDownSession(senderPubkey);
      case AttestedApplication(:final application):
        debugPrint('[headless][attest] $peerShort attested: $application');
        _completeAttestation(senderPubkey, handshakeHash,
            PeerAttestation(application: application));
      case UnattestedPlatform(:final reason):
        debugPrint('[headless][attest] $peerShort unattested: $reason');
        _completeAttestation(
            senderPubkey, handshakeHash, PeerAttestation.unattested);
    }
  }

  void _completeAttestation(
    Uint8List pubkey,
    Uint8List handshakeHash,
    PeerAttestation attestation,
  ) {
    _attestedOn[_hex(pubkey)] = handshakeHash;
    store.dispatch(PeerAttestedAction(
      publicKey: pubkey,
      underlay: _underlayOf(pubkey),
      attestation: attestation,
    ));
    final connected = _reachablePeers.add(_hex(pubkey));
    _recordObservedWanAddress(pubkey);
    _markWebRtcPeer(pubkey);
    if (connected) {
      onPeerConnected?.call(
          pubkey, _underlayOf(pubkey), attestation.application);
    }
    if (rendezvousServer && _observedPeerAddress(pubkey) is ObservedIp) {
      final address = _udpPathAddress(pubkey);
      if (address != null) unawaited(_reflectAddressTo(pubkey, address));
    }
    _drainQueueFor(pubkey);
  }

  /// Read the known set back from the store: each key, its recorded address
  /// and its WebRTC mark.  A store in another form throws [FormatException],
  /// and the layer is not made (Implementation Notes, "The re-signal").
  void _restoreKnownPeers() {
    final persisted = _knownPeersStore.load();
    for (final entry in persisted.entries) {
      store.dispatch(KnownPeerPutAction(entry.key));
      final address = entry.value.address;
      if (address != null) {
        store.dispatch(KnownPeerAddressUpdatedAction(
          pubkeyHex: entry.key,
          udpAddress: address,
        ));
      }
      if (entry.value.webRtc) _webRtcPeers.add(entry.key);
    }
    _lastPersistedKnown = store.state.knownPeers.known;
  }

  /// Save the known set, each key with its recorded address and its WebRTC
  /// mark.
  void _persistKnownPeers() {
    final known = store.state.knownPeers.known;
    _webRtcPeers.removeWhere((hex) => !known.containsKey(hex));
    _knownPeersStore.save({
      for (final entry in known.entries)
        entry.key: KnownPeerRecord(
          address: entry.value,
          webRtc: _webRtcPeers.contains(entry.key),
        ),
    });
  }

  /// Mark [pubkey], a known peer, as one this layer has held a WebRTC
  /// session with, once its session authenticates over a WebRTC connection
  /// (Implementation Notes, "The re-signal").
  void _markWebRtcPeer(Uint8List pubkey) {
    final hex = _hex(pubkey);
    if (!(_webRtc?.hasPath(_pathOfHex(hex)) ?? false)) return;
    if (!store.state.knownPeers.known.containsKey(hex)) return;
    if (_webRtcPeers.add(hex)) _persistKnownPeers();
  }

  /// Our signed ANNOUNCE record (GNA §2.5), which a session carries.
  GrassrootsPacket _announcePacket() => GrassrootsPacket(
        type: PacketType.announce,
        payload: _protocolHandler.createAnnouncePayload(),
      );

  /// The id of [pubkey]'s UDP path: this profile runs the WAN alone, so
  /// every path is a WAN session's (decision 18).
  String _path(Uint8List pubkey) => _pathOfHex(_hex(pubkey));

  /// The path of the peer [pubkeyHex]'s session: its LAN WebRTC path where
  /// its session runs on one, its WAN path otherwise.
  String _pathOfHex(String pubkeyHex) => UdpTransportService.pathId(
      _lanPeers.contains(pubkeyHex) ? PeerTransport.lan : PeerTransport.wan,
      pubkeyHex);

  static String _hex(Uint8List bytes) =>
      bytes.map((b) => b.toRadixString(16).padLeft(2, '0')).join();

  static bool _sameBytes(Uint8List? a, Uint8List? b) {
    if (a == null || b == null || a.length != b.length) return false;
    for (var i = 0; i < a.length; i++) {
      if (a[i] != b[i]) return false;
    }
    return true;
  }

  static Uint8List _bytes(String hex) {
    final out = Uint8List(hex.length ~/ 2);
    for (var i = 0; i < out.length; i++) {
      out[i] = int.parse(hex.substring(2 * i, 2 * i + 2), radix: 16);
    }
    return out;
  }
}

/// The `wan` sub-object of a [HeadlessGrassrootsNetwork] (GNA §2.2, §4.3,
/// §4.4).
class _HeadlessWan implements WanApi {
  _HeadlessWan(this._layer);

  final HeadlessGrassrootsNetwork _layer;

  /// Fires at [HeadlessGrassrootsNetwork.start], with `old` null and the
  /// static address of the server address or none; and, on an agent with no
  /// server address, whenever a declared rendezvous server reflects an
  /// address other than the one held.
  @override
  void Function(String? oldAddress, String? newAddress)?
      onConnectivityStatusChanged;

  @override
  String? getPublicAddress() => _layer._publicAddress();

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
