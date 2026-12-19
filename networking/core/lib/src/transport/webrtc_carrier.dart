import 'dart:async';
import 'dart:typed_data';

import 'package:meta/meta.dart';

import '../models/packet.dart';
import '../models/peer.dart';
import 'webrtc_card.dart';
import 'webrtc_engine.dart';

/// The WebRTC carrier: one peer connection per peer, made from swapped
/// cards ([WebRtcCard]), carrying layer packets over data channels.
///
/// This file imports nothing from the VM-only io library, so it compiles for
/// the browser too; the WebRTC implementation comes in through
/// [WebRtcEngine].
///
/// Each side opens its own channel `gna`, unordered and with no
/// retransmission, before it makes its offer; it sends on its own channel
/// and receives on the channel the other side opens. One message carries
/// one Grassroots packet, within the same budget as a UDP datagram
/// ([GrassrootsPacket.maxIpPacketBytes]).
///
/// The side whose public key (hex) is the smaller is the DTLS client. A
/// connection is keyed by the path id `lan/<peerHex>` when the profile's
/// [isLan] says its selected ICE pair is the LAN's, and `wan/<peerHex>`
/// otherwise, an unknown pair included; the id is fixed when the connection
/// opens.
class WebRtcCarrier {
  WebRtcCarrier({
    required this.ownPubkeyHex,
    required WebRtcEngine engine,
    required List<String> Function() stunUrls,
    required bool Function(WebRtcSelectedPair pair) isLan,
    DateTime Function() now = DateTime.now,
  })  : _engine = engine,
        _stunUrls = stunUrls,
        _isLan = isLan,
        _now = now;

  /// The label of the data channel each side opens.
  static const String channelLabel = 'gna';

  /// How long an offer waits for its candidates.
  static const Duration gatherLimit = Duration(seconds: 4);

  /// How long a card waits for the peer's card before its connection is
  /// closed.
  static const Duration cardLifetime = Duration(seconds: 120);

  /// How often pending cards are swept while any is pending.
  static const Duration sweepInterval = Duration(seconds: 30);

  /// This side's public key, in hex.
  final String ownPubkeyHex;

  final WebRtcEngine _engine;
  final List<String> Function() _stunUrls;

  /// Whether a connection whose selected pair is the given one is the LAN's
  /// (WebRTC transport design, Section 4, "Underlay of a WebRTC session":
  /// two host candidates on the same local network, the profile running the
  /// LAN).  The profile decides, from the remote candidate's address: the
  /// remote's candidate type comes from its card, and is its own say.
  final bool Function(WebRtcSelectedPair pair) _isLan;
  final DateTime Function() _now;

  /// A packet of an open connection, by path id.
  void Function(String pathId, Uint8List data)? onData;

  /// A connection opened, by the path id it is keyed by from now on.
  void Function(String pathId)? onOpened;

  /// An open connection ended by the remote or by a failure; not reported
  /// for an end this side asked for ([close], [closePeer], [dispose], a
  /// second [makeCard], the sweep of a pending card).
  void Function(String pathId)? onClosed;

  /// Every connection, open or not, by the peer's key.
  final Map<String, _Connection> _connections = {};

  /// The open connections, by path id.
  final Map<String, _Connection> _paths = {};

  Timer? _sweep;

  bool _disposed = false;

  void _checkNotDisposed() {
    if (_disposed) throw StateError('the carrier is disposed');
  }

  /// Opens a connection to [peerHex] with this side's channel, makes the
  /// offer and returns the card cut from it, as text. A standing connection
  /// or pending card to [peerHex] is closed first, and its close is not
  /// reported.
  ///
  /// Throws [StateError] after [dispose], when the carrier is disposed while
  /// the connection is made, or when the connection is closed or replaced
  /// while its offer gathers; [FormatException] when the offer yields no
  /// card.
  Future<String> makeCard(String peerHex) async {
    _checkNotDisposed();
    await _end(_connections[peerHex]);
    _checkNotDisposed();
    final peer = await _engine.createPeer(stunUrls: _stunUrls());
    // A card made for the same peer while this one waited for its peer.
    await _end(_connections[peerHex]);
    // Disposed while the peer was made: [dispose] did not see it.
    if (_disposed) {
      await peer.close();
      _checkNotDisposed();
    }
    final connection =
        _Connection(peerHex, peer, peer.openChannel(channelLabel));
    _connections[peerHex] = connection;
    _watch(connection);
    final String card;
    try {
      final offer = await peer.createOfferAndGather(limit: gatherLimit);
      if (connection.ended) {
        throw StateError('the connection to $peerHex ended while its offer '
            'gathered');
      }
      card = WebRtcCard.cut(offer).encode();
      connection.offerSdp = offer;
    } on Object {
      await _end(connection);
      rethrow;
    }
    connection.cardMadeAt = _now();
    _updateSweep();
    return card;
  }

  /// Answers the pending card to [peerHex] with [card], the peer's.
  ///
  /// Throws [StateError] after [dispose], when no card to [peerHex] is
  /// pending, or when the engine fails otherwise, the connection then ended;
  /// and [FormatException] when [card] is not a card or the engine rejects
  /// the answer made from it, the pending connection then left as it was,
  /// so that the right card can still complete it.
  Future<void> complete(String peerHex, String card) async {
    _checkNotDisposed();
    final connection = _connections[peerHex];
    final offer = connection?.offerSdp;
    if (connection == null || offer == null || connection.answered) {
      throw StateError('no card to $peerHex is pending');
    }
    final answer = WebRtcCard.decode(card).answerSdp(
      localOfferSdp: offer,
      remoteIsDtlsClient: peerHex.compareTo(ownPubkeyHex) < 0,
    );
    connection.answered = true;
    _updateSweep();
    try {
      await connection.peer.applyAnswer(answer);
    } on FormatException {
      // Rejected, the connection as it was: still pending, unless it ended
      // meanwhile.
      connection.answered = false;
      _updateSweep();
      rethrow;
    } on Object {
      await _end(connection);
      rethrow;
    }
  }

  void _watch(_Connection connection) {
    connection.subscriptions
      ..add(connection.peer.states.listen((state) {
        if (state == WebRtcPeerState.failed ||
            state == WebRtcPeerState.closed) {
          _lost(connection);
        }
      }))
      ..add(connection.peer.incomingChannels.listen((channel) {
        if (connection.theirs != null) {
          channel.close();
          return;
        }
        connection.theirs = channel;
        channel.closed.then((_) => _lost(connection));
        unawaited(_open(connection));
      }));
    connection.own.opened.then((_) {
      connection.ownOpened = true;
      unawaited(_open(connection));
    });
    connection.own.closed.then((_) => _lost(connection));
  }

  /// Opens the path once this side's channel is open and the peer's channel
  /// has come, keyed by the selected pair.
  Future<void> _open(_Connection connection) async {
    final theirs = connection.theirs;
    if (connection.ended ||
        connection.opening ||
        !connection.ownOpened ||
        theirs == null) {
      return;
    }
    connection.opening = true;
    WebRtcSelectedPair? pair;
    try {
      pair = await connection.peer.selectedPair();
    } on Object {
      // The engine must not throw here; if it does, the pair is unknown.
      pair = null;
    }
    if (connection.ended) return;
    final lan = pair != null && _isLan(pair);
    final transport = lan ? PeerTransport.lan : PeerTransport.wan;
    final pathId = '${transport.name}/${connection.peerHex}';
    connection.pathId = pathId;
    _paths[pathId] = connection;
    connection.subscriptions
        .add(theirs.messages.listen((data) => onData?.call(pathId, data)));
    onOpened?.call(pathId);
  }

  /// A connection ended by the remote or by a failure.
  void _lost(_Connection connection) {
    if (connection.ended) return;
    final pathId = connection.pathId;
    unawaited(_end(connection));
    if (pathId != null) onClosed?.call(pathId);
  }

  /// Ends [connection] without a report; a connection already ended is left
  /// alone.
  Future<void> _end(_Connection? connection) async {
    if (connection == null || connection.ended) return;
    connection.ended = true;
    if (_connections[connection.peerHex] == connection) {
      _connections.remove(connection.peerHex);
    }
    final pathId = connection.pathId;
    if (pathId != null && _paths[pathId] == connection) _paths.remove(pathId);
    _updateSweep();
    for (final subscription in connection.subscriptions) {
      unawaited(subscription.cancel());
    }
    await connection.peer.close();
  }

  /// Runs the sweep while a card is pending, and only then.
  void _updateSweep() {
    if (!_disposed && _connections.values.any((c) => c.pending)) {
      _sweep ??= Timer.periodic(sweepInterval, (_) => debugSweepPending());
    } else {
      _sweep?.cancel();
      _sweep = null;
    }
  }

  /// Closes every connection whose card is older than [cardLifetime] and
  /// whose peer's card never came; [sweepInterval]'s timer calls it.
  @visibleForTesting
  void debugSweepPending() {
    final cutoff = _now().subtract(cardLifetime);
    for (final connection in _connections.values.toList()) {
      if (connection.pending && connection.cardMadeAt!.isBefore(cutoff)) {
        unawaited(_end(connection));
      }
    }
  }

  /// Whether the sweep's timer runs.
  @visibleForTesting
  bool get debugSweepScheduled => _sweep != null;

  bool hasPath(String pathId) => _paths.containsKey(pathId);

  /// Whether a connection to [peerHex] stands at any stage: a pending card,
  /// an answered connection not yet open, or an open one.  The re-signal
  /// rings a peer only while none does (GNA Implementation Notes, "The
  /// re-signal").
  bool hasConnection(String peerHex) => _connections.containsKey(peerHex);

  /// Whether a card of this side's toward [peerHex] waits for the peer's.
  bool isPending(String peerHex) => _connections[peerHex]?.pending ?? false;

  /// Sends one packet to [pathId]; false when no such connection is open
  /// or the packet exceeds the message budget.
  Future<bool> sendToPeer(String pathId, Uint8List data) async {
    final connection = _paths[pathId];
    if (connection == null || data.length > GrassrootsPacket.maxIpPacketBytes) {
      return false;
    }
    return connection.own.send(data);
  }

  /// Ends the connection [pathId]; [onClosed] is not called for it.
  Future<void> close(String pathId) => _end(_paths[pathId]);

  /// Ends the connection to [peerHex] whatever its stage, a pending card, an
  /// answered connection not yet open, or an open one; [onClosed] is not
  /// called for it.
  Future<void> closePeer(String peerHex) => _end(_connections[peerHex]);

  /// Ends every connection; [makeCard] and [complete] throw [StateError]
  /// from now on.
  Future<void> dispose() async {
    _disposed = true;
    for (final connection in _connections.values.toList()) {
      await _end(connection);
    }
    _sweep?.cancel();
    _sweep = null;
  }
}

class _Connection {
  final String peerHex;
  final WebRtcPeer peer;

  /// This side's channel, on which it sends.
  final WebRtcChannel own;

  /// The peer's channel, on which this side receives; null until it comes.
  WebRtcChannel? theirs;

  /// The offer, once gathered; the card was cut from it.
  String? offerSdp;
  DateTime? cardMadeAt;
  bool answered = false;
  bool ownOpened = false;
  bool opening = false;
  bool ended = false;

  /// The path id, fixed when the connection opens.
  String? pathId;

  final List<StreamSubscription<Object?>> subscriptions = [];

  _Connection(this.peerHex, this.peer, this.own);

  /// A card was made and the peer's card has not come.
  bool get pending => offerSdp != null && !answered && !ended;
}
