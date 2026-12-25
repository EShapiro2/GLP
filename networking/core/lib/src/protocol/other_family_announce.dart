import 'dart:async';
import 'dart:typed_data';

import '../models/packet.dart';
import '../models/peer.dart';
import '../session/noise_session_manager.dart';

/// How a rendezvous server learns the address of an agent in the IP family
/// its session with the agent does not run over (GNA §4.3, "Observed
/// address").
///
/// A pair holds one session per underlay, on one path, so the server
/// observes the agent at the address of one family.  The agent therefore
/// sends the server, from its socket of the other family, an ANNOUNCE sealed
/// under that same session, and the server observes the address it comes
/// from.  It opens no path and no session, and moves none.
///
/// The session it is sealed under is named by its handshake hash, since no
/// path names it.  The hash is no secret, being made of public keys and of
/// what the handshake put on the wire, and only finds the session: what
/// authenticates the packet is that the session opens it, which it does
/// once, so that a packet recorded and sent again from elsewhere is refused.
class OtherFamilyAnnounce {
  OtherFamilyAnnounce({required this.handshakeHash, required this.sealed});

  /// [announce] sealed under the session with [server] on [transport], or
  /// null where none stands.
  static Future<OtherFamilyAnnounce?> seal(
    GrassrootsPacket announce, {
    required NoiseSessionManager sessions,
    required PeerTransport transport,
    required Uint8List server,
  }) async {
    final hash = sessions.handshakeHashFor(transport, server);
    if (hash == null) return null;
    return OtherFamilyAnnounce(
      handshakeHash: hash,
      sealed: await sessions.encryptPacket(announce,
          transport: transport, remotePubkey: server),
    );
  }

  /// The handshake hash of the session [sealed] is sealed under.
  final Uint8List handshakeHash;

  /// The session's ANNOUNCE, a [PacketType.secureAnnounce].
  final GrassrootsPacket sealed;

  static const int _hashLength = 32;

  /// The datagram: a [PacketType.otherFamilyAnnounce] whose payload is the
  /// hash and then [sealed]'s payload.
  Uint8List serialize() => GrassrootsPacket(
        type: PacketType.otherFamilyAnnounce,
        payload: Uint8List.fromList([...handshakeHash, ...sealed.payload]),
      ).serialize();

  /// The announce the datagram [data] is, or null where it is none.
  static OtherFamilyAnnounce? tryParse(Uint8List data) {
    final GrassrootsPacket packet;
    try {
      packet = GrassrootsPacket.deserialize(data);
    } on Object {
      return null;
    }
    if (packet.type != PacketType.otherFamilyAnnounce ||
        packet.payload.length < _hashLength) {
      return null;
    }
    return OtherFamilyAnnounce(
      handshakeHash: packet.payload.sublist(0, _hashLength),
      sealed: GrassrootsPacket(
        type: PacketType.secureAnnounce,
        payload: packet.payload.sublist(_hashLength),
      ),
    );
  }
}

/// Repeats an agent's first announce from the other family to a rendezvous
/// server until the server answers it with the address it observed, so that
/// one lost on the way does not wait for the next heartbeat, which sends one
/// more each time.  At the intervals of a handshake's first message (GNA
/// Implementation Notes, "The handshake").
class OtherFamilyAnnounceRetries {
  OtherFamilyAnnounceRetries(this._send);

  /// Sends one announce to the server holding a key; false where there is
  /// none to send, the session gone or the agent of one family.
  final Future<bool> Function(Uint8List server) _send;

  static const List<Duration> _intervals = [
    Duration(milliseconds: 800),
    Duration(milliseconds: 1200),
    Duration(milliseconds: 2400),
  ];

  final Map<String, Timer> _next = {};

  /// Send to [server] now, and again until it answers.
  void start(Uint8List server) {
    stop(server);
    unawaited(_attempt(server, 0));
  }

  Future<void> _attempt(Uint8List server, int attempt) async {
    // The timer stands before the send is awaited, so that an answer, or the
    // layer's stop, that comes meanwhile ends it.
    final Timer? next;
    if (attempt < _intervals.length) {
      next = _next[_key(server)] = Timer(_intervals[attempt], () {
        _next.remove(_key(server));
        unawaited(_attempt(server, attempt + 1));
      });
    } else {
      next = null;
    }
    if (await _send(server)) return;
    if (next != null && identical(_next[_key(server)], next)) stop(server);
  }

  /// Whether [server] has not answered and is to be sent another.
  bool isPending(Uint8List server) => _next.containsKey(_key(server));

  /// [server] answered, or is to be announced to no more.
  void stop(Uint8List server) => _next.remove(_key(server))?.cancel();

  void stopAll() {
    for (final timer in _next.values) {
      timer.cancel();
    }
    _next.clear();
  }

  static String _key(Uint8List server) => String.fromCharCodes(server);
}
