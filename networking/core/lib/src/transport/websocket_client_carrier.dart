import 'dart:async';
import 'dart:typed_data';

import 'package:web_socket_channel/web_socket_channel.dart';

import '../models/packet.dart';
import '../models/peer.dart';

/// The browser's carrier to its rendezvous servers (WebRTC transport design,
/// Section 3): the layer session of a browser runs over a WebSocket to each
/// server, because a browser cannot send UDP. The counterpart of
/// [WebSocketServerCarrier].
///
/// This file imports nothing from the VM-only io library, so it compiles for
/// the browser too.
///
/// One binary frame carries one Grassroots packet, within the same budget as
/// a UDP datagram ([GrassrootsPacket.maxIpPacketBytes]). The connection is
/// keyed by the server's path id `wan/<serverPubkeyHex>`, the id the session
/// manager reads; the client knows the server's identity before it dials, so
/// no temp id exists here.
class WebSocketClientCarrier {
  /// A frame of a connection, by path id.
  void Function(String peerId, Uint8List data)? onData;

  /// A connection ended by the remote or by a failure; not reported for an
  /// end this side asked for with [close] or [dispose].
  void Function(String peerId)? onClosed;

  final Map<String, _Connection> _connections = {};

  /// How long a dial waits for the connection to open: a network that drops
  /// what is sent to an address refuses nothing, and the server's next address
  /// is tried only once this dial has ended.
  static const Duration connectTimeout = Duration(seconds: 10);

  /// Dials [url] and keys the connection `wan/<pubkeyHex>`; false when the
  /// server cannot be reached, a certificate that does not name the host of
  /// [url] included, or does not answer within [connectTimeout]. A second
  /// connect to the same server replaces the first.
  Future<bool> connect(String pubkeyHex, Uri url) async {
    final id = '${PeerTransport.wan.name}/$pubkeyHex';
    final WebSocketChannel channel;
    try {
      channel = WebSocketChannel.connect(url);
    } on Object {
      return false;
    }
    try {
      await channel.ready.timeout(connectTimeout);
    } on Object {
      // Not awaited: a connection that never opened never reports its close.
      channel.sink.close().ignore();
      return false;
    }
    final previous = _connections.remove(id);
    final connection = _Connection(channel);
    _connections[id] = connection;
    if (previous != null) {
      await previous.subscription?.cancel();
      await previous.channel.sink.close();
    }
    connection.subscription = channel.stream.listen(
      (message) {
        if (message is! List<int>) return;
        onData?.call(id, Uint8List.fromList(message));
      },
      onDone: () => _handleClosed(id, connection),
      onError: (_) => _handleClosed(id, connection),
      cancelOnError: true,
    );
    return true;
  }

  void _handleClosed(String id, _Connection connection) {
    // A connection replaced by a later connect is not the path any more.
    if (_connections[id] != connection) return;
    _connections.remove(id);
    onClosed?.call(id);
  }

  /// Sends one packet to [peerId]; false when no such connection stands or
  /// the packet exceeds the frame budget.
  Future<bool> sendToPeer(String peerId, Uint8List data) async {
    final connection = _connections[peerId];
    if (connection == null ||
        data.length > GrassrootsPacket.maxIpPacketBytes) {
      return false;
    }
    try {
      connection.channel.sink.add(data);
      return true;
    } on Object {
      return false;
    }
  }

  bool hasPath(String peerId) => _connections.containsKey(peerId);

  /// Ends the connection [peerId]; [onClosed] is not called for it.
  Future<void> close(String peerId) async {
    final connection = _connections.remove(peerId);
    if (connection == null) return;
    await connection.subscription?.cancel();
    await connection.channel.sink.close();
  }

  /// Ends every connection.
  Future<void> dispose() async {
    for (final id in _connections.keys.toList()) {
      await close(id);
    }
  }
}

class _Connection {
  final WebSocketChannel channel;
  StreamSubscription<dynamic>? subscription;

  _Connection(this.channel);
}
