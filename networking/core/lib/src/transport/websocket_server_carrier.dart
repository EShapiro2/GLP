import 'dart:async';
import 'dart:io';
import 'dart:typed_data';

import '../models/packet.dart';
import '../models/peer.dart';
import 'udp_transport_service.dart';

/// The rendezvous server's carrier for browsers (WebRTC transport design,
/// Section 3): a browser holds its layer session with the rendezvous server
/// over a WebSocket, because it cannot send UDP. TLS is terminated by the
/// reverse proxy in front, so this carrier listens plain, on loopback.
///
/// One binary frame carries one Grassroots packet, sized within the same
/// budget as a UDP datagram ([UdpTransportService.maxDatagramBytes]); the
/// session above does the encryption, so frames are opaque here. The first
/// frame of a connection must be an ANNOUNCE or a Noise handshake, the two
/// packets an unidentified UDP source may open with. A connection is keyed by
/// a temp id `ws:<n>` until [mapIncomingConnectionToPubkey] identifies it
/// under the `wan/<pubkeyHex>` path id the session manager reads.
///
/// A frame over the budget is refused by dart:io's frame parser from its
/// declared length, before it is assembled, and no compression is negotiated,
/// so a small frame cannot inflate into a large one.  Known limitation: the
/// cap is per frame, not per message; a message sent as many continuation
/// frames still accumulates until its final frame, bounded only by
/// [tempExpiry] on an unidentified connection.
class WebSocketServerCarrier {
  final int port;

  /// The only URL path upgraded; any other is answered 404.
  final String path;

  /// How long a connection may stay unidentified before it is closed.
  final Duration tempExpiry;

  WebSocketServerCarrier({
    required this.port,
    this.path = '/rv',
    this.tempExpiry = const Duration(minutes: 2),
  });

  /// A frame of a connection, by temp or identified id.
  void Function(String peerId, Uint8List data)? onData;

  /// A connection ended, reported under the id it held at that moment.
  void Function(String peerId)? onClosed;

  HttpServer? _server;
  int _connectionCount = 0;

  /// Peer id (temp `ws:<n>` until identified, then the path id) → connection.
  final Map<String, _Connection> _connections = {};

  /// Binds loopback; false when the bind fails.
  Future<bool> start() async {
    try {
      final server = await HttpServer.bind(InternetAddress.loopbackIPv4, port);
      _server = server;
      server.listen(_handleRequest);
      return true;
    } on SocketException {
      return false;
    }
  }

  int? get boundPort => _server?.port;

  /// Closes the listener and every connection.
  Future<void> stop() async {
    final server = _server;
    _server = null;
    await server?.close(force: true);
    for (final connection in _connections.values.toSet()) {
      connection.expiry?.cancel();
      await connection.socket.close();
    }
    _connections.clear();
  }

  Future<void> _handleRequest(HttpRequest request) async {
    if (request.uri.path != path ||
        !WebSocketTransformer.isUpgradeRequest(request)) {
      request.response.statusCode = HttpStatus.notFound;
      await request.response.close();
      return;
    }
    final WebSocket socket;
    try {
      socket = await WebSocketTransformer.upgrade(
        request,
        compression: CompressionOptions.compressionOff,
        maxPayloadLength: UdpTransportService.maxDatagramBytes,
      );
    } on Object {
      return;
    }
    final id = 'ws:${++_connectionCount}';
    final connection = _Connection(socket, id);
    _connections[id] = connection;
    connection.expiry =
        Timer(tempExpiry, () => socket.close(WebSocketStatus.policyViolation));
    socket.listen(
      (message) => _handleFrame(connection, message),
      onDone: () => _handleClosed(connection),
      onError: (_) {},
      cancelOnError: true,
    );
  }

  void _handleFrame(_Connection connection, Object? message) {
    if (message is! List<int> ||
        message.isEmpty ||
        message.length > UdpTransportService.maxDatagramBytes) {
      connection.socket.close(WebSocketStatus.policyViolation);
      return;
    }
    final bytes = Uint8List.fromList(message);
    if (!connection.opened) {
      if (bytes[0] != PacketType.announce.value &&
          bytes[0] != PacketType.noiseHandshake.value) {
        connection.socket.close(WebSocketStatus.policyViolation);
        return;
      }
      connection.opened = true;
    }
    onData?.call(connection.id, bytes);
  }

  void _handleClosed(_Connection connection) {
    connection.expiry?.cancel();
    // A connection replaced by a reconnect under its identity is not the
    // path any more; its close is not the path's.
    if (_connections[connection.id] != connection) return;
    _connections.remove(connection.id);
    onClosed?.call(connection.id);
  }

  /// Sends one packet to [peerId]; false when no such connection stands or
  /// the packet exceeds the frame budget.
  Future<bool> sendToPeer(String peerId, Uint8List data) async {
    final connection = _connections[peerId];
    if (connection == null ||
        data.length > UdpTransportService.maxDatagramBytes) {
      return false;
    }
    try {
      connection.socket.add(data);
      return true;
    } on StateError {
      return false;
    }
  }

  bool hasPath(String peerId) => _connections.containsKey(peerId);

  /// Ends the connection [peerId]: the layer above ended its session, and
  /// has reported that itself, so [onClosed] is not called for it.
  Future<void> close(String peerId) async {
    final connection = _connections.remove(peerId);
    if (connection == null) return;
    connection.expiry?.cancel();
    connection.expiry = null;
    await connection.socket.close(WebSocketStatus.normalClosure);
  }

  /// Key the connection [peerId] by `wan/<pubkeyHex>`, the id the session
  /// manager reads, and return it; the temp id stops resolving. Returns
  /// [peerId] itself when it names no connection.
  String mapIncomingConnectionToPubkey(String peerId, String pubkeyHex) {
    final connection = _connections[peerId];
    if (connection == null) return peerId;
    final id = UdpTransportService.pathId(PeerTransport.wan, pubkeyHex);
    if (id == peerId) return id;
    _connections.remove(peerId);
    // A reconnect under the same identity replaces the earlier connection.
    final previous = _connections[id];
    _connections[id] = connection;
    connection.id = id;
    connection.expiry?.cancel();
    connection.expiry = null;
    if (previous != null && previous != connection) {
      previous.expiry?.cancel();
      previous.socket.close(WebSocketStatus.normalClosure);
    }
    return id;
  }
}

class _Connection {
  final WebSocket socket;
  String id;
  bool opened = false;
  Timer? expiry;

  _Connection(this.socket, this.id);
}
