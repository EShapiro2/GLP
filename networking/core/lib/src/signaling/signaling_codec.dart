import 'dart:convert';
import 'dart:typed_data';

/// Signaling message types between an agent's layer and a rendezvous
/// server's: the address the server observes the agent at (spec
/// §Connectivity and Address), and the re-signal of a browser's lost WebRTC
/// path (GNA Section 4.2, "Re-signalling a browser's path"; Implementation
/// Notes, "The re-signal"; decision 51).
///
/// These ride inside [GrassrootsPacket] payloads with [PacketType.signaling],
/// inside the session.
///
/// Wire byte values are stable; gaps reflect retired message types
/// (ADDR_QUERY/ADDR_RESPONSE/PUNCH_REQUEST; RV_LIST/FRIEND_LIST at 0x0a/0x0b,
/// with friend-driven signaling, the layer holding no social graph; and
/// PUNCH_INITIATE, PUNCH_READY, RECONNECT and AVAILABLE at 0x05, 0x06, 0x08
/// and 0x09, the transport's reconnection protocol, retired 2026-10-13 for
/// the GLP rendezvous agent, GNA §4.2 and §6; REGISTER_INVITE,
/// REDEEM_INVITE, INVITE_REDEEMED and INVITE_REDEEMED_ACK at 0x0c to 0x0f,
/// the WAN cold-call invite, retired 2026-10-15, the layer having no invite,
/// GNA §4.4).  The re-signal's four kinds take fresh values, 0x10 to 0x13.
enum SignalingType {
  /// "Your actual public address is ip:port" — rendezvous server → agent
  /// (STUN-equivalent reflection, on the session coming up)
  addrReflect(0x07),

  /// A ring: from a browser to its server, naming the peer it rings; from
  /// the server to that peer, naming the browser.
  webRtcRing(0x10),

  /// The server holds no session with the peer a ring or a card names.
  webRtcAbsent(0x11),

  /// The server refuses to pass a ring or a card: the ringer is no browser,
  /// a browser rings a browser with the smaller key, or neither party of a
  /// card is a browser.
  webRtcRefused(0x12),

  /// A piece of a WebRTC card: from a client to its server, naming the party
  /// it is for; from the server to that party, naming the one it comes from.
  webRtcCard(0x13);

  final int value;
  const SignalingType(this.value);

  static SignalingType fromValue(int value) {
    return SignalingType.values.firstWhere(
      (t) => t.value == value,
      orElse: () => throw ArgumentError(
        'Unknown signaling type: 0x${value.toRadixString(16)}',
      ),
    );
  }
}

// ===== Message classes =====

/// Base class for decoded signaling messages.
sealed class SignalingMessage {
  SignalingType get type;
}

/// A rendezvous server reflects the agent's observed public address: the
/// source address of the agent's packets, NAT-translated, with the external
/// port (spec §Connectivity and Address).
class AddrReflectMessage extends SignalingMessage {
  @override
  SignalingType get type => SignalingType.addrReflect;

  /// The agent's observed public IP address.
  final String ip;

  /// The agent's observed public UDP port.
  final int port;

  AddrReflectMessage({required this.ip, required this.port});

  @override
  String toString() => 'AddrReflect($ip:$port)';
}

/// A message of the re-signal, each naming one party by its 32-byte key:
/// toward the server the other party, from the server the party it comes
/// from or concerns.
sealed class ResignalMessage extends SignalingMessage {
  /// The key the message names.
  Uint8List get key;
}

/// A ring ([SignalingType.webRtcRing]).
class WebRtcRingMessage extends ResignalMessage {
  @override
  SignalingType get type => SignalingType.webRtcRing;

  @override
  final Uint8List key;

  WebRtcRingMessage(this.key);

  @override
  String toString() => 'WebRtcRing(${_short(key)})';
}

/// The server holds no session with [key] ([SignalingType.webRtcAbsent]).
class WebRtcAbsentMessage extends ResignalMessage {
  @override
  SignalingType get type => SignalingType.webRtcAbsent;

  @override
  final Uint8List key;

  WebRtcAbsentMessage(this.key);

  @override
  String toString() => 'WebRtcAbsent(${_short(key)})';
}

/// The server refuses to pass a ring or a card toward [key]
/// ([SignalingType.webRtcRefused]).
class WebRtcRefusedMessage extends ResignalMessage {
  @override
  SignalingType get type => SignalingType.webRtcRefused;

  @override
  final Uint8List key;

  WebRtcRefusedMessage(this.key);

  @override
  String toString() => 'WebRtcRefused(${_short(key)})';
}

/// A piece of a card ([SignalingType.webRtcCard]): its [index] among
/// [count] pieces, and its text.
class WebRtcCardMessage extends ResignalMessage {
  @override
  SignalingType get type => SignalingType.webRtcCard;

  @override
  final Uint8List key;

  /// This piece's place, from 0.
  final int index;

  /// How many pieces the card has, from 1 to [maxPieces].
  final int count;

  /// This piece of the card's text.
  final String piece;

  /// The longest piece, in bytes: a card piece and its header within one
  /// packet's budget.
  static const int maxPieceLength = 768;

  /// The most pieces of a card: a card of up to 4096 characters
  /// (`WebRtcCard.maxEncodedLength`) in pieces of [maxPieceLength].
  static const int maxPieces = 6;

  /// The longest card that can be cut into pieces.
  static const int maxCardLength = maxPieceLength * maxPieces;

  WebRtcCardMessage({
    required this.key,
    required this.index,
    required this.count,
    required this.piece,
  }) {
    _checkKey(key);
    if (count < 1 || count > maxPieces) {
      throw ArgumentError.value(count, 'count', 'not from 1 to $maxPieces');
    }
    if (index < 0 || index >= count) {
      throw ArgumentError.value(index, 'index', 'not below the count $count');
    }
    if (piece.isEmpty || utf8.encode(piece).length > maxPieceLength) {
      throw ArgumentError.value(
          piece.length, 'piece', 'empty, or above $maxPieceLength bytes');
    }
  }

  /// [card] cut into pieces for [key], in order.  Throws [ArgumentError] on
  /// an empty card or one longer than [maxCardLength] bytes.
  static List<WebRtcCardMessage> cut(Uint8List key, String card) {
    final bytes = utf8.encode(card);
    if (bytes.isEmpty || bytes.length > maxCardLength) {
      throw ArgumentError.value(
          bytes.length, 'card', 'empty, or above $maxCardLength bytes');
    }
    if (bytes.length != card.length) {
      throw ArgumentError.value(card, 'card', 'not ASCII');
    }
    final count = (card.length + maxPieceLength - 1) ~/ maxPieceLength;
    return [
      for (var i = 0; i < count; i++)
        WebRtcCardMessage(
          key: key,
          index: i,
          count: count,
          piece: card.substring(i * maxPieceLength,
              (i + 1) * maxPieceLength < card.length
                  ? (i + 1) * maxPieceLength
                  : card.length),
        ),
    ];
  }

  /// The same piece naming [other] in place of [key]: what the server passes
  /// on.
  WebRtcCardMessage naming(Uint8List other) =>
      WebRtcCardMessage(key: other, index: index, count: count, piece: piece);

  @override
  String toString() => 'WebRtcCard(${_short(key)}, $index/$count)';
}

/// The pieces of the cards arriving from each sender, put together by the
/// sender's key: a piece of index 0 starts that sender's card afresh, and a
/// piece that does not fit the card being put together (another count, a
/// place already filled, or no card started) is dropped.
class WebRtcCardPieces {
  final Map<String, List<String?>> _cards = {};

  /// Adds [message], from the party [fromHex]; the whole card once its last
  /// piece is in, else null.
  String? add(String fromHex, WebRtcCardMessage message) {
    if (message.index == 0) {
      _cards[fromHex] = List<String?>.filled(message.count, null);
    }
    final pieces = _cards[fromHex];
    if (pieces == null ||
        pieces.length != message.count ||
        pieces[message.index] != null) {
      return null;
    }
    pieces[message.index] = message.piece;
    if (pieces.contains(null)) return null;
    _cards.remove(fromHex);
    return pieces.join();
  }
}

// ===== Codec =====

/// Binary encoder/decoder for signaling messages.
///
/// Wire formats:
///
/// ```
/// ADDR_REFLECT   : type(1) + ipLen(2) + ipBytes + port(2)
/// WEBRTC_RING    : type(1) + key(32)
/// WEBRTC_ABSENT  : type(1) + key(32)
/// WEBRTC_REFUSED : type(1) + key(32)
/// WEBRTC_CARD    : type(1) + key(32) + index(1) + count(1) + piece (ASCII,
///                  1 to 768 bytes)
/// ```
class SignalingCodec {
  const SignalingCodec();

  // ===== Encoding =====

  Uint8List encode(SignalingMessage msg) {
    return switch (msg) {
      AddrReflectMessage() => _encodeAddrReflect(msg),
      WebRtcRingMessage() => _encodeKeyed(msg),
      WebRtcAbsentMessage() => _encodeKeyed(msg),
      WebRtcRefusedMessage() => _encodeKeyed(msg),
      WebRtcCardMessage() => _encodeCard(msg),
    };
  }

  Uint8List _encodeAddrReflect(AddrReflectMessage msg) {
    final ipBytes = Uint8List.fromList(msg.ip.codeUnits);
    final buffer = BytesBuilder();
    buffer.addByte(SignalingType.addrReflect.value);
    _writeUint16(buffer, ipBytes.length);
    buffer.add(ipBytes);
    _writeUint16(buffer, msg.port);
    return buffer.toBytes();
  }

  Uint8List _encodeKeyed(ResignalMessage msg) {
    _checkKey(msg.key);
    return (BytesBuilder()
          ..addByte(msg.type.value)
          ..add(msg.key))
        .toBytes();
  }

  Uint8List _encodeCard(WebRtcCardMessage msg) => (BytesBuilder()
        ..addByte(SignalingType.webRtcCard.value)
        ..add(msg.key)
        ..addByte(msg.index)
        ..addByte(msg.count)
        ..add(ascii.encode(msg.piece)))
      .toBytes();

  // ===== Decoding =====

  /// Decode a signaling payload into a [SignalingMessage].
  ///
  /// Throws [FormatException] if the payload is malformed, and
  /// [ArgumentError] on an unknown type.
  SignalingMessage decode(Uint8List data) {
    if (data.isEmpty) {
      throw const FormatException('Empty signaling payload');
    }

    final type = SignalingType.fromValue(data[0]);
    final payload = Uint8List.sublistView(data, 1);

    return switch (type) {
      SignalingType.addrReflect => _decodeAddrReflect(payload),
      SignalingType.webRtcRing => WebRtcRingMessage(_decodeKeyOnly(payload)),
      SignalingType.webRtcAbsent =>
        WebRtcAbsentMessage(_decodeKeyOnly(payload)),
      SignalingType.webRtcRefused =>
        WebRtcRefusedMessage(_decodeKeyOnly(payload)),
      SignalingType.webRtcCard => _decodeCard(payload),
    };
  }

  AddrReflectMessage _decodeAddrReflect(Uint8List data) {
    var offset = 0;
    final ipLen = _readUint16(data, offset);
    offset += 2;
    final ip = String.fromCharCodes(data.sublist(offset, offset + ipLen));
    offset += ipLen;
    final port = _readUint16(data, offset);
    return AddrReflectMessage(ip: ip, port: port);
  }

  Uint8List _decodeKeyOnly(Uint8List data) {
    if (data.length != 32) {
      throw FormatException(
          'a re-signal message carries a 32-byte key and nothing else, '
          'not ${data.length} bytes');
    }
    return Uint8List.fromList(data);
  }

  WebRtcCardMessage _decodeCard(Uint8List data) {
    if (data.length < 35) {
      throw FormatException('a card piece of ${data.length} bytes is short');
    }
    final String piece;
    try {
      piece = ascii.decode(data.sublist(34));
    } on FormatException {
      throw const FormatException('a card piece is not ASCII');
    }
    try {
      return WebRtcCardMessage(
        key: Uint8List.fromList(data.sublist(0, 32)),
        index: data[32],
        count: data[33],
        piece: piece,
      );
    } on ArgumentError catch (e) {
      throw FormatException('a malformed card piece: ${e.message}');
    }
  }

  // ===== Helpers =====

  void _writeUint16(BytesBuilder buffer, int value) {
    buffer.addByte((value >> 8) & 0xFF);
    buffer.addByte(value & 0xFF);
  }

  int _readUint16(Uint8List data, int offset) {
    return (data[offset] << 8) | data[offset + 1];
  }
}

void _checkKey(Uint8List key) {
  if (key.length != 32) {
    throw ArgumentError.value(key.length, 'key', 'not 32 bytes');
  }
}

String _short(Uint8List key) => key
    .take(4)
    .map((b) => b.toRadixString(16).padLeft(2, '0'))
    .join();
