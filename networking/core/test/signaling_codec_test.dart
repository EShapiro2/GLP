import 'dart:typed_data';

import 'package:test/test.dart';

import 'package:grassroots_networking_core/src/signaling/signaling_codec.dart';

/// The signaling codec: what an agent's layer and a rendezvous server's
/// exchange --- the reflected address, and the re-signal of a browser's lost
/// WebRTC path --- and nothing else.  The retired
/// message types stay retired on the wire: the friend-driven RV_LIST and
/// FRIEND_LIST (carried over from the Flutter package's signaling test); the
/// transport's reconnection protocol, PUNCH_INITIATE, PUNCH_READY, RECONNECT
/// and AVAILABLE, retired 2026-10-13 for the GLP rendezvous agent (GNA §4.2,
/// §6); and the WAN cold-call invite, REGISTER_INVITE, REDEEM_INVITE,
/// INVITE_REDEEMED and INVITE_REDEEMED_ACK, retired 2026-10-15, the layer
/// having no invite (GNA §4.4).  The re-signal of a browser's lost WebRTC path
/// takes fresh bytes, 0x10 to 0x13 (decision 51).
void main() {
  const codec = SignalingCodec();

  test('ADDR_REFLECT round-trips', () {
    final decoded =
        codec.decode(codec.encode(AddrReflectMessage(ip: '2400::12', port: 60123)));
    expect(decoded, isA<AddrReflectMessage>());
    final reflect = decoded as AddrReflectMessage;
    expect(reflect.ip, '2400::12');
    expect(reflect.port, 60123);
  });

  for (final (name, byte) in [
    ('PUNCH_INITIATE', 0x05),
    ('PUNCH_READY', 0x06),
    ('RECONNECT', 0x08),
    ('AVAILABLE', 0x09),
    ('RV_LIST', 0x0a),
    ('FRIEND_LIST', 0x0b),
    ('REGISTER_INVITE', 0x0c),
    ('REDEEM_INVITE', 0x0d),
    ('INVITE_REDEEMED', 0x0e),
    ('INVITE_REDEEMED_ACK', 0x0f),
  ]) {
    test('rejects the retired $name wire byte '
        '(0x${byte.toRadixString(16).padLeft(2, '0')})', () {
      expect(
        () => codec.decode(Uint8List.fromList([byte, ...List.filled(64, 0)])),
        throwsArgumentError,
      );
    });
  }

  // The re-signal of a browser's lost WebRTC path (GNA Section 4.2,
  // "Re-signalling a browser's path"; Implementation Notes, "The re-signal";
  // decision 51): four kinds at 0x10 to 0x13, each opening with a 32-byte
  // key.
  group('the re-signal', () {
    final key = Uint8List.fromList(List.generate(32, (i) => i + 1));

    for (final (name, byte, make) in [
      ('WEBRTC_RING', 0x10, WebRtcRingMessage.new),
      ('WEBRTC_ABSENT', 0x11, WebRtcAbsentMessage.new),
      ('WEBRTC_REFUSED', 0x12, WebRtcRefusedMessage.new),
    ]) {
      test('$name is its byte and the key, and round-trips', () {
        final bytes = codec.encode(make(key));
        expect(bytes, [byte, ...key]);
        final decoded = codec.decode(bytes) as ResignalMessage;
        expect(decoded.type.value, byte);
        expect(decoded.key, key);
      });

      test('$name with a key of another length is malformed', () {
        expect(() => codec.decode(Uint8List.fromList([byte, ...key, 0])),
            throwsFormatException);
        expect(() => codec.decode(Uint8List.fromList([byte, ...key.take(31)])),
            throwsFormatException);
      });
    }

    test('WEBRTC_CARD carries the key, the index, the count and the piece',
        () {
      final piece = WebRtcCardMessage(key: key, index: 1, count: 2, piece: 'ab');
      final bytes = codec.encode(piece);
      expect(bytes, [0x13, ...key, 1, 2, 0x61, 0x62]);
      final decoded = codec.decode(bytes) as WebRtcCardMessage;
      expect(decoded.key, key);
      expect((decoded.index, decoded.count, decoded.piece), (1, 2, 'ab'));
    });

    test('a card piece with an index not below its count, a count above 6, '
        'or no text is malformed', () {
      for (final tail in [
        [2, 2, 0x61],
        [0, 7, 0x61],
        [0, 0, 0x61],
        [0, 1],
      ]) {
        expect(() => codec.decode(Uint8List.fromList([0x13, ...key, ...tail])),
            throwsFormatException,
            reason: '$tail');
      }
    });

    test('a card of 4096 characters is cut into at most 6 pieces of at most '
        '768 bytes, each encoded within a packet, and put together again', () {
      final card = List.generate(4096, (i) => 'abcdefgh'[i % 8]).join();
      final pieces = WebRtcCardMessage.cut(key, card);
      expect(pieces.length, lessThanOrEqualTo(6));
      final assembled = WebRtcCardPieces();
      String? whole;
      for (final piece in pieces) {
        final bytes = codec.encode(piece);
        expect(bytes.length, lessThanOrEqualTo(1 + 32 + 2 + 768));
        whole = assembled.add('sender',
            codec.decode(bytes) as WebRtcCardMessage);
      }
      expect(whole, card);
    });

    test('a piece of index 0 starts the card afresh; a stray piece is dropped',
        () {
      final assembled = WebRtcCardPieces();
      final first = WebRtcCardMessage.cut(key, 'x' * 1000);
      final second = WebRtcCardMessage.cut(key, 'y' * 1000);
      expect(assembled.add('s', first[1]), isNull,
          reason: 'no card started: dropped');
      expect(assembled.add('s', first[0]), isNull);
      expect(assembled.add('s', second[0]), isNull);
      expect(assembled.add('s', second[1]), 'y' * 1000);
    });

    test('an empty card or one above 6 pieces is not cut', () {
      expect(() => WebRtcCardMessage.cut(key, ''), throwsArgumentError);
      expect(() => WebRtcCardMessage.cut(key, 'x' * (768 * 6 + 1)),
          throwsArgumentError);
    });
  });
}
