import 'dart:typed_data';

import 'package:test/test.dart';

import 'package:grassroots_networking_core/grassroots_networking_core.dart';

/// The packet a client sends its rendezvous server from its socket of the
/// other IP family than its session's: the session it belongs to, and an
/// ANNOUNCE sealed under it.
void main() {
  final hash = Uint8List.fromList(List.generate(32, (i) => i));
  final sealed = GrassrootsPacket(
      type: PacketType.secureAnnounce, payload: Uint8List.fromList([9, 8, 7]));

  test('it is one packet of its own type, and reads back', () {
    final bytes =
        OtherFamilyAnnounce(handshakeHash: hash, sealed: sealed).serialize();
    expect(bytes[0], 0x16);
    final read = OtherFamilyAnnounce.tryParse(bytes)!;
    expect(read.handshakeHash, hash);
    expect(read.sealed.type, PacketType.secureAnnounce);
    expect(read.sealed.payload, sealed.payload);
  });

  test('what is no such packet reads as none', () {
    final bytes =
        OtherFamilyAnnounce(handshakeHash: hash, sealed: sealed).serialize();
    expect(OtherFamilyAnnounce.tryParse(bytes.sublist(0, bytes.length - 1)),
        isNull);
    expect(OtherFamilyAnnounce.tryParse(sealed.serialize()), isNull);
    expect(OtherFamilyAnnounce.tryParse(Uint8List(0)), isNull);
    final short = GrassrootsPacket(
        type: PacketType.otherFamilyAnnounce, payload: hash.sublist(1));
    expect(OtherFamilyAnnounce.tryParse(short.serialize()), isNull);
  });
}
