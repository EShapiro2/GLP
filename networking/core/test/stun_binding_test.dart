import 'dart:io';
import 'dart:typed_data';

import 'package:grassroots_networking_core/grassroots_networking_core.dart';
import 'package:grassroots_networking_core/src/transport/hole_punch_service.dart';
import 'package:test/test.dart';

Uint8List request({
  int type = 0x0001,
  int length = 0,
  int cookie = StunBinding.magicCookie,
  int total = 20,
}) {
  final bytes = Uint8List(total);
  final view = ByteData.sublistView(bytes);
  view.setUint16(0, type);
  view.setUint16(2, length);
  view.setUint32(4, cookie);
  for (var i = 8; i < total && i < 20; i++) {
    bytes[i] = i * 3;
  }
  return bytes;
}

void main() {
  test('crc32 of "123456789" is 0xCBF43926', () {
    expect(StunBinding.crc32('123456789'.codeUnits), 0xCBF43926);
  });

  group('isRequest', () {
    test('is true for a bare Binding request', () {
      expect(
          StunBinding.isRequest(Uint8List.fromList([
            0x00, 0x01, 0x00, 0x00, 0x21, 0x12, 0xA4, 0x42, //
            1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12,
          ])),
          isTrue);
    });

    test('is false for 19 bytes', () {
      expect(StunBinding.isRequest(request().sublist(0, 19)), isFalse);
    });

    test('is false for another message type', () {
      expect(StunBinding.isRequest(request(type: 0x0101)), isFalse);
    });

    test('is false for a wrong cookie', () {
      expect(StunBinding.isRequest(request(cookie: 0x2112A443)), isFalse);
    });

    test('is false when the length field names absent attributes', () {
      expect(StunBinding.isRequest(request(length: 8)), isFalse);
    });

    test('is false for an ANNOUNCE packet', () {
      final announce =
          GrassrootsPacket(type: PacketType.announce, payload: Uint8List(98))
              .serialize();
      expect(StunBinding.isRequest(announce), isFalse);
    });

    test('is false for a fragment packet', () {
      final fragment =
          GrassrootsPacket(type: PacketType.fragment, payload: Uint8List(98))
              .serialize();
      expect(StunBinding.isRequest(fragment), isFalse);
    });

    test('is false for a punch', () {
      expect(StunBinding.isRequest(PunchPacket.serialize()), isFalse);
    });
  });

  group('successResponse', () {
    void expectEnvelope(Uint8List req, Uint8List res) {
      final view = ByteData.sublistView(res);
      expect(view.getUint16(0), 0x0101);
      expect(view.getUint16(2), res.length - 20);
      expect(view.getUint32(4), StunBinding.magicCookie);
      expect(res.sublist(8, 20), req.sublist(8, 20));
      final fp = res.length - 8;
      expect(view.getUint16(fp), 0x8028);
      expect(view.getUint16(fp + 2), 4);
      expect(view.getUint32(fp + 4),
          StunBinding.crc32(res.sublist(0, fp)) ^ 0x5354554E);
    }

    test('reports an IPv4 source', () {
      final req = request();
      final res =
          StunBinding.successResponse(req, InternetAddress('192.0.2.1'), 54321);
      expectEnvelope(req, res);
      expect(res.length, 20 + 12 + 8);
      final view = ByteData.sublistView(res);
      expect(view.getUint16(20), 0x0020);
      expect(view.getUint16(22), 8);
      expect(res[25], 0x01);
      expect(view.getUint16(26), 54321 ^ 0x2112);
      expect(view.getUint32(28), 0xC0000201 ^ 0x2112A442);
    });

    test('reports an IPv4-mapped IPv6 source as IPv4', () {
      final req = request();
      final res = StunBinding.successResponse(
          req, InternetAddress('::ffff:192.0.2.1'), 54321);
      expectEnvelope(req, res);
      expect(res.length, 20 + 12 + 8);
      final view = ByteData.sublistView(res);
      expect(res[25], 0x01);
      expect(view.getUint32(28), 0xC0000201 ^ 0x2112A442);
    });

    test('reports an IPv6 source', () {
      final req = request();
      final ip = InternetAddress('2001:db8::1');
      final res = StunBinding.successResponse(req, ip, 54321);
      expectEnvelope(req, res);
      expect(res.length, 20 + 24 + 8);
      final view = ByteData.sublistView(res);
      expect(view.getUint16(20), 0x0020);
      expect(view.getUint16(22), 20);
      expect(res[25], 0x02);
      expect(view.getUint16(26), 54321 ^ 0x2112);
      final mask = req.sublist(4, 20);
      final expected = [
        for (var i = 0; i < 16; i++) ip.rawAddress[i] ^ mask[i]
      ];
      expect(res.sublist(28, 44), expected);
    });
  });
}
