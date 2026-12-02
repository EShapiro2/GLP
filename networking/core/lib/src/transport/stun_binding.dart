import 'dart:io';
import 'dart:typed_data';

import 'package:meta/meta.dart';

/// The STUN Binding exchange of RFC 8489 (§5, §6, §14.2, §14.8, §14.9), the
/// one STUN method a rendezvous server answers on its UDP port: a browser
/// lists the server as its STUN server and learns from the response the
/// address the server saw its request come from.
///
/// A request is a header only, or a header with attributes the server ignores;
/// a response carries XOR-MAPPED-ADDRESS and FINGERPRINT and nothing else.
abstract final class StunBinding {
  /// The magic cookie of RFC 8489 §5, in every message after the type and
  /// length.
  static const int magicCookie = 0x2112A442;

  static const int _headerSize = 20;
  static const int _bindingRequest = 0x0001;
  static const int _bindingSuccess = 0x0101;
  static const int _xorMappedAddress = 0x0020;
  static const int _fingerprint = 0x8028;

  /// The XOR applied to the CRC-32 in FINGERPRINT (RFC 8489 §14.7): "STUN".
  static const int _fingerprintXor = 0x5354554E;

  /// Whether [datagram] is a STUN Binding request: at least a header, type
  /// Binding request, a length that is a multiple of four and covers exactly
  /// the datagram after the header, and the magic cookie (RFC 8489 §5).
  static bool isRequest(Uint8List datagram) {
    if (datagram.length < _headerSize) return false;
    final view = ByteData.sublistView(datagram);
    if (view.getUint16(0) != _bindingRequest) return false;
    final length = view.getUint16(2);
    if (length % 4 != 0 || length != datagram.length - _headerSize) {
      return false;
    }
    return view.getUint32(4) == magicCookie;
  }

  /// The Binding success response to [request] (checked by [isRequest]),
  /// reporting [ip] and [port] as the source it came from: the request's
  /// transaction ID, XOR-MAPPED-ADDRESS, then FINGERPRINT.
  static Uint8List successResponse(
      Uint8List request, InternetAddress ip, int port) {
    var addressBytes = ip.rawAddress;
    // A dual-stack IPv6 socket reports an IPv4 source as ::ffff:a.b.c.d; the
    // mapped address is the client's IPv4 address, the one a browser needs.
    if (addressBytes.length == 16 && _isV4Mapped(addressBytes)) {
      addressBytes = Uint8List.sublistView(addressBytes, 12);
    }
    final isV6 = addressBytes.length == 16;
    final mappedValueLength = 4 + addressBytes.length;
    // Attribute header (4) + value, then FINGERPRINT: header (4) + value (4).
    final bodyLength = 4 + mappedValueLength + 8;
    final response = Uint8List(_headerSize + bodyLength);
    final view = ByteData.sublistView(response);
    view.setUint16(0, _bindingSuccess);
    view.setUint16(2, bodyLength);
    view.setUint32(4, magicCookie);
    response.setRange(8, _headerSize, request, 8);

    var offset = _headerSize;
    view.setUint16(offset, _xorMappedAddress);
    view.setUint16(offset + 2, mappedValueLength);
    // One reserved byte, then the family (RFC 8489 §14.2).
    response[offset + 5] = isV6 ? 0x02 : 0x01;
    view.setUint16(offset + 6, port ^ (magicCookie >>> 16));
    // The address is XORed with the cookie, and for IPv6 with the
    // transaction ID after it.
    for (var i = 0; i < addressBytes.length; i++) {
      response[offset + 8 + i] = addressBytes[i] ^ response[4 + i];
    }
    offset += 4 + mappedValueLength;

    // FINGERPRINT covers the message up to it, its length field already
    // counting the attribute (RFC 8489 §14.7).
    view.setUint16(offset, _fingerprint);
    view.setUint16(offset + 2, 4);
    view.setUint32(offset + 4,
        crc32(Uint8List.sublistView(response, 0, offset)) ^ _fingerprintXor);
    return response;
  }

  static bool _isV4Mapped(Uint8List bytes) {
    for (var i = 0; i < 10; i++) {
      if (bytes[i] != 0) return false;
    }
    return bytes[10] == 0xFF && bytes[11] == 0xFF;
  }

  /// CRC-32 (IEEE 802.3, reflected polynomial 0xEDB88320) of [bytes].
  @visibleForTesting
  static int crc32(List<int> bytes) {
    var crc = 0xFFFFFFFF;
    for (final byte in bytes) {
      crc = _crcTable[(crc ^ byte) & 0xFF] ^ (crc >>> 8);
    }
    return crc ^ 0xFFFFFFFF;
  }

  static final Uint32List _crcTable = () {
    final table = Uint32List(256);
    for (var n = 0; n < 256; n++) {
      var c = n;
      for (var k = 0; k < 8; k++) {
        c = (c & 1) != 0 ? 0xEDB88320 ^ (c >>> 1) : c >>> 1;
      }
      table[n] = c;
    }
    return table;
  }();
}
