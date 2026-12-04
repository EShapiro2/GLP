import 'dart:typed_data';

/// The family of an [IpAddress].
enum IpAddressType { ipv4, ipv6 }

/// An IP address, in pure Dart, so the layer's addresses parse and compare in
/// a browser as on the VM.
///
/// It replaces `dart:io`'s `InternetAddress` in the layer's address type
/// ([AddressInfo]) and wherever an address is parsed or compared: a browser
/// has `dart:io`'s classes but not their implementation, and
/// `InternetAddress.tryParse` throws there (plan 4 Task 2's run in Chrome,
/// dart2js and dart2wasm: "Unsupported operation: InternetAddress.tryParse").
/// The UDP sockets, which exist only on the VM, still take an
/// `InternetAddress`; the conversion is at that boundary (`ip_address_io.dart`).
///
/// It parses what `InternetAddress.tryParse` parses: a dotted IPv4 quad, an
/// IPv6 address in any of its textual forms, an IPv4-mapped one among them,
/// and an IPv6 address with a zone (`fe80::1%eth0`).  One difference: the VM
/// refuses a zone that names no interface of this host, and [tryParse], which
/// cannot read the host's interfaces, accepts any zone; the conversion to
/// `InternetAddress` then takes the bytes.  [address] is the text it was
/// parsed from, as `InternetAddress.address` is; two addresses are equal
/// when their bytes are, the zone aside.
final class IpAddress {
  IpAddress._(this._raw, this.address);

  /// The address of [text], or null where it is none.
  static IpAddress? tryParse(String text) {
    if (text.isEmpty || text.trim() != text) return null;
    if (text.contains(':')) {
      final zone = text.indexOf('%');
      if (zone == 0 || zone == text.length - 1) return null;
      final bare = zone < 0 ? text : text.substring(0, zone);
      try {
        return IpAddress._(
            Uint8List.fromList(Uri.parseIPv6Address(bare)), text);
      } on FormatException {
        return null;
      }
    }
    try {
      return IpAddress._(Uint8List.fromList(Uri.parseIPv4Address(text)), text);
    } on FormatException {
      return null;
    }
  }

  /// The address of the 4 or 16 bytes [raw], written as RFC 5952 writes it
  /// (an IPv4-mapped address as `::ffff:a.b.c.d`), as `InternetAddress` does.
  factory IpAddress.fromRawAddress(Uint8List raw) {
    if (raw.length == 4) {
      return IpAddress._(Uint8List.fromList(raw), raw.join('.'));
    }
    if (raw.length != 16) {
      throw ArgumentError.value(raw, 'raw', 'not 4 or 16 bytes');
    }
    return IpAddress._(Uint8List.fromList(raw), _formatIpv6(raw));
  }

  /// The address of [raw] whose text is [address], at the boundary with
  /// `dart:io`, which has written it already.
  factory IpAddress.withText(Uint8List raw, String address) =>
      IpAddress._(Uint8List.fromList(raw), address);

  final Uint8List _raw;

  /// The text of the address, as it was parsed or written.
  final String address;

  IpAddressType get type =>
      _raw.length == 4 ? IpAddressType.ipv4 : IpAddressType.ipv6;

  /// A copy of the address's 4 or 16 bytes, in network order.
  Uint8List get rawAddress => Uint8List.fromList(_raw);

  @override
  bool operator ==(Object other) {
    if (identical(this, other)) return true;
    if (other is! IpAddress || other._raw.length != _raw.length) return false;
    for (var i = 0; i < _raw.length; i++) {
      if (_raw[i] != other._raw[i]) return false;
    }
    return true;
  }

  @override
  int get hashCode => Object.hashAll(_raw);

  @override
  String toString() => 'IpAddress($address)';
}

String _formatIpv6(Uint8List raw) {
  final groups = [
    for (var i = 0; i < 16; i += 2) (raw[i] << 8) | raw[i + 1],
  ];
  // An IPv4-mapped address, ::ffff:a.b.c.d.
  if (groups.take(5).every((g) => g == 0) && groups[5] == 0xffff) {
    return '::ffff:${raw.sublist(12).join('.')}';
  }
  // The longest run of two or more zero groups, the first of equals, is "::".
  var bestStart = -1, bestLength = 1;
  for (var i = 0; i < 8;) {
    if (groups[i] != 0) {
      i++;
      continue;
    }
    var j = i;
    while (j < 8 && groups[j] == 0) {
      j++;
    }
    if (j - i > bestLength) {
      bestStart = i;
      bestLength = j - i;
    }
    i = j;
  }
  String hex(Iterable<int> gs) => gs.map((g) => g.toRadixString(16)).join(':');
  if (bestStart < 0) return hex(groups);
  return '${hex(groups.sublist(0, bestStart))}::'
      '${hex(groups.sublist(bestStart + bestLength))}';
}
