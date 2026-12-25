import '../platform/compat.dart';
import 'address_utils.dart';
import 'ip_address.dart';

/// The address an agent is at: one `ip:port`, or one of each IP family, for
/// an agent that has both, since an agent of one family alone reaches it at
/// that one only.
///
/// GLP and the known-peer store carry it as text ([toAddressString]), the
/// two separated by a comma, as a rendezvous server's addresses are.  It
/// holds no two of one family, so what is sent toward a peer goes to two
/// addresses at most.
@immutable
class PeerAddress {
  const PeerAddress._(this._ipv6, this._ipv4);

  /// The address of an agent known at [address] alone.
  factory PeerAddress.of(AddressInfo address) =>
      const PeerAddress._(null, null).withAddress(address);

  /// The address [text] writes, or null where it is none: an address
  /// unparseable, or two of one family.
  static PeerAddress? tryParse(String text) {
    var parsed = const PeerAddress._(null, null);
    for (final one in text.split(',')) {
      final address = parseAddressString(one);
      if (address == null || parsed.ofFamily(address.ip.type) != null) {
        return null;
      }
      parsed = parsed.withAddress(address);
    }
    return parsed;
  }

  final AddressInfo? _ipv6;
  final AddressInfo? _ipv4;

  /// The addresses, the IPv6 one first: the order they are tried in.
  List<AddressInfo> get addresses => [
        for (final address in [_ipv6, _ipv4])
          if (address != null) address,
      ];

  /// The address of the family [type], or null.
  AddressInfo? ofFamily(IpAddressType type) =>
      type == IpAddressType.ipv6 ? _ipv6 : _ipv4;

  /// This address with [address] in the place of the one of its family.
  PeerAddress withAddress(AddressInfo address) =>
      address.ip.type == IpAddressType.ipv6
          ? PeerAddress._(address, _ipv4)
          : PeerAddress._(_ipv6, address);

  /// The text of the address: `ip:port`, or the two separated by a comma.
  String toAddressString() =>
      addresses.map((a) => a.toAddressString()).join(',');

  @override
  bool operator ==(Object other) =>
      identical(this, other) ||
      other is PeerAddress && _ipv6 == other._ipv6 && _ipv4 == other._ipv4;

  @override
  int get hashCode => Object.hash(_ipv6, _ipv4);

  @override
  String toString() => 'PeerAddress(${toAddressString()})';
}
