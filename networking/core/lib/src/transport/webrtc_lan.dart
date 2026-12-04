import 'ip_address.dart';
import 'webrtc_engine.dart';

/// Whether [pair], the selected candidate pair of a WebRTC connection, joins
/// the two sides' own addresses on one local network, which makes the
/// connection's session the LAN's (GNA, Section "Browsers"; Implementation
/// Notes, the browser profile).
///
/// This side must be a host candidate, its own address, and the other side a
/// host candidate or a peer-reflexive one, the address ICE learns from the
/// other side's checks when it cannot resolve that side's `.local` name.  The
/// other side's address is local where it is:
/// - a `.local` name, or, for a host candidate, withheld (`null`), as Chrome
///   withholds an address it learned by such a name: multicast DNS answers
///   only on the local network;
/// - or an address [isLocal] takes for local: the Flutter profile's own local
///   prefixes, or, on the browser profile, which cannot read its interfaces,
///   [isLocalNetworkAddress].
bool isLanWebRtcPair(
  WebRtcSelectedPair pair, {
  required bool Function(IpAddress address) isLocal,
}) {
  if (pair.localType != 'host') return false;
  final remoteType = pair.remoteType;
  if (remoteType != 'host' && remoteType != 'prflx') return false;
  final text = pair.remoteAddress;
  if (text == null) return remoteType == 'host';
  if (text.toLowerCase().endsWith('.local')) return true;
  final address = IpAddress.tryParse(text);
  return address != null && isLocal(address);
}

/// Whether [address] is one that an agent's own address reaches without a
/// NAT only within its own network: private IPv4 (10/8, 172.16/12,
/// 192.168/16), link-local (169.254/16, fe80::/10), loopback (127/8, ::1) or
/// unique local IPv6 (fc00::/7); an IPv4-mapped IPv6 address by its IPv4
/// address.  Any other address is not taken for local, the safe direction:
/// a LAN session is then reported as the WAN's, never the reverse.
bool isLocalNetworkAddress(IpAddress address) {
  var b = address.rawAddress;
  if (b.length == 16 && _isIpv4Mapped(b)) b = b.sublist(12);
  if (b.length == 4) {
    return b[0] == 10 ||
        (b[0] == 172 && (b[1] & 0xF0) == 16) ||
        (b[0] == 192 && b[1] == 168) ||
        (b[0] == 169 && b[1] == 254) ||
        b[0] == 127;
  }
  if (b.length != 16) return false;
  final loopback = b.sublist(0, 15).every((x) => x == 0) && b[15] == 1;
  return loopback ||
      (b[0] == 0xFE && (b[1] & 0xC0) == 0x80) ||
      (b[0] & 0xFE) == 0xFC;
}

bool _isIpv4Mapped(List<int> b) =>
    b.sublist(0, 10).every((x) => x == 0) && b[10] == 0xFF && b[11] == 0xFF;
