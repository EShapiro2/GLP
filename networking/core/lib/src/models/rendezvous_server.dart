import 'dart:typed_data';

import '../platform/compat.dart';
import '../transport/address_utils.dart';

/// A rendezvous server the layer connects to over the WAN, as GLP declared
/// it, by its public key and its address (GNA §4.2: "The rendezvous servers
/// the layer connects to are those GLP has declared, each by its public key
/// and its address, and GLP adds and removes them while the layer runs").
///
/// Both profiles record each server `wan.putRendezvousServer(pk, address)`
/// declares as one of these, and drop it on `wan.removeRendezvousServer(pk)`.
///
/// A server reachable at several addresses, as one with an IPv6 and an IPv4
/// address is, is declared with all of them in the one address string,
/// separated by commas, the one to try first written first.
@immutable
class RendezvousServer {
  /// The server's static, globally-routable addresses in the order the layer
  /// tries them, at least one, each an `ip:port`, canonical (IPv4, or
  /// bracketed IPv6 as `[ip]:port`).
  final List<String> addresses;

  /// The server's own Ed25519 public key, 32 bytes.
  final Uint8List publicKey;

  const RendezvousServer._(this.addresses, this.publicKey);

  /// A rendezvous server at [address], one `ip:port` or several separated by
  /// commas, holding [publicKey].  Throws [ArgumentError] where any of them
  /// is unparseable or the key is not 32 bytes, as `putPeerAddress` refuses
  /// an unparseable address.
  factory RendezvousServer(String address, Uint8List publicKey) {
    final addresses = <String>[];
    for (final one in address.split(',')) {
      final parsed = parseAddressString(one);
      if (parsed == null) {
        throw ArgumentError.value(address, 'address', 'not a valid ip:port');
      }
      addresses.add(parsed.toAddressString());
    }
    if (publicKey.length != 32) {
      throw ArgumentError.value(
        publicKey.length,
        'publicKey',
        'a rendezvous server key is 32 bytes',
      );
    }
    return RendezvousServer._(
      List.unmodifiable(addresses),
      Uint8List.fromList(publicKey),
    );
  }

  /// [addresses] as they are declared: separated by commas.
  String get address => addresses.join(',');

  /// Lowercase hex of [publicKey].
  String get pubkeyHex =>
      publicKey.map((b) => b.toRadixString(16).padLeft(2, '0')).join();

  @override
  bool operator ==(Object other) =>
      identical(this, other) ||
      other is RendezvousServer &&
          address == other.address &&
          pubkeyHex == other.pubkeyHex;

  @override
  int get hashCode => Object.hash(address, pubkeyHex);

  @override
  String toString() =>
      'RendezvousServer($address, ${pubkeyHex.substring(0, 8)}…)';
}
