/// The layer's underlay sub-objects (GNA §2.2, Instantiation): "The layer
/// exposes one sub-object for each underlay it runs, `pan`, `lan` and `wan`,
/// and null for an underlay it does not run."  The functions that span all
/// underlays are called on the layer itself; "the functions that belong to one
/// underlay are called on its sub-object, and take no underlay parameter:
/// discovery and the trust level on `pan` and `lan` (Section 3.1), and the
/// public address, peer addresses, hole punching, the rendezvous servers and
/// the local network identity on `wan` (Section 4)."  So a call that makes no sense on an
/// underlay cannot be written, and a call on an underlay the layer does not
/// run finds no sub-object.
///
/// Both profiles implement them: the Flutter profile, `GrassrootsNetwork`,
/// each sub-object of the underlays it is instantiated with; the headless
/// profile, `HeadlessGrassrootsNetwork`, `wan` alone (GNA §2: "a server-side
/// agent ... realizes the WAN underlay alone, headless, with proximity
/// discovery absent").
library;

import 'dart:typed_data';

import '../store/settings_state.dart';
import 'underlay.dart';

/// The functions of one proximity underlay, PAN or LAN, each acting on that
/// underlay alone (GNA §3.1, Discovery): the `pan` and `lan` sub-objects.
abstract interface class ProximityApi {
  /// The proximity underlay this sub-object belongs to.
  ProximityUnderlay get underlay;

  /// `getPeers() → List<Peer>`: the nearby Grassroots agents found on this
  /// underlay, by public key: "on `pan` a BLE scan for the Grassroots prefix,
  /// on `lan` an mDNS browse for the service type" (GNA §3.1).
  List<Uint8List> getPeers();

  /// `onPeerDiscovered(pk)`: callback for each nearby Grassroots agent found
  /// on this underlay (GNA §3.1).
  abstract void Function(Uint8List pk)? onPeerDiscovered;

  /// `onPeerLost(pk)`: callback when an agent reported discovered on this
  /// underlay is no longer discovered on it: "its presence is no longer
  /// observed and it holds no session on the underlay" (GNA cfbfeac §3.1).
  /// With [onPeerDiscovered] it is behind the stream of
  /// `declare(nearby(Underlay, Events))`, `gone(K)` (GNA §5, "The layer
  /// functions").  An agent lost and found again is discovered again.
  abstract void Function(Uint8List pk)? onPeerLost;

  /// `setTrustLevel(level)`: set the cold-call trust level of this underlay
  /// to Open or Closed (GNA §2.7, §3.1); it is Closed until set.
  Future<void> setTrustLevel(ColdCallTrustLevel level);
}

/// The functions of the WAN underlay (GNA §4.3, §4.4): the `wan` sub-object.
/// Sections are numbered as on GNA's branch `webrtc-browsers` (e8b6671),
/// where §4.2 is "WAN in a Browser", §4.3 "Connectivity and Address" and
/// §4.4 "Local Network Identity".
abstract interface class WanApi {
  /// `onConnectivityStatusChanged(oldAddress?, newAddress?)`: "Callback when
  /// the networking layer detects a change in the agent's public IP address
  /// ... Fired on startup and on every address change" (GNA §4.3).
  abstract void Function(String? oldAddress, String? newAddress)?
      onConnectivityStatusChanged;

  /// `getPublicAddress() → Address?`: "The agent's current public `ip:port`,
  /// or `null` if not yet known" (GNA §4.3).
  String? getPublicAddress();

  /// `networkIdentity() → NetworkId?`: "An opaque fingerprint of the local
  /// network the agent is currently attached to, or `null` when it is
  /// attached to none or no constituent is readable" (GNA §4.4).
  String? networkIdentity();

  /// `onNetworkChanged(oldId?, newId?)`: "Callback when the fingerprint
  /// changes" (GNA §4.4).
  abstract void Function(String? oldId, String? newId)? onNetworkChanged;

  /// `putPeerAddress(pk, address)`: "Inform the networking layer of a peer's
  /// current public `ip:port`, learned at the GLP level; the layer records it
  /// with the known peer" (GNA §4.3).  Throws [ArgumentError] on an
  /// unparseable address.
  void putPeerAddress(Uint8List pk, String address);

  /// `observedPeerAddress(pk) → ObservedAddress?`: the public `ip:port` at
  /// which the layer observes the connected peer, `webrtc` for a peer whose
  /// session is a browser's on the server's WebSocket, or `null` if none is
  /// observed (GNA §4.3, `Address | webrtc | null`); behind `peer_address/2`.
  ObservedAddress? observedPeerAddress(Uint8List pk);

  /// `onPeerAddress(pk, address, status)`: callback when a peer's WAN address
  /// comes to answer or stops answering (GNA, decision 45), once per change.
  /// [PeerAddressStatus.answered]: a session completed at an address that GLP
  /// did not supply or that was last reported unanswered.
  /// [PeerAddressStatus.unanswered]: the address failed several times in a
  /// row while the peer was heard elsewhere.  Never for a path over a
  /// WebSocket or a WebRTC connection, which has no address the layer
  /// observes; and a LAN address is the layer's own concern, never GLP's.
  abstract void Function(
      Uint8List pk, String address, PeerAddressStatus status)? onPeerAddress;

  /// `punchUdp(address)`: "Send toward the address a short burst of UDP
  /// datagrams to open the NAT mapping" (GNA §4.3); behind `punch_udp/1`.
  /// Throws [ArgumentError] on an unparseable address.
  void punchUdp(String address);

  /// `putRendezvousServer(pk, address)`: "Add the rendezvous server with
  /// public key pk at address to the servers the layer connects to; a
  /// further declaration of the same pk replaces its address" (GNA §4.3);
  /// behind `declare(rendezvous(P, A))`.  Throws [ArgumentError] on an unparseable
  /// address or a key that is not 32 bytes.
  void putRendezvousServer(Uint8List pk, String address);

  /// `removeRendezvousServer(pk)`: "Remove the server from those the layer
  /// connects to, and end the layer's session with it; a key not declared
  /// does nothing" (GNA §4.3); behind `remove(rendezvous(P))`.
  void removeRendezvousServer(Uint8List pk);

  /// `webRtcCard(pk) → Card`: "Start a WebRTC connection toward the peer, a
  /// known peer ..., and return this side's card, cut now from the layer's
  /// own offer ...; fails where pk is not a known peer, so GLP declares the
  /// peer before it asks for the card; behind punch_webrtc/3, which binds its
  /// last argument to the card" (GNA §4.3, row "Card").  It throws nothing
  /// when called: every failure comes back through the returned Future.  A
  /// card made before toward the same peer, and its connection, are
  /// replaced.  Fails with [StateError] where the layer has no WebRTC engine or
  /// does not run, where [pk] is not a known peer, then or once the card is
  /// made (its connection then closed), or where the platform's WebRTC fails;
  /// and [FormatException] where the layer's own offer yields no card.
  Future<String> webRtcCard(Uint8List pk);

  /// `punchWebRtc(pk, card)`: "Complete the connection toward the peer that
  /// webRtcCard started, from the peer's card, after which the two establish
  /// their session over the connection's two data channels; called only once
  /// this side's card toward the peer is made; behind punch_webrtc/3, once
  /// its last argument is bound to this side's card and its second to the
  /// peer's, in either order" (GNA §4.3, row "Punch by card").  It throws
  /// nothing when called: every failure comes back through the returned
  /// Future.  Fails with [StateError] where the layer has no WebRTC
  /// engine or does not run, where no card of this side's toward [pk] waits
  /// for the peer's, or where the platform's WebRTC fails otherwise, the
  /// connection then ended; and [FormatException] when [card] is not a card
  /// or the platform rejects the answer made from it, this side's card then
  /// still waiting, so that the right card can complete it.
  Future<void> punchWebRtc(Uint8List pk, String card);
}

/// What [WanApi.onPeerAddress] reports of a peer's address.
enum PeerAddressStatus {
  /// A session with the peer completed at it.
  answered,

  /// It failed several times in a row while the peer was heard elsewhere.
  unanswered,
}

/// What [WanApi.observedPeerAddress] observes of a connected peer (GNA
/// `ip.tex`, "Observed address": `Address | webrtc | null`): the public
/// `ip:port` of its session, or `webrtc` for a browser's session on the
/// server's WebSocket, which has no address the layer observes.
sealed class ObservedAddress {
  const ObservedAddress();

  /// The `ip:port` [address].
  const factory ObservedAddress.ip(String address) = ObservedIp;

  /// A browser's session on the server's WebSocket.
  static const ObservedAddress webrtc = ObservedWebRtc();
}

/// The public `ip:port` at which the layer observes a peer.
final class ObservedIp extends ObservedAddress {
  /// The address, `ip:port`.
  final String address;

  const ObservedIp(this.address);

  @override
  bool operator ==(Object other) =>
      other is ObservedIp && other.address == address;

  @override
  int get hashCode => address.hashCode;

  @override
  String toString() => 'ObservedAddress.ip($address)';
}

/// A peer whose session is a browser's on the server's WebSocket.  Every
/// instance is equal to every other, whether const-canonicalised or not.
final class ObservedWebRtc extends ObservedAddress {
  const ObservedWebRtc();

  @override
  bool operator ==(Object other) => other is ObservedWebRtc;

  @override
  int get hashCode => (ObservedWebRtc).hashCode;

  @override
  String toString() => 'ObservedAddress.webrtc';
}
