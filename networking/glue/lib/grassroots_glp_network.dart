/// The runtime's network interface over the networking layer: GNA's backend
/// glue for an agent on a phone.  [GrassrootsGlpNetwork] implements
/// glp_runtime's `GlpNetwork` over [GrassrootsNetwork].
///
/// A library of the glue package, beside the layer's core and depending on
/// the layer and the runtime, so that neither the core nor the Flutter package
/// carries the GLP runtime (GNA, 2026-10-11); and a library of its own, so
/// that the layer's library does not carry the runtime's names, several of
/// which (`Underlay`, `ProximityUnderlay`, `PlaceEvent`) the two share.
///
/// IGLP, Implementation Notes, "Networking Seam", One interface: "The
/// multiagent runtime reaches the network through one interface, the one the
/// GLP Networking API specifies"; that interface is the runtime's
/// `GlpNetwork`.  This class implements it over [GrassrootsNetwork], the layer
/// over the three underlays (GNA, Section "Networking API").
///
/// Every function the layer has passes straight through, and nothing is
/// interpreted: a key travels as its 32 bytes, an underlay, a trust level and
/// a place event by their names, which the two sides share; the attested
/// application of `onPeerConnected` travels as its developer, its name and
/// its version number, which the two sides share, or null for an unattested
/// identity (GNA §2.3); the runtime records it for `peer_app/2` (GLP-Spec
/// appendix-guards, "Networking seam", 5fab8ac).
///
/// Every function of the API passes straight through (GNA, 2026-10-11, Task
/// C): `getPeers` answers the agents on the proximity underlays, and
/// `observedPeerAddress` the address at which the layer observes a connected
/// peer.
///
/// The layer exposes one sub-object for each underlay it runs, `pan`, `lan`
/// and `wan`, null for one it does not run (GNA §2.2), and a function of one
/// underlay is called on its sub-object, with no underlay parameter.  The
/// runtime's interface keeps the underlay parameter of `setTrustLevel`, which
/// `declare(trust(U, L))` takes, so this glue maps `declare(trust(pan|lan, Level))`
/// to that sub-object's `setTrustLevel(Level)`; `getPeers` gathers both
/// proximity sub-objects' peers, `onPeerDiscovered` the discoveries of
/// both, and `onPeerLost` the losses of both.  A trust declaration for an underlay the layer does not run finds
/// no sub-object and does nothing (GNA §2.2).  Any other function of an
/// underlay the layer does not run finds no sub-object and throws
/// [UnsupportedError], as the runtime's interface has a realisation do for a
/// function it does not provide; a callback of such an underlay is held and
/// never fires.
library;

import 'dart:async';
import 'dart:typed_data';

import 'package:glp_runtime/multiagent/glp_network.dart' as glp;
import 'package:grassroots_networking_core/src/session/application.dart';
import 'package:grassroots_networking_core/src/models/underlay.dart';
import 'package:grassroots_networking_core/src/models/underlay_api.dart';
import 'package:grassroots_networking_core/src/places/place_registry.dart'
    show PlaceCentre;
import 'package:grassroots_networking_core/src/store/settings_state.dart';

import 'package:grassroots_networking/src/grassroots_network.dart';

/// [glp.GlpNetwork] over a [GrassrootsNetwork].
class GrassrootsGlpNetwork implements glp.GlpNetwork {
  /// The layer this glue passes through to.
  final GrassrootsNetwork layer;

  GrassrootsGlpNetwork(this.layer);

  static glp.PubKey _key(Uint8List bytes) => glp.PubKey.fromList(bytes);

  static glp.Underlay _underlay(Underlay u) => glp.Underlay.values.byName(u.name);

  /// The attested application as the runtime holds it: its developer, its
  /// name and its version number; null, an unattested identity, as null.
  static glp.Application? _application(Application? a) => a == null
      ? null
      : glp.Application(
          developer: a.developer, name: a.name, version: a.version);

  static Never _absent(String function, String underlay) =>
      throw UnsupportedError('$function: the layer (GrassrootsNetwork) runs '
          'no $underlay underlay, so it has no $underlay sub-object (GNA '
          '§2.2)');

  /// The layer's sub-object of proximity underlay [underlay], or null.
  ProximityApi? _proximity(glp.ProximityUnderlay underlay) => switch (underlay) {
        glp.ProximityUnderlay.pan => layer.pan,
        glp.ProximityUnderlay.lan => layer.lan,
      };

  /// The layer's `wan` sub-object, or [UnsupportedError] for [function].
  WanApi _wan(String function) => layer.wan ?? _absent(function, 'WAN');

  // --- Identity ---

  @override
  glp.PubKey getIdentity() => _key(layer.getIdentity());

  // --- Known peers ---

  @override
  void putKnownPeer(glp.PubKey pk) => layer.putKnownPeer(pk.bytes);

  @override
  void removeKnownPeer(glp.PubKey pk) => layer.removeKnownPeer(pk.bytes);

  // --- Connection and reachability ---

  void Function(
          glp.PubKey pk, glp.Underlay underlay, glp.Application? application)?
      _onPeerConnected;

  @override
  void Function(
          glp.PubKey pk, glp.Underlay underlay, glp.Application? application)?
      get onPeerConnected => _onPeerConnected;

  @override
  set onPeerConnected(
      void Function(
          glp.PubKey pk, glp.Underlay underlay, glp.Application? application)?
          cb) {
    _onPeerConnected = cb;
    layer.onPeerConnected = cb == null
        ? null
        : (pk, underlay, application) =>
            cb(_key(pk), _underlay(underlay), _application(application));
  }

  void Function(glp.PubKey pk, glp.Underlay underlay)? _onPeerDisconnected;

  @override
  void Function(glp.PubKey pk, glp.Underlay underlay)? get onPeerDisconnected =>
      _onPeerDisconnected;

  @override
  set onPeerDisconnected(
      void Function(glp.PubKey pk, glp.Underlay underlay)? cb) {
    _onPeerDisconnected = cb;
    layer.onPeerDisconnected = cb == null
        ? null
        : (pk, underlay) => cb(_key(pk), _underlay(underlay));
  }

  @override
  bool isPeerReachable(glp.PubKey pk) => layer.isPeerReachable(pk.bytes);

  @override
  List<glp.Underlay> peerUnderlays(glp.PubKey pk) =>
      [for (final u in layer.peerUnderlays(pk.bytes)) _underlay(u)];

  // --- Point-to-point communication ---

  /// `send(pubKey, payload) → messageId`: the layer's `send`, awaited, so
  /// that a save of the queue that fails reaches the caller: the layer saves
  /// the message before its `send` returns, so that the queue survives the
  /// termination of the application (GNA §2.11).  Its value is the id the
  /// layer gave the message, which the recipient receives as
  /// `senderMessageId`.  The layer refuses a key that is not 32 bytes, with
  /// no id, and that refusal is thrown as an [ArgumentError].
  @override
  Future<String> send(glp.PubKey pk, Uint8List payload) async {
    final messageId = await layer.send(pk.bytes, payload);
    if (messageId == null) {
      throw ArgumentError.value(pk, 'pk', 'not a 32-byte public key');
    }
    return messageId;
  }

  void Function(glp.PubKey sender, Uint8List payload, String messageId,
      String senderMessageId, glp.Underlay underlay)? _onMessageReceived;

  @override
  void Function(glp.PubKey sender, Uint8List payload, String messageId,
          String senderMessageId, glp.Underlay underlay)?
      get onMessageReceived => _onMessageReceived;

  @override
  set onMessageReceived(
      void Function(glp.PubKey sender, Uint8List payload, String messageId,
              String senderMessageId, glp.Underlay underlay)?
          cb) {
    _onMessageReceived = cb;
    layer.onMessageReceived = cb == null
        ? null
        : (sender, payload, messageId, senderMessageId, underlay) => cb(
            _key(sender),
            payload,
            messageId,
            senderMessageId,
            _underlay(underlay));
  }

  /// `acknowledge(messageId)` (GNA, Section 2.9): the layer's, which keeps a
  /// delivered message until it is acknowledged, and delivers it again at
  /// restart otherwise (Section 2.11).  The runtime's interface returns
  /// nothing, so the layer's save is not awaited; a save that fails is the
  /// layer's to log, and the message is delivered again at restart.
  @override
  void acknowledge(String messageId) =>
      unawaited(layer.acknowledge(messageId));

  // --- Cryptography ---

  @override
  Uint8List sign(Uint8List message) => layer.sign(message);

  @override
  bool verify(glp.PubKey signer, Uint8List message, Uint8List signature) =>
      layer.verify(signer.bytes, message, signature);

  // --- Proximity underlays ---

  @override
  List<glp.DiscoveredPeer> getPeers() => [
        for (final underlay in glp.ProximityUnderlay.values)
          for (final pk in _proximity(underlay)?.getPeers() ?? const [])
            glp.DiscoveredPeer(_key(pk), underlay),
      ];

  void Function(glp.PubKey pk, glp.ProximityUnderlay underlay)?
      _onPeerDiscovered;

  @override
  void Function(glp.PubKey pk, glp.ProximityUnderlay underlay)?
      get onPeerDiscovered => _onPeerDiscovered;

  @override
  set onPeerDiscovered(
      void Function(glp.PubKey pk, glp.ProximityUnderlay underlay)? cb) {
    _onPeerDiscovered = cb;
    for (final underlay in glp.ProximityUnderlay.values) {
      _proximity(underlay)?.onPeerDiscovered =
          cb == null ? null : (pk) => cb(_key(pk), underlay);
    }
  }

  void Function(glp.PubKey pk, glp.ProximityUnderlay underlay)? _onPeerLost;

  /// `onPeerLost(pk)` of both proximity sub-objects, each with its underlay
  /// (GNA cfbfeac, Section 3.1: "onPeerDiscovered and onPeerLost behind the
  /// stream of declare(nearby(Underlay, Events))"), as [onPeerDiscovered].
  @override
  void Function(glp.PubKey pk, glp.ProximityUnderlay underlay)?
      get onPeerLost => _onPeerLost;

  @override
  set onPeerLost(
      void Function(glp.PubKey pk, glp.ProximityUnderlay underlay)? cb) {
    _onPeerLost = cb;
    for (final underlay in glp.ProximityUnderlay.values) {
      _proximity(underlay)?.onPeerLost =
          cb == null ? null : (pk) => cb(_key(pk), underlay);
    }
  }

  /// `declare(trust(pan|lan, Level))`: that sub-object's `setTrustLevel`;
  /// for an underlay the layer does not run it finds no sub-object, and does
  /// nothing (GNA §2.2).
  @override
  void setTrustLevel(glp.ProximityUnderlay underlay, glp.TrustLevel level) {
    final proximity = _proximity(underlay);
    if (proximity == null) return;
    unawaited(proximity
        .setTrustLevel(ColdCallTrustLevel.values.byName(level.name)));
  }

  // --- WAN ---

  void Function(String? oldAddress, String? newAddress)?
      _onConnectivityStatusChanged;

  @override
  void Function(String? oldAddress, String? newAddress)?
      get onConnectivityStatusChanged => _onConnectivityStatusChanged;

  @override
  set onConnectivityStatusChanged(
      void Function(String? oldAddress, String? newAddress)? cb) {
    _onConnectivityStatusChanged = cb;
    layer.wan?.onConnectivityStatusChanged = cb;
  }

  @override
  String? getPublicAddress() => _wan('getPublicAddress').getPublicAddress();

  @override
  String? networkIdentity() => _wan('networkIdentity').networkIdentity();

  void Function(String? oldId, String? newId)? _onNetworkChanged;

  @override
  void Function(String? oldId, String? newId)? get onNetworkChanged =>
      _onNetworkChanged;

  @override
  set onNetworkChanged(void Function(String? oldId, String? newId)? cb) {
    _onNetworkChanged = cb;
    layer.wan?.onNetworkChanged = cb;
  }

  @override
  void putPeerAddress(glp.PubKey pk, String address) =>
      _wan('putPeerAddress').putPeerAddress(pk.bytes, address);

  @override
  glp.ObservedAddress? observedPeerAddress(glp.PubKey pk) =>
      switch (_wan('observedPeerAddress').observedPeerAddress(pk.bytes)) {
        ObservedIp(:final address) => glp.ObservedAddress.ip(address),
        ObservedWebRtc() => glp.ObservedAddress.webrtc,
        null => null,
      };

  /// `putRendezvousServer(pk, address)`: the WAN sub-object's (GNA 776016c, Section 4.2), behind `declare(rendezvous(P, A))`.
  @override
  void putRendezvousServer(glp.PubKey pk, String address) =>
      _wan('putRendezvousServer').putRendezvousServer(pk.bytes, address);

  /// `removeRendezvousServer(pk)`: the WAN sub-object's (GNA 776016c, Section 4.2), behind `remove(rendezvous(P))`.
  @override
  void removeRendezvousServer(glp.PubKey pk) =>
      _wan('removeRendezvousServer').removeRendezvousServer(pk.bytes);

  @override
  void punchUdp(String address) => _wan('punchUdp').punchUdp(address);

  /// `webRtcCard(pk)`: the WAN sub-object's (GNA ip.tex §4.3, row "Card"),
  /// behind `punch_webrtc/3`.  Where the layer runs no WAN it throws
  /// [UnsupportedError] when called, the one throw the runtime takes for an
  /// abort; every failure of the layer's comes back through the Future, a
  /// refusal, a throw from the layer's call included (proposal
  /// docs/superpowers/papers/2026-12-03-webrtc-glp-spec-iglp.md §2.2).
  @override
  Future<String> webRtcCard(glp.PubKey pk) {
    final wan = _wan('webRtcCard');
    return Future.sync(() => wan.webRtcCard(pk.bytes));
  }

  /// `punchWebRtc(pk, card)`: the WAN sub-object's (GNA ip.tex §4.3, row
  /// "Punch by card"), behind `punch_webrtc/3`; it throws and fails as
  /// [webRtcCard] does (proposal §2.3).
  @override
  Future<void> punchWebRtc(glp.PubKey pk, String card) {
    final wan = _wan('punchWebRtc');
    return Future.sync(() => wan.punchWebRtc(pk.bytes, card));
  }

  // --- Places ---

  /// `declarePlace(place, centre, radius)`: the layer's (GNA a1cb804, Section
  /// "Geofencing"), behind `declare(place(P, R, E))`; the runtime's centre and
  /// the layer's are mapped one to the other, as an application is.
  @override
  Future<glp.PlaceCentre?> declarePlace(
      String place, glp.PlaceCentre? centre, double radiusMetres) async {
    final registered = await layer.declarePlace(
        place,
        centre == null
            ? null
            : PlaceCentre(
                latitude: centre.latitude, longitude: centre.longitude),
        radiusMetres);
    return registered == null
        ? null
        : glp.PlaceCentre(
            latitude: registered.latitude, longitude: registered.longitude);
  }

  @override
  Future<void> removePlace(String place) => layer.removePlace(place);

  void Function(String place, glp.PlaceEvent event)? _onPlaceEvent;

  @override
  void Function(String place, glp.PlaceEvent event)? get onPlaceEvent =>
      _onPlaceEvent;

  @override
  set onPlaceEvent(void Function(String place, glp.PlaceEvent event)? cb) {
    _onPlaceEvent = cb;
    layer.onPlaceEvent = cb == null
        ? null
        : (place, event) => cb(place, glp.PlaceEvent.values.byName(event.name));
  }
}
