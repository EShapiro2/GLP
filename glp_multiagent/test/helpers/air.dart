/// A simulated layer for the phones of a test in one process
/// (test/superapp_nearby_test.dart, test/scripted_build_test.dart): the
/// network carries payloads between keys, and reports discovery as GNA's
/// layer does: an agent on a proximity underlay contacts another it does not
/// know only while the trust of that underlay is open at both (GNA, "Trust
/// levels": "Open: The agent completes the ANNOUNCE exchange and the Noise XX
/// handshake with any unknown contact"; "Closed: The agent answers only an IK
/// handshake from a known key"), and then each is told the other,
/// `onPeerDiscovered(pk)` on that underlay (GNA, Section "Proximity").
///
/// Every phone in the air is reachable from every other ([AirNetwork.
/// isPeerReachable]), so each is reported connected to each, over the PAN,
/// `onPeerConnected(pk, underlay, application?)` (GNA api.tex, Section 2.3),
/// attested with the app the air is given, its developer, its name and its
/// version, as the simulation's router reports every peer attested with the
/// app the harness names (IGLP, Implementation Notes, "Simulation
/// realisation"); and each is reported disconnected from the others when it
/// leaves.  The host of each phone is given the same app as the app installed
/// ([airApp]), so `self_app/2` gives it and `peer_app/2` gives it of every
/// peer, as the operating system needs before it adopts a channel (GSA paper,
/// Appendix "The Operating System", "The channel to a person one knows").
///
/// An air made with [Air.sessionsByRecognition] true has a session between
/// two phones only once each recognises the other --- both have declared the
/// other a known peer --- or both have the trust of a proximity underlay
/// open: until then what one sends the other waits, as the layer's queue
/// holds it (GNA, "Networking Assumptions", fair delivery).  While
/// [Air.held] is true no session is made, and [Air.release] makes those due:
/// so a test has two persons consent to an introduction while their phones
/// have no session yet, as on two phones, which find each other seconds
/// later.
library;

import 'dart:async';
import 'dart:typed_data';

import 'package:glp_runtime/multiagent/glp_network.dart';
import 'package:glp_runtime/multiagent/identity.dart' show PersonIdentity;

typedef AirKeyPair = ({PubKey pub, Uint8List priv});

/// The app a test's air attests and its hosts are given installed: version 1,
/// the earliest version the Grassroots App is compatible with
/// (programs/social/graph/core/place.glp, earliest/1).
const Application airApp =
    Application(developer: 'TEAM', name: 'app.grassroots', version: 1);

/// Carries payloads between the [AirNetwork]s joined to it, by key, each
/// delivery in a later turn of the event loop, as a layer delivers; and
/// tells two phones of each other once both have opened the trust of a
/// proximity underlay.
class Air {
  Air({this.application = airApp, this.sessionsByRecognition = false});

  /// Whether a session between two phones waits until each recognises the
  /// other, or both are open.
  final bool sessionsByRecognition;

  /// Whether the sessions due are held back, until [release].
  bool held = false;

  void release() {
    held = false;
    _settle();
  }

  /// What waits for a session, in order: the sender, the recipient and the
  /// delivery.
  final List<(String, String, void Function())> _queued = [];

  bool _due(AirNetwork a, AirNetwork b) =>
      (a.known.contains(b.keyPair.pub.hex) &&
          b.known.contains(a.keyPair.pub.hex)) ||
      ProximityUnderlay.values.any((u) =>
          a.trust[u] == TrustLevel.open && b.trust[u] == TrustLevel.open);

  /// Make every session due, each phone told the other is connected, and
  /// deliver what waited for it.
  void _settle() {
    if (!sessionsByRecognition || held) return;
    final all = _at.values.toList();
    for (var i = 0; i < all.length; i++) {
      for (var j = i + 1; j < all.length; j++) {
        final a = all[i], b = all[j];
        if (a._connected.containsKey(b.keyPair.pub.hex) || !_due(a, b)) {
          continue;
        }
        a._connect(b.keyPair.pub);
        b._connect(a.keyPair.pub);
        final pair = {a.keyPair.pub.hex, b.keyPair.pub.hex};
        final ready = [
          for (final q in _queued)
            if (pair.contains(q.$1) && pair.contains(q.$2)) q
        ];
        _queued.removeWhere(ready.contains);
        for (final q in ready) {
          Timer.run(q.$3);
        }
      }
    }
  }

  /// The app every phone in the air is attested with; null, unattested.
  final Application? application;

  final Map<String, AirNetwork> _at = {};

  /// [n] joined: it and every phone in the air are told of each other.
  void _joined(AirNetwork n) {
    if (sessionsByRecognition) return;
    for (final o in _at.values) {
      if (identical(o, n)) continue;
      o._connect(n.keyPair.pub);
      n._connect(o.keyPair.pub);
    }
  }

  /// [n] left: every phone in the air is told it is gone.
  void _left(AirNetwork n) {
    for (final o in _at.values) {
      o._disconnect(n.keyPair.pub);
      // A phone that it was near loses it, and finds it again if it comes
      // back.
      final pair = ([n.keyPair.pub.hex, o.keyPair.pub.hex]..sort()).join(' ');
      for (final u in ProximityUnderlay.values) {
        if (_met.remove('${u.name} $pair')) {
          o.onPeerLost?.call(n.keyPair.pub, u);
        }
      }
    }
  }

  int _next = 0;

  /// Each message not acknowledged yet, by its id, in order, with its
  /// recipient: "the layer keeps a delivered message until it is acknowledged,
  /// and delivers it again at restart otherwise" (GNA, Section 2.9).
  final Map<String, (String, void Function())> _kept = {};

  /// [n], a phone that came back, is delivered again what its app had not
  /// acknowledged when it left.
  void _again(AirNetwork n) {
    final waits = {for (final q in _queued) q.$3};
    for (final (to, deliver) in _kept.values.toList()) {
      if (to == n.keyPair.pub.hex && !waits.contains(deliver)) {
        Timer.run(deliver);
      }
    }
  }

  /// The pairs told of each other, per underlay: `<underlay> <hex> <hex>`.
  final Set<String> _met = {};

  /// Carry [payload], and return the id the sender's `send` gives it, which
  /// the recipient receives as its senderMessageId.
  String carry(PubKey from, PubKey to, Uint8List payload) {
    final n = _next++;
    final id = 'm$n';
    final sent = 's$n';
    void deliver() {
      final phone = _at[to.hex];
      phone?.onMessageReceived?.call(from, payload, id, sent, Underlay.pan);
    }

    _kept[id] = (to.hex, deliver);
    if (sessionsByRecognition &&
        !(_at[from.hex]?._connected.containsKey(to.hex) ?? false)) {
      _queued.add((from.hex, to.hex, deliver));
    } else {
      Timer.run(deliver);
    }
    return sent;
  }

  /// [n]'s trust on [u] changed: every pair now open at both is told of
  /// each other, once.
  void trustChanged(AirNetwork n, ProximityUnderlay u) {
    Timer.run(_settle);
    for (final o in _at.values) {
      if (identical(o, n)) continue;
      if (n.trust[u] != TrustLevel.open || o.trust[u] != TrustLevel.open) {
        continue;
      }
      final pair = ([n.keyPair.pub.hex, o.keyPair.pub.hex]..sort()).join(' ');
      if (!_met.add('${u.name} $pair')) continue;
      Timer.run(() {
        n.onPeerDiscovered?.call(o.keyPair.pub, u);
        o.onPeerDiscovered?.call(n.keyPair.pub, u);
      });
    }
  }
}

/// A [GlpNetwork] in the [Air], instantiated with its key pair, both
/// proximity underlays Closed until the program declares them open.
class AirNetwork extends GlpNetwork {
  final AirKeyPair keyPair;
  final Air air;
  final Map<ProximityUnderlay, TrustLevel> trust = {
    for (final u in ProximityUnderlay.values) u: TrustLevel.closed,
  };

  /// Each trust declaration, in order: `<underlay> <level>`.
  final List<String> declared = [];

  /// Told each trust declaration as it is made, after [declared] holds it.
  void Function()? onDeclared;

  /// The known peers the program declared, `declare(peer(K))`, by key hex.
  final Set<String> known = {};

  /// The known peers the program took off, `retire(peer(K))`, in order, by
  /// key hex.
  final List<String> forgotten = [];

  /// The addresses at which this layer observes its peers, by key hex,
  /// `observedPeerAddress(pk)`; none where a key is not here.
  final Map<String, String> observed = {};

  /// The agent's own public address and the fingerprint of its local
  /// network, `getPublicAddress()` and `networkIdentity()`; null where none.
  String? publicAddress;
  String? networkId;

  /// The rendezvous servers the program declared, `declare(rendezvous(K,
  /// A))`, as `<key hex> <address>`, and those it removed,
  /// `remove(rendezvous(K))`, by key hex, each in order.
  final List<String> serversPut = [];
  final List<String> serversRemoved = [];

  /// The places the program declared, with their radii, and those it
  /// removed, in order.
  final List<(String, double)> placesDeclared = [];
  final List<String> placesRemoved = [];

  /// The layer reports [event] of [place], as the platform's geofencing does.
  void placeEvent(String place, PlaceEvent event) =>
      onPlaceEvent?.call(place, event);

  /// The layer reports [pk] discovered, or lost, over the proximity underlay
  /// [u], as GNA's discovery does (`onPeerDiscovered`, `onPeerLost`).
  void discover(PubKey pk, ProximityUnderlay u) =>
      onPeerDiscovered?.call(pk, u);
  void lose(PubKey pk, ProximityUnderlay u) => onPeerLost?.call(pk, u);

  /// The layer reports a session with [pk] over the WAN made, or ended.
  void wanConnected(PubKey pk) =>
      _onConnected?.call(pk, Underlay.wan, air.application);
  void wanDisconnected(PubKey pk) =>
      onPeerDisconnected?.call(pk, Underlay.wan);

  AirNetwork(this.keyPair, this.air) {
    air._at[keyPair.pub.hex] = this;
    air._joined(this);
  }

  /// The peers reported connected, by key hex, in order.
  final Map<String, PubKey> _connected = {};

  void Function(PubKey pk, Underlay underlay, Application? application)?
      _onConnected;

  /// Set by the runtime once it binds the layer: told at once every peer
  /// connected before, then each as it connects.
  @override
  void Function(PubKey pk, Underlay underlay, Application? application)?
      get onPeerConnected => _onConnected;
  @override
  set onPeerConnected(
      void Function(PubKey pk, Underlay underlay, Application? application)?
          cb) {
    _onConnected = cb;
    if (cb == null) return;
    air._again(this);
    for (final pk in _connected.values) {
      cb(pk, Underlay.pan, air.application);
    }
  }

  void _connect(PubKey pk) {
    if (_connected.containsKey(pk.hex)) return;
    _connected[pk.hex] = pk;
    _onConnected?.call(pk, Underlay.pan, air.application);
  }

  void _disconnect(PubKey pk) {
    if (_connected.remove(pk.hex) == null) return;
    onPeerDisconnected?.call(pk, Underlay.pan);
  }

  /// This phone leaves the air, as a phone whose app is terminated: nothing
  /// is delivered to it after, and a phone of the same key may join.
  void leave() {
    if (identical(air._at[keyPair.pub.hex], this)) {
      air._at.remove(keyPair.pub.hex);
      air._left(this);
    }
  }

  @override
  PubKey getIdentity() => keyPair.pub;

  @override
  Future<String> send(PubKey pk, Uint8List payload) =>
      Future.value(air.carry(keyPair.pub, pk, payload));

  @override
  void setTrustLevel(ProximityUnderlay underlay, TrustLevel level) {
    declared.add('${underlay.name} ${level.name}');
    trust[underlay] = level;
    air.trustChanged(this, underlay);
    onDeclared?.call();
  }

  @override
  void acknowledge(String messageId) => air._kept.remove(messageId);
  @override
  void putKnownPeer(PubKey pk) {
    known.add(pk.hex);
    Timer.run(air._settle);
  }

  @override
  void removeKnownPeer(PubKey pk) {
    known.remove(pk.hex);
    forgotten.add(pk.hex);
  }
  @override
  bool isPeerReachable(PubKey pk) => air.sessionsByRecognition
      ? _connected.containsKey(pk.hex)
      : air._at.containsKey(pk.hex);
  @override
  List<Underlay> peerUnderlays(PubKey pk) => const [Underlay.pan];
  @override
  // The layer holds the private key and signs: the runtime signs by it, for
  // the certificate its compiler writes and sign/3 (the GLP paper f265fec,
  // "Identity and signature").
  Uint8List sign(Uint8List message) =>
      PersonIdentity(keyPair.pub, keyPair.priv).sign(message);
  @override
  bool verify(PubKey signer, Uint8List message, Uint8List signature) =>
      PersonIdentity.verify(signer, message, signature);
  @override
  List<DiscoveredPeer> getPeers() => const [];
  @override
  String? getPublicAddress() => publicAddress;
  @override
  String? networkIdentity() => networkId;
  @override
  void putPeerAddress(PubKey pk, String address) {}
  @override
  String? observedPeerAddress(PubKey pk) => observed[pk.hex];
  @override
  void punchUdp(String address) {}
  @override
  void putRendezvousServer(PubKey pk, String address) =>
      serversPut.add('${pk.hex} $address');
  @override
  void removeRendezvousServer(PubKey pk) => serversRemoved.add(pk.hex);
  @override
  // The place is registered about the centre given, or about where the
  // device is, here the origin, where none is given.
  Future<PlaceCentre?> declarePlace(
      String place, PlaceCentre? centre, double radiusMetres) {
    placesDeclared.add((place, radiusMetres));
    return Future.value(
        centre ?? const PlaceCentre(latitude: 0, longitude: 0));
  }

  @override
  Future<void> removePlace(String place) {
    placesRemoved.add(place);
    return Future.value();
  }
}

