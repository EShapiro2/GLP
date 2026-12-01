/// The person's acts on the networking layer, for a tester on the phones,
/// on the Grassroots App's real entry: one phone, a [SuperAppHost] over an
/// [AirNetwork] that records what the layer is asked, its person acting on
/// home's request form as on a phone.  Each act is done by the operating
/// system (programs/social/graph/core/layer.glp), which reaches a function of
/// the GLP Networking API through a seam predicate and tells the person what
/// it finds, as a notice on the screen:
///
/// - Forget, `remove(peer(K))`, removeKnownPeer: `forgotten(K)`.
/// - Remember, `declare(peer(K))`, putKnownPeer: `remembered(K)`, undoing
///   Forget, which nothing else undoes.
/// - Peer address, `peer_address(K, A)`, observedPeerAddress:
///   `peer_address(K, address(S))` or `peer_address(K, none)`.
/// - My address, `declare(public_address(S))` and `declare(network(N))`,
///   getPublicAddress and networkIdentity: `my_address(A, W)`.
/// - Remove rendezvous, `remove(rendezvous(K))`, removeRendezvousServer:
///   `rendezvous_removed(K)`.
/// - Declare place, `declare(place(P, R, E))`, declarePlace and onPlaceEvent:
///   `place_declared(P, R)`, then `place_event(P, Event)` for each event,
///   and `place_closed(P)` when the stream closes.
/// - Remove place, `remove(place(P))`, removePlace: `place_removed(P)`.
/// - Declare place and Remove place with the empty name: refused,
///   `rejected(declare_place)` and `rejected(remove_place)`.
/// - Reachability, `peer_reachable(K, R)` and `peer_underlays(K, Us)`,
///   isPeerReachable and peerUnderlays: `reachability(K, R, Us)`.
/// - Scan, `discovered_peers(pan, Ps)` and `discovered_peers(lan, Ls)`,
///   {pan,lan}.getPeers(): `scanned(pan, Ps)` and `scanned(lan, Ls)`.
///
/// peer_reachable/2, peer_underlays/2 and discovered_peers/2 are not in the
/// papers (programs/self.glp); they are added for a tester on the phones.
library;

import 'dart:async';

import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/manifests/superapp_ui.dart';
import 'package:glp_multiagent/superapp_host.dart';
import 'package:glp_multiagent/ui_runtime/bridge.dart';
import 'package:glp_multiagent/ui_runtime/runtime.dart';
import 'package:glp_multiagent/ui_runtime/term.dart';
import 'package:glp_runtime/multiagent/glp_network.dart';
import 'package:glp_runtime/multiagent/simulation_network.dart'
    show generateKeyPair;

import 'helpers/air.dart';
import 'programs_dir.dart';

/// One phone: the app's host, its network, and what its person sees.
class _Phone {
  final SuperAppHost host;
  final AirNetwork net;
  final List<String> errors = [];
  final List<(bool Function(), Completer<void>)> _waits = [];

  _Phone(this.host, this.net) {
    host.ui.onChange = _changed;
    host.onOutput = (line) {
      if (line.startsWith('[ERROR]') || line.contains('ABORT')) {
        errors.add(line);
        for (final (_, c) in _waits) {
          c.completeError(StateError(line));
        }
        _waits.clear();
      }
    };
  }

  UiRuntime get ui => host.ui;

  void _changed() => _waits.removeWhere((w) {
        if (!w.$1()) return false;
        w.$2.complete();
        return true;
      });

  /// Once [test] holds of what the person sees.
  Future<void> until(bool Function() test) {
    if (test()) return Future.value();
    final c = Completer<void>();
    _waits.add((test, c));
    return c.future;
  }

  /// What the operating system and the agent told the person, each notice's
  /// content as text.
  List<String> notices() {
    final v = ui.bridge.construct(0)?.view;
    return [
      if (v is GList)
        for (final m in v.items) _plain(ctorArgs(m).$2[2])
    ];
  }

  /// Home's request form.
  OpenConstruct? form() {
    for (final c in ui.bridge.constructs) {
      if (c.id != 0 && formatTerm(c.widget).startsWith('input_box(menu(')) {
        return c;
      }
    }
    return null;
  }

  /// One request on home's form, as the person sends it.
  void request(GTerm r) {
    final f = form()!;
    ui.bridge.grant(f.id, questionAt(f.view)!, r);
  }
}

/// [t] as text, an atom or a string by its name, unquoted.
String _plain(GTerm t) => switch (t) {
      GAtom(:final name) => name,
      GString(:final value) => value,
      GList(:final items) => '[${items.map(_plain).join(', ')}]',
      GStruct(:final functor, :final args) =>
        '$functor(${args.map(_plain).join(', ')})',
      _ => formatTerm(t),
    };

void main() {
  final programs = programsDir();
  late _Phone alice;
  // A peer's key and a rendezvous server's, 64 hex characters each.
  final peer = generateKeyPair().pub.hex;
  final server = generateKeyPair().pub.hex;

  setUpAll(() async {
    final kp = generateKeyPair();
    final net = AirNetwork(kp, Air());
    final host = SuperAppHost(
      agentId: 'alice',
      program: '$programs/social/graph/core',
      rootSelfGlpPath: '$programs/self.glp',
      network: net,
      manifest: superappManifest,
    );
    alice = _Phone(host, net);
    await host.start();
    await alice.until(() => alice.form() != null);
  });

  tearDownAll(() => alice.host.dispose());

  test('home offers the acts on the networking layer: Forget, Remember, Peer address, '
      'My address, Remove rendezvous, Declare place, Remove place, '
      'Reachability and Scan',
      () {
    expect(
        formatTerm(alice.form()!.widget),
        endsWith("button(unlist), "
            "form(forget, [field('PeerKey', peer)]), "
            "form(remember, [field('PeerKey', peer)]), "
            "form(peer_address, [field('PeerKey', peer)]), "
            'button(my_address), '
            "form(remove_rendezvous, [field('ServerKey', peer)]), "
            "form(declare_place, [field('PlaceName', text), field('Radius', number)]), "
            "form(remove_place, [field('PlaceName', text)]), "
            "form(reachability, [field('PeerKey', peer)]), "
            'button(scan)]))'));
  });

  test('Forget: the peer is taken off the known peers, removeKnownPeer, and '
      'the person is told forgotten(K)', () async {
    alice.request(GStruct('forget', [GString(peer)]));
    await alice.until(() => alice.notices().contains('forgotten($peer)'));
    expect(alice.net.forgotten, [peer]);
    expect(alice.errors, isEmpty);
  }, timeout: const Timeout(Duration(minutes: 2)));

  test('Remember: the peer is a known peer again, putKnownPeer, and the '
      'person is told remembered(K)', () async {
    expect(alice.net.known, isNot(contains(peer)));
    alice.request(GStruct('remember', [GString(peer)]));
    await alice.until(() => alice.notices().contains('remembered($peer)'));
    await alice.until(() => alice.net.known.contains(peer));
    expect(alice.errors, isEmpty);
  }, timeout: const Timeout(Duration(minutes: 2)));

  test('Peer address: the address at which the layer observes the peer, '
      'observedPeerAddress, or none', () async {
    alice.request(GStruct('peer_address', [GString(peer)]));
    await alice.until(() => alice.notices().contains('peer_address($peer, none)'));
    alice.net.observed[peer] = '203.0.113.7:4433';
    alice.request(GStruct('peer_address', [GString(peer)]));
    await alice.until(() => alice.notices()
        .contains('peer_address($peer, address(203.0.113.7:4433))'));
    expect(alice.errors, isEmpty);
  }, timeout: const Timeout(Duration(minutes: 2)));

  test('My address: the public address, getPublicAddress, and the local '
      'network, networkIdentity, none where the layer knows none', () async {
    alice.request(const GAtom('my_address'));
    await alice.until(() => alice.notices().contains('my_address(none, none)'));
    alice.net.publicAddress = '198.51.100.2:5000';
    alice.net.networkId = 'f1ngerpr1nt';
    alice.request(const GAtom('my_address'));
    await alice.until(() => alice.notices().contains(
        'my_address(address(198.51.100.2:5000), attached(f1ngerpr1nt))'));
    expect(alice.errors, isEmpty);
  }, timeout: const Timeout(Duration(minutes: 2)));

  test('Remove rendezvous: the server is removed, removeRendezvousServer, and '
      'the person is told rendezvous_removed(K)', () async {
    alice.request(GStruct('remove_rendezvous', [GString(server)]));
    await alice
        .until(() => alice.notices().contains('rendezvous_removed($server)'));
    expect(alice.net.serversRemoved, [server]);
    expect(alice.errors, isEmpty);
  }, timeout: const Timeout(Duration(minutes: 2)));

  test('Declare place and Remove place: declarePlace, each event the layer '
      'reports, onPlaceEvent, told as it comes, and removePlace closing the '
      'stream', () async {
    alice.request(GStruct('declare_place', [GString('home'), GInt(100)]));
    await alice.until(() => alice.notices().contains('place_declared(home, 100)'));
    await alice.until(() => alice.net.placesDeclared.isNotEmpty);
    expect(alice.net.placesDeclared, [('home', 100.0)]);
    alice.net.placeEvent('home', PlaceEvent.entered);
    await alice.until(() => alice.notices().contains('place_event(home, entered)'));
    alice.net.placeEvent('home', PlaceEvent.exited);
    await alice.until(() => alice.notices().contains('place_event(home, exited)'));
    alice.request(GStruct('remove_place', [GString('home')]));
    await alice.until(() => alice.notices().contains('place_removed(home)'));
    await alice.until(() => alice.notices().contains('place_closed(home)'));
    expect(alice.net.placesRemoved, ['home']);
    expect(alice.errors, isEmpty);
  }, timeout: const Timeout(Duration(minutes: 2)));

  test('Reachability: whether the layer reaches the peer, isPeerReachable, '
      'and over which underlays, peerUnderlays', () async {
    alice.request(GStruct('reachability', [GString(peer)]));
    await alice.until(() =>
        alice.notices().contains('reachability($peer, unreachable, [])'));
    // A phone in the air is reached over the PAN.
    final bob = AirNetwork(generateKeyPair(), alice.net.air);
    final b = bob.keyPair.pub.hex;
    alice.request(GStruct('reachability', [GString(b)]));
    await alice
        .until(() => alice.notices().contains('reachability($b, reachable, [pan])'));
    bob.leave();
    expect(alice.errors, isEmpty);
  }, timeout: const Timeout(Duration(minutes: 2)));

  test('Scan: the agents nearby the layer finds on each proximity underlay, '
      '{pan,lan}.getPeers()', () async {
    alice.request(const GAtom('scan'));
    await alice.until(() => alice.notices().contains('scanned(pan, [])'));
    await alice.until(() => alice.notices().contains('scanned(lan, [])'));
    final near = generateKeyPair().pub;
    final far = generateKeyPair().pub;
    alice.net.discovered
      ..add(DiscoveredPeer(near, ProximityUnderlay.pan))
      ..add(DiscoveredPeer(far, ProximityUnderlay.lan))
      ..add(DiscoveredPeer(near, ProximityUnderlay.lan));
    alice.request(const GAtom('scan'));
    await alice
        .until(() => alice.notices().contains('scanned(pan, [${near.hex}])'));
    await alice.until(() => alice.notices()
        .contains('scanned(lan, [${far.hex}, ${near.hex}])'));
    expect(alice.errors, isEmpty);
  }, timeout: const Timeout(Duration(minutes: 2)));

  test('Declare place and Remove place refuse the empty name, and the layer '
      'is not asked', () async {
    final declared = alice.net.placesDeclared.length;
    final removed = alice.net.placesRemoved.length;
    alice.request(GStruct('declare_place', [GString(''), GInt(50)]));
    await alice
        .until(() => alice.notices().contains('rejected(declare_place)'));
    alice.request(GStruct('remove_place', [GString('')]));
    await alice.until(() => alice.notices().contains('rejected(remove_place)'));
    expect(alice.notices(), isNot(contains('place_declared(, 50)')));
    expect(alice.notices(), isNot(contains('place_removed()')));
    expect(alice.net.placesDeclared, hasLength(declared));
    expect(alice.net.placesRemoved, hasLength(removed));
    expect(alice.errors, isEmpty);
  }, timeout: const Timeout(Duration(minutes: 2)));
}
