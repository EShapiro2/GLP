/// The tester's harness on the networking layer (programs/phones/harness;
/// lib/tester_host.dart), on one phone in the [Air], whose layer records what
/// it is asked: the harness makes the operating system's declarations at its
/// start, tells each element of its watches, and does each act of the tester
/// by one seam call, telling what it finds (programs/self.glp, "Networking
/// seam"; IGLP, Definition "Retire an Agent").
///
/// - At the start: each rendezvous server and each peer named declared, the
///   trust of pan and lan closed, and the watches nearby(pan), nearby(lan),
///   reachable, public_address and network declared, each element told.
/// - Forget, `retire(peer(K))`, removeKnownPeer: `forgotten(K)`.
/// - Remember, `declare(peer(K))`, putKnownPeer: `remembered(K)`.
/// - Peer address, `peer_address(K, A)`, observedPeerAddress.
/// - Peer app, `peer_app(K, A)`, the session the layer reported.
/// - My address, the two watches declared again, each told from the
///   layer's present value.
/// - Remove rendezvous, `remove(rendezvous(K))`, removeRendezvousServer.
/// - Declare place and Remove place, `declare(place(P, R, E))` and
///   `remove(place(P))`, declarePlace, onPlaceEvent and removePlace, the
///   place's stream told event by event and its closing.
@Timeout.none
library;

import 'dart:async';

import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/superapp_host.dart';
import 'package:glp_multiagent/tester_host.dart';
import 'package:glp_multiagent/ui_runtime/term.dart' show GAtom, formatTerm;
import 'package:glp_runtime/multiagent/agent_runtime.dart' show refreshGrant;
import 'package:glp_runtime/multiagent/glp_network.dart';
import 'package:glp_runtime/multiagent/simulation_network.dart'
    show generateKeyPair;

import 'helpers/air.dart';
import 'programs_dir.dart';

/// The tester's phone: its host, its layer, and what the harness told.
class _Phone {
  final SuperAppHost host;
  final AirNetwork net;
  final List<String> notices = [];
  final List<String> errors = [];
  final List<(bool Function(), Completer<void>)> _waits = [];

  _Phone(this.host, this.net) {
    host.onUserOutput = (t) {
      notices.add(testerNoticeText(t));
      _check();
    };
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

  void _check() => _waits.removeWhere((w) {
        if (!w.$1()) return false;
        w.$2.complete();
        return true;
      });

  /// Once [notice] has been told.
  Future<void> told(String notice) => until(() => notices.contains(notice));

  /// Once [test] holds.
  Future<void> until(bool Function() test) {
    if (test()) return Future.value();
    final c = Completer<void>();
    _waits.add((test, c));
    return c.future;
  }
}

/// [s] as a notice writes it: an atom, quoted where it must be.
String _q(String s) => formatTerm(GAtom(s));

void main() {
  final programs = programsDir();
  late _Phone t;
  final peer = generateKeyPair().pub;
  final stranger = generateKeyPair().pub.hex;
  final server = generateKeyPair().pub.hex;
  final directory = generateKeyPair().pub.hex;
  late String me;

  setUpAll(() async {
    final kp = generateKeyPair();
    me = kp.pub.hex;
    final net = AirNetwork(kp, Air())
      ..publicAddress = '5.6.7.8:1000'
      ..networkId = 'net-a';
    final host = testerHost(
      agentId: 'tester',
      program: '$programs/phones/harness',
      rootSelfGlpPath: '$programs/self.glp',
      network: net,
      known: [peer.hex],
      services: [
        (kind: ServiceKind.rendezvous, key: server, address: '9.9.9.9:9516'),
        (kind: ServiceKind.directory, key: directory, address: '9.9.9.9:9517'),
      ],
      installedApp: airApp,
    );
    t = _Phone(host, net);
    await host.start();
  });

  tearDownAll(() => t.host.dispose());

  test('at the start: the servers and peers declared, both trusts closed, '
      'and the watches told from the present values', () async {
    await t.told('tester(${_q(me)})');
    await t.told("public_address(address('5.6.7.8:1000'))");
    await t.told("network(attached('net-a'))");
    expect(t.net.known, {peer.hex});
    expect(t.net.serversPut, ['$server 9.9.9.9:9516'],
        reason: 'the rendezvous server is declared, the directory is not');
    await t.until(() => t.net.declared.length == 2);
    expect(t.net.declared, ['pan closed', 'lan closed']);
    expect(t.errors, isEmpty);
  });

  test('the agents nearby and the WAN reaches are told as the layer reports '
      'them', () async {
    t.net.discover(peer, ProximityUnderlay.lan);
    await t.told('nearby(lan, seen(${_q(peer.hex)}))');
    t.net.lose(peer, ProximityUnderlay.lan);
    await t.told('nearby(lan, gone(${_q(peer.hex)}))');
    t.net.wanConnected(peer);
    await t.told('reach(connected(${_q(peer.hex)}))');
  });

  test('Peer app tells the session the layer holds with the peer, and none '
      'where it holds none', () async {
    await t.host.act(TesterActs.peerApp(peer.hex));
    await t.told("peer_app(${_q(peer.hex)}, app('TEAM', 'app.grassroots', 1))");
    t.net.wanDisconnected(peer);
    await t.told('reach(lost(${_q(peer.hex)}))');
    await t.host.act(TesterActs.peerApp(peer.hex));
    await t.told('peer_app(${_q(peer.hex)}, none)');
  });

  test('Peer address tells the address the layer observes, or none', () async {
    t.net.observed[peer.hex] = '1.2.3.4:5000';
    await t.host.act(TesterActs.peerAddress(peer.hex));
    await t.told("peer_address(${_q(peer.hex)}, address('1.2.3.4:5000'))");
    await t.host.act(TesterActs.peerAddress(stranger));
    await t.told('peer_address(${_q(stranger)}, none)');
  });

  test('Refresh, which the runtime grants at a restart, draws nothing and '
      'leaves the acts after it answered', () async {
    await t.host.act(refreshGrant);
    final other = generateKeyPair().pub.hex;
    await t.host.act(TesterActs.peerAddress(other));
    await t.told('peer_address(${_q(other)}, none)');
    expect(t.errors, isEmpty);
  });

  test('Forget retires the peer, off the known peers; Remember declares it '
      'again', () async {
    await t.host.act(TesterActs.forget(peer.hex));
    await t.told('forgotten(${_q(peer.hex)})');
    await t.until(() => t.net.forgotten.isNotEmpty);
    expect(t.net.forgotten, [peer.hex]);
    expect(t.net.known, isEmpty);
    await t.host.act(TesterActs.remember(peer.hex));
    await t.told('remembered(${_q(peer.hex)})');
    await t.until(() => t.net.known.contains(peer.hex));
  });

  test('My address tells the present address and network again', () async {
    t.net
      ..publicAddress = '5.6.7.8:2000'
      ..networkId = 'net-b';
    await t.host.act(TesterActs.myAddress());
    await t.told("public_address(address('5.6.7.8:2000'))");
    await t.told("network(attached('net-b'))");
  });

  test('Remove rendezvous takes the server off', () async {
    await t.host.act(TesterActs.removeRendezvous(server));
    await t.told('rendezvous_removed(${_q(server)})');
    await t.until(() => t.net.serversRemoved.isNotEmpty);
    expect(t.net.serversRemoved, [server]);
  });

  test('Declare place tells each event of the place, and Remove place closes '
      'its stream', () async {
    await t.host.act(TesterActs.declarePlace('home', 100));
    await t.told('place_declared(home, 100)');
    await t.until(() => t.net.placesDeclared.isNotEmpty);
    expect(t.net.placesDeclared, [('home', 100.0)]);
    t.net.placeEvent('home', PlaceEvent.unobservable);
    await t.told('place_event(home, unobservable)');
    t.net.placeEvent('home', PlaceEvent.observable);
    await t.told('place_event(home, observable)');
    await t.host.act(TesterActs.removePlace('home'));
    await t.told('place_removed(home)');
    await t.told('place_closed(home)');
    expect(t.net.placesRemoved, ['home']);
    expect(t.errors, isEmpty);
  });
}
