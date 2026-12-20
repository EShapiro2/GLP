import 'dart:async';
import 'dart:io' show InternetAddress, RawDatagramSocket, RawSocketEvent;

import 'package:cryptography/cryptography.dart';
import 'package:flutter/services.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:shared_preferences/shared_preferences.dart';
import 'package:redux/redux.dart';
import 'package:sodium_libs/sodium_libs_sumo.dart';

import 'package:grassroots_networking/src/grassroots_network.dart';
import 'package:grassroots_networking_core/src/models/identity.dart';
import 'package:grassroots_networking_core/src/models/underlay.dart';
import 'package:grassroots_networking_core/src/store/store.dart';
import 'package:grassroots_networking_core/src/transport/local_network.dart';

import 'helpers/event_waits.dart';
import 'helpers/fake_nsd.dart';
import 'helpers/sodium_test_bootstrap.dart';

/// Hermetic host candidates (see the glare test).
Future<List<InternetAddress>> _loopbackHostAddresses() async =>
    [InternetAddress.loopbackIPv4];

/// A known peer that comes back on the LAN at a new address is dialed there
/// (GNA, LAN: "A matched instance yields an address, and contact proceeds";
/// Implementation Notes: "the heartbeat redials a known peer unreachable on
/// the LAN from the instances DNS-SD has resolved").
///
/// Device run 10 (2026-12-19, p2-networking-acts step 6): Bob's Wi-Fi went
/// off and on, his UDP transport was rebound on a new port and his instance
/// resolved there; Alice, the deterministic initiator, kept re-associating
/// the path to his old port from her instance cache, and that dead path,
/// standing with no session, kept her from dialing the new one, both when it
/// resolved and on every heartbeat after, for 8.5 minutes.
///
/// Fix round 1 (2026-12-19): Bob's instances of the ports he had left were
/// still served, and resolved before or after his live one in any order
/// (Alice's restarts at 17:35:23 and 17:37:05, Bob's key supplied at
/// 17:38:03).  A dial of the peer sends its handshake to every address its
/// instances resolved to, the reply from the live one completing it, and a
/// path is not moved while its handshake is in flight.
void main() {
  TestWidgetsFlutterBinding.ensureInitialized();

  late SodiumSumo sodium;
  setUpAll(() async {
    sodium = await initTestSodium();
  });

  setUp(() {
    SharedPreferences.setMockInitialValues({});
    final messenger =
        TestDefaultBinaryMessengerBinding.instance.defaultBinaryMessenger;
    messenger.setMockMethodCallHandler(
      const MethodChannel('dev.fluttercommunity.plus/connectivity'),
      (call) async => ['wifi'],
    );
    messenger.setMockStreamHandler(
      const EventChannel('dev.fluttercommunity.plus/connectivity_status'),
      MockStreamHandler.inline(onListen: (arguments, events) {}),
    );
  });

  Future<GrassrootsIdentity> identityFromSeed(int fill) async {
    final seed = Uint8List.fromList(List.filled(32, fill));
    return GrassrootsIdentity.create(
      keyPair: await Ed25519().newKeyPairFromSeed(seed),
    );
  }

  String hex(Uint8List key) =>
      key.map((byte) => byte.toRadixString(16).padLeft(2, '0')).join();

  /// The deterministic initiator, the smaller key, and its peer.
  Future<(GrassrootsIdentity, GrassrootsIdentity)> pair(int a, int b) async {
    final sorted = [await identityFromSeed(a), await identityFromSeed(b)]
      ..sort((x, y) => hex(x.publicKey).compareTo(hex(y.publicKey)));
    return (sorted.first, sorted.last);
  }

  /// A node with its local prefixes placing the loopback within them, so
  /// that an instance's address is LAN contact and its path the LAN
  /// session's (decision 8), and [known] known by key alone.  Where it
  /// listens is its IPv4 host candidate.
  Future<(GrassrootsNetwork, String)> startNode(
      GrassrootsIdentity id, GrassrootsIdentity? known,
      {Future<List<InternetAddress>> Function()? hosts}) async {
    final store = Store<AppState>(
      appReducer,
      initialState: const AppState(),
    );
    final reader = LoopbackHostReader();
    final network = GrassrootsNetwork(
      identity: id,
      underlays: const {Underlay.lan, Underlay.wan},
      store: store,
      sodium: sodium,
      localHostAddressReader: hosts ?? reader.call,
      localNetworkReader: () async => localNetworkFromPrefixes(
          [localPrefixOf(InternetAddress('127.0.0.1'))]),
      config: const GrassrootsNetworkConfig(
        announceInterval: Duration(minutes: 30),
      ),
    );
    expect(await network.initialize(), isTrue,
        reason: 'UDP must initialize on loopback');
    addTearDown(network.dispose);
    // The local network is injected, not read from the machine: a host with
    // only loopback and link-local addresses has no fingerprint (Dan,
    // 2026-12-20), and a wait on one would never end there.  Until
    // 2026-12-20 the machine's own read was waited on by its fingerprint.
    await network.debugLocalNetworkRead;
    store.dispatch(LocalNetworkChangedAction(localNetworkFromPrefixes(
        [localPrefixOf(InternetAddress('127.0.0.1'))])));
    if (known != null) network.putKnownPeer(known.publicKey);
    if (hosts != null) return (network, '');
    await reader.read;
    final listening = network
        .debugLocalCandidates()
        .singleWhere((candidate) => candidate.startsWith('127.0.0.1:'));
    return (network, listening);
  }

  /// The dialer, [peer] known to it by key alone.
  Future<GrassrootsNetwork> startDialer(
      GrassrootsIdentity id, GrassrootsIdentity peer) async =>
      (await startNode(id, peer, hosts: _loopbackHostAddresses)).$1;

  /// Completes once [dialer] reaches [peer] over the LAN: its session there
  /// authenticated and attested.
  Future<void> reachedOverLan(
          GrassrootsNetwork dialer, GrassrootsIdentity peer) =>
      stateWhere(dialer.store,
          (_) => dialer.peerUnderlays(peer.publicKey).contains(Underlay.lan));

  /// A socket on the loopback standing for the peer's UDP port behind one of
  /// its instances: its address, and a future that completes with the first
  /// datagram the layer sends it.  It answers nothing, as a port the peer has
  /// left answers nothing.
  Future<(String, Future<void>)> port() async {
    final socket =
        await RawDatagramSocket.bind(InternetAddress.loopbackIPv4, 0);
    addTearDown(socket.close);
    final reached = Completer<void>();
    socket.listen((event) {
      if (event == RawSocketEvent.read &&
          socket.receive() != null &&
          !reached.isCompleted) {
        reached.complete();
      }
    });
    return ('127.0.0.1:${socket.port}', reached.future);
  }

  /// The peer's token of the slot after this one: the name its instance
  /// takes once the slot turns, matched as an adjacent slot's.
  String nextSlotToken(GrassrootsIdentity id) =>
      GrassrootsIdentity.deriveLanTokenForSlot(
          id.publicKey, GrassrootsIdentity.currentBleSlot() + 1);

  // Changed in fix round 1 (ruling 2, "a path is never moved while its
  // handshake is in flight"): this test asserted that the path moved to the
  // new address at once; it now asserts that the path stays and that the
  // handshake in flight reaches the new address all the same.
  test(
      'a known peer\'s instance resolved at a new address is sent the '
      'handshake in flight, its path at the old address not moved',
      timeout: Timeout.none, () async {
    final (dialerId, peerId) = await pair(0x81, 0x82);
    final dialer = await startDialer(dialerId, peerId);
    final lanPath = 'lan/${hex(peerId.publicKey)}';

    // The peer at its old port: matched and dialed; nothing answers.
    final (oldAddress, oldReached) = await port();
    dialer.debugResolveLanInstance(peerId.lanToken, oldAddress);
    await oldReached;
    expect(dialer.debugUdpPeerIdForAddress(oldAddress), lanPath);
    expect(dialer.debugHasIpSession(peerId.publicKey), isFalse);

    // The peer's instance resolves at its new port while the handshake is
    // in flight: the path stays where it is, and the handshake goes to the
    // new address too.
    final (newAddress, newReached) = await port();
    dialer.debugResolveLanInstance(nextSlotToken(peerId), newAddress);
    expect(dialer.debugUdpPeerIdForAddress(oldAddress), lanPath,
        reason: 'a path is not moved while its handshake is in flight');
    expect(dialer.debugUdpPeerIdForAddress(newAddress), isNull);
    await newReached;
  });

  test(
      'the heartbeat redials a known peer at its latest resolved instance, '
      'not at an earlier one',
      timeout: Timeout.none, () async {
    final (dialerId, peerId) = await pair(0x83, 0x84);
    final dialer = await startDialer(dialerId, peerId);
    final lanPath = 'lan/${hex(peerId.publicKey)}';

    final (oldAddress, oldReached) = await port();
    dialer.debugResolveLanInstance(peerId.lanToken, oldAddress);
    await oldReached;
    final (newAddress, _) = await port();
    dialer.debugResolveLanInstance(nextSlotToken(peerId), newAddress);

    // The path goes, as the liveness sweep takes it.
    await dialer.debugDropIpPath(Underlay.lan, peerId.publicKey);
    expect(dialer.debugUdpPeerIdForAddress(oldAddress), isNull);
    expect(dialer.debugUdpPeerIdForAddress(newAddress), isNull);

    // The sweep's dials are made as it starts; its path stands at the
    // instance resolved last.
    final sweep = dialer.debugSweepKnownPeers();
    expect(dialer.debugUdpPeerIdForAddress(newAddress), lanPath,
        reason: 'the redial must dial the instance the peer resolved to '
            'last, not the one it left');
    expect(dialer.debugUdpPeerIdForAddress(oldAddress), isNull);
    await sweep;
  });
  /// Run 10, Alice's restart at 17:35:23 (`alice-acts.log:181966-181975`):
  /// Bob already known, his live instance resolves first, at the port he
  /// holds, and his instances of two ports he has left resolve after it, the
  /// second under its renamed name, which carries the same token.
  test(
      'run 10 at 17:35:23: the live instance resolved first and two dead '
      'ones after it, the dialer reaches the peer at the live one',
      timeout: Timeout.none, () async {
    final (dialerId, peerId) = await pair(0x85, 0x86);
    final dialer = await startDialer(dialerId, peerId);
    final (_, live) = await startNode(peerId, dialerId);
    final (deadA, _) = await port();
    final (deadB, _) = await port();

    dialer.debugResolveLanInstance(nextSlotToken(peerId), live);
    dialer.debugResolveLanInstance(peerId.lanToken, deadA);
    dialer.debugResolveLanInstance(peerId.lanToken, deadB);
    await reachedOverLan(dialer, peerId);
    expect(dialer.debugUdpPeerIdForAddress(live),
        'lan/${hex(peerId.publicKey)}');
  });

  /// Run 10, Alice's restart at 17:37:05 and Bob's key supplied at 17:38:03
  /// (`alice-acts.log:201697-201702`, `:213736-213738`): the three instances
  /// resolve while Bob is not known, in the same order, and are matched when
  /// his key comes.
  test(
      'run 10 at 17:38:03: instances resolved before the key, the live one '
      'first, the dialer reaches the peer at the live one once it knows it',
      timeout: Timeout.none, () async {
    final (dialerId, peerId) = await pair(0x87, 0x88);
    final (dialer, _) = await startNode(dialerId, null);
    final (_, live) = await startNode(peerId, dialerId);
    final (deadA, _) = await port();
    final (deadB, _) = await port();

    dialer.debugResolveLanInstance(nextSlotToken(peerId), live);
    dialer.debugResolveLanInstance(peerId.lanToken, deadA);
    dialer.debugResolveLanInstance(peerId.lanToken, deadB);
    dialer.putKnownPeer(peerId.publicKey);
    await reachedOverLan(dialer, peerId);
  });

  test(
      'instances resolved before the key, a dead one first and one after the '
      'live one, the dialer reaches the peer at the live one',
      timeout: Timeout.none, () async {
    final (dialerId, peerId) = await pair(0x89, 0x8a);
    final (dialer, _) = await startNode(dialerId, null);
    final (_, live) = await startNode(peerId, dialerId);
    final (deadA, _) = await port();
    final (deadB, _) = await port();

    dialer.debugResolveLanInstance(peerId.lanToken, deadA);
    dialer.debugResolveLanInstance(nextSlotToken(peerId), live);
    dialer.debugResolveLanInstance(peerId.lanToken, deadB);
    dialer.putKnownPeer(peerId.publicKey);
    await reachedOverLan(dialer, peerId);
    expect(dialer.debugUdpPeerIdForAddress(live),
        'lan/${hex(peerId.publicKey)}',
        reason: 'the reply from the live port keys the path to it');
  });

  /// Device run 12 (2026-12-20, concern 2): after six of Bob's Wi-Fi returns
  /// Alice's handshake went to thirteen cached ports of his, twelve of them
  /// dead.  Dan, 2026-12-20: "if a newer one works, delete the old ones".  A
  /// LAN session made with a peer at one address removes every other address
  /// its instances resolved to, from the cache and from the handshake's
  /// fan-out, and closes what stands at them: here the reverse entry the
  /// path left at the dead port it was dialed at, when the reply from the
  /// live port keyed it there (run 13, Alice at 02:53:17.393: the path at
  /// :50035, the session made at :41341).
  test(
      'a LAN session made with a known peer at one address removes every '
      'other address its instances resolved to, and what stands at them',
      timeout: Timeout.none, () async {
    final (dialerId, peerId) = await pair(0x8f, 0x90);
    final (dialer, _) = await startNode(dialerId, null);
    final (_, live) = await startNode(peerId, dialerId);
    final (deadA, _) = await port();
    final (deadB, _) = await port();
    final lanPath = 'lan/${hex(peerId.publicKey)}';

    // Dialed at the dead port resolved first, its handshake also to the
    // live port and to the dead one resolved after it.
    dialer.debugResolveLanInstance(peerId.lanToken, deadA);
    dialer.debugResolveLanInstance(nextSlotToken(peerId), live);
    dialer.debugResolveLanInstance(peerId.lanToken, deadB);
    dialer.putKnownPeer(peerId.publicKey);
    expect(dialer.debugUdpPeerIdForAddress(deadA), lanPath);
    expect(dialer.debugLanAddressesOf(peerId.publicKey),
        unorderedEquals([deadA, live, deadB]));

    await reachedOverLan(dialer, peerId);
    expect(dialer.debugUdpPeerIdForAddress(live), lanPath);
    expect(dialer.debugLanAddressesOf(peerId.publicKey), [live],
        reason: 'the addresses other than the one the session was made at '
            'leave the cache and the handshake\'s fan-out');
    expect(dialer.debugUdpPeerIdForAddress(deadA), isNull,
        reason: 'nothing stands at a dead address once the session is made '
            'at another');
    expect(dialer.debugUdpPeerIdForAddress(deadB), isNull);
  });

  test(
      'once a LAN session is made with a known peer, the heartbeat redials it '
      'at the address the session was made at, not at one resolved after it',
      timeout: Timeout.none, () async {
    final (dialerId, peerId) = await pair(0x91, 0x92);
    final (dialer, _) = await startNode(dialerId, null);
    final (_, live) = await startNode(peerId, dialerId);
    final (deadA, _) = await port();
    final (deadB, _) = await port();
    final lanPath = 'lan/${hex(peerId.publicKey)}';

    dialer.debugResolveLanInstance(peerId.lanToken, deadA);
    dialer.debugResolveLanInstance(nextSlotToken(peerId), live);
    dialer.debugResolveLanInstance(peerId.lanToken, deadB);
    dialer.putKnownPeer(peerId.publicKey);
    await reachedOverLan(dialer, peerId);

    // The path goes, as a lost session's does.
    await dialer.debugDropIpPath(Underlay.lan, peerId.publicKey);
    await stateWhere(dialer.store,
        (_) => !dialer.peerUnderlays(peerId.publicKey).contains(Underlay.lan));

    // The sweep's dials are made as it starts.
    final sweep = dialer.debugSweepKnownPeers();
    expect(dialer.debugUdpPeerIdForAddress(live), lanPath,
        reason: 'the redial dials the address the session was made at');
    expect(dialer.debugUdpPeerIdForAddress(deadB), isNull,
        reason: 'a dead address resolved after the live one is no longer '
            'cached');
    await sweep;
  });

  /// The answering side keeps its cache of the dialer's addresses the same
  /// way: the session's address stays, the others go.
  test(
      'a LAN session answered from a known peer at one address removes every '
      'other address its instances resolved to at the answering side',
      timeout: Timeout.none, () async {
    final (dialerId, peerId) = await pair(0x93, 0x94);
    final (dialer, dialerAt) = await startNode(dialerId, peerId);
    final (peer, live) = await startNode(peerId, dialerId);
    final (dead, _) = await port();

    // The answering side has the dialer's instances at a dead port and at
    // the one it dials from; it waits for the dial.
    peer.debugResolveLanInstance(dialerId.lanToken, dead);
    peer.debugResolveLanInstance(nextSlotToken(dialerId), dialerAt);
    expect(peer.debugLanAddressesOf(dialerId.publicKey),
        unorderedEquals([dead, dialerAt]));

    dialer.debugResolveLanInstance(peerId.lanToken, live);
    await reachedOverLan(peer, dialerId);
    expect(peer.debugLanAddressesOf(dialerId.publicKey), [dialerAt]);
  });

  /// An instance renamed by the responder, `<token> (2)`, from the platform's
  /// resolution through the discovery service to the dial (review M2).
  test('a renamed instance of a known peer, resolved by the platform, is '
      'dialed', timeout: Timeout.none, () async {
    final nsd = FakeNsd.install();
    final (dialerId, peerId) = await pair(0x8b, 0x8c);
    final dialer = await startDialer(dialerId, peerId);
    await nsd.browsing;
    final (address, reached) = await port();
    final instancePort = int.parse(address.split(':').last);

    nsd.resolve('${peerId.lanToken} (2)', '127.0.0.1', instancePort);
    await reached;
    expect(dialer.debugUdpPeerIdForAddress(address),
        'lan/${hex(peerId.publicKey)}');
  });

  /// LAN browsing that the platform failed to start is started again on the
  /// heartbeat, and a known peer it then finds is dialed (fix round 1,
  /// review M2).
  test('LAN browsing the platform failed to start is started again on the '
      'heartbeat, and a known peer found then is dialed',
      timeout: Timeout.none, () async {
    final nsd = FakeNsd.install()..failBrowserStarts(1);
    final (dialerId, peerId) = await pair(0x8d, 0x8e);
    final dialer = await startDialer(dialerId, peerId);
    await nsd.browsing;
    await dialer.debugLanBrowsingOff();
    final (address, reached) = await port();
    final instancePort = int.parse(address.split(':').last);
    nsd.serve(peerId.lanToken, '127.0.0.1', instancePort);

    await dialer.debugSweepKnownPeers();
    await reached;
    expect(nsd.browsersStarted, 2);
  });
}
