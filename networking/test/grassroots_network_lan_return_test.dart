import 'dart:async';
import 'dart:io' show InternetAddress, RawDatagramSocket, RawSocketEvent;

import 'package:cryptography/cryptography.dart';
import 'package:flutter/foundation.dart';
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

  /// A socket on the loopback standing for a port that answers when the test
  /// says so: its address, and the socket to answer from.
  Future<(String, RawDatagramSocket)> answeringPort() async {
    final socket =
        await RawDatagramSocket.bind(InternetAddress.loopbackIPv4, 0);
    addTearDown(socket.close);
    return ('127.0.0.1:${socket.port}', socket);
  }

  /// One more LAN handshake of [dialer] with [peer], as the heartbeat makes
  /// one after a session is lost: the path goes, the sweep redials, and the
  /// session is made again.  Completes once the sweep's dial has ended.
  Future<void> anotherRound(
      GrassrootsNetwork dialer, GrassrootsIdentity peer) async {
    await dialer.debugDropIpPath(Underlay.lan, peer.publicKey);
    await stateWhere(dialer.store,
        (_) => !dialer.peerUnderlays(peer.publicKey).contains(Underlay.lan));
    await dialer.debugSweepKnownPeers();
    await reachedOverLan(dialer, peer);
  }

  /// Device run 12 (2026-12-20, concern 2): after six of Bob's Wi-Fi returns
  /// Alice's handshake went to thirteen cached ports of his, twelve of them
  /// dead.  Dan, 2026-12-20: "Don't delete addresses that could work, but
  /// delete addresses that do not work anymore, perhaps after a number of
  /// times."  An address that three handshakes in a row reached and drew no
  /// answer from leaves the cache and the handshake's fan-out, and what of
  /// the peer's stands at it is closed: here the reverse entry the path left
  /// at the dead port it was dialed at, when the reply from the live port
  /// keyed it there (run 13, Alice at 02:53:17.393: the path at :50035, the
  /// session made at :41341).
  //
  // Changed in round 1 (Dan, 2026-12-20, above): this test asserted that the
  // session, once made, dropped every other address at once; Dan's ruling
  // replaces that rule, so it now asserts that the addresses are kept until
  // their third unanswered handshake, that an answer clears the count, and
  // that an address never reached is kept.
  test(
      'a cached LAN address of a known peer that three handshakes in a row '
      'reach unanswered is dropped, with what stands at it; one that answers, '
      'or that no handshake reached, is kept',
      timeout: Timeout.none, () async {
    final (dialerId, peerId) = await pair(0x8f, 0x90);
    final (dialer, dialerAt) = await startNode(dialerId, null);
    final (_, live) = await startNode(peerId, dialerId);
    final (dead, _) = await port();
    final (answering, answeringSocket) = await answeringPort();
    final lanPath = 'lan/${hex(peerId.publicKey)}';

    // Dialed at the dead port resolved first, its handshake also to the
    // live port and to the one that answers later.
    dialer.debugResolveLanInstance(peerId.lanToken, dead);
    dialer.debugResolveLanInstance(nextSlotToken(peerId), live);
    dialer.debugResolveLanInstance(peerId.lanToken, answering);
    dialer.putKnownPeer(peerId.publicKey);
    expect(dialer.debugUdpPeerIdForAddress(dead), lanPath);
    await reachedOverLan(dialer, peerId);
    expect(dialer.debugUdpPeerIdForAddress(live), lanPath);
    expect(dialer.debugLanAddressesOf(peerId.publicKey),
        unorderedEquals([dead, live, answering]),
        reason: 'one unanswered handshake drops nothing');

    await anotherRound(dialer, peerId);
    expect(dialer.debugLanAddressesOf(peerId.publicKey),
        unorderedEquals([dead, live, answering]),
        reason: 'two unanswered handshakes drop nothing');
    expect(dialer.debugUdpPeerIdForAddress(dead), lanPath);

    // The answering port answers: its count is cleared.
    final answered = Completer<void>();
    dialer.debugOnLanAddressAnswered = (address) {
      if (address == answering && !answered.isCompleted) answered.complete();
    };
    final to = dialerAt.split(':');
    answeringSocket.send(
        List.filled(8, 0), InternetAddress(to.first), int.parse(to.last));
    await answered.future;

    await anotherRound(dialer, peerId);
    expect(dialer.debugLanAddressesOf(peerId.publicKey),
        unorderedEquals([live, answering]),
        reason: 'the third unanswered handshake drops the dead port; the '
            'one that answered in between is kept');
    expect(dialer.debugUdpPeerIdForAddress(dead), isNull,
        reason: 'what of the peer\'s stood at the dead port is closed');
    expect(dialer.debugUdpPeerIdForAddress(live), lanPath);

    // An address no handshake has reached is kept.
    final (unreached, _) = await port();
    dialer.debugResolveLanInstance(peerId.lanToken, unreached);
    expect(dialer.debugLanAddressesOf(peerId.publicKey),
        unorderedEquals([live, answering, unreached]));
  });

  // Changed in round 1 (Dan, 2026-12-20: "Don't delete addresses that could
  // work, but delete addresses that do not work anymore, perhaps after a
  // number of times"): this test asserted that the redial dialed the
  // session's address after the first session, the dead ones having been
  // dropped with it; they are now dropped at their third unanswered
  // handshake, and the redial dials the session's address from then on.
  test(
      'once the dead addresses a known peer\'s instances resolved to after '
      'its live one are dropped, the heartbeat redials it at the live one',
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
    await anotherRound(dialer, peerId);
    await anotherRound(dialer, peerId);
    expect(dialer.debugLanAddressesOf(peerId.publicKey), [live]);

    // The path goes, as a lost session's does.
    await dialer.debugDropIpPath(Underlay.lan, peerId.publicKey);
    await stateWhere(dialer.store,
        (_) => !dialer.peerUnderlays(peerId.publicKey).contains(Underlay.lan));

    // The sweep's dials are made as it starts.
    final sweep = dialer.debugSweepKnownPeers();
    expect(dialer.debugUdpPeerIdForAddress(live), lanPath,
        reason: 'the redial dials the address left in the cache');
    expect(dialer.debugUdpPeerIdForAddress(deadB), isNull,
        reason: 'the dead address resolved after the live one is dropped');
    await sweep;
  });

  /// The answering side tries no handshake of its own toward the dialer, so
  /// no address of the dialer's is counted unanswered there.
  //
  // Changed in round 1 (Dan, 2026-12-20, above): this test asserted that the
  // session dropped, at the answering side, every address of the dialer's
  // but the session's; an address is now dropped only when this side's own
  // handshakes went unanswered there, and the answering side made none.
  test(
      'a LAN session answered from a known peer keeps, at the answering '
      'side, every address its instances resolved to',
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
    expect(peer.debugLanAddressesOf(dialerId.publicKey),
        unorderedEquals([dead, dialerAt]));
  });

  /// Device run 13, lan-loss step 5 (2026-12-20, concern 4): Bob's instance
  /// resolved at his new port at 02:55:14.811 while Alice's path stood at
  /// the port he had left, its handshake over; nothing went to the new port
  /// until the liveness sweep took the path at 02:55:16.537 and the redial
  /// dialed at 02:55:26.533.  Dan, 2026-12-20: "For the reconnection delay,
  /// dial a new address at once."
  test(
      'a known peer\'s instance resolved at a new address while its path '
      'stands at a dead one, with no session and no handshake in flight, is '
      'sent the handshake at once',
      timeout: Timeout.none, () async {
    final (dialerId, peerId) = await pair(0x95, 0x96);
    final dialer = await startDialer(dialerId, peerId);
    final (dead, deadReached) = await port();
    final lanPath = 'lan/${hex(peerId.publicKey)}';

    // Dialed at the dead port; the sweep's dial there ends unanswered, its
    // path left standing with no handshake in flight.
    dialer.debugResolveLanInstance(peerId.lanToken, dead);
    await deadReached;
    await dialer.debugDropIpPath(Underlay.lan, peerId.publicKey);
    await dialer.debugSweepKnownPeers();
    expect(dialer.debugUdpPeerIdForAddress(dead), lanPath);
    expect(dialer.debugHasIpSession(peerId.publicKey), isFalse);

    // The peer comes back at a new port, and its instance resolves there.
    final (_, live) = await startNode(peerId, dialerId);
    dialer.debugResolveLanInstance(nextSlotToken(peerId), live);
    await reachedOverLan(dialer, peerId);
  });

  /// Re-review 1, N1 (2026-12-20): a peer that answers nowhere, as one that
  /// does not yet know the dialer and refuses its handshake in silence, or
  /// one asleep at the port it holds, says nothing of which of its addresses
  /// work.  Dan, 2026-12-20: "Don't delete addresses that could work".  Its
  /// handshakes count against no address, however many, and once it answers
  /// it is reached at the address it held all along.
  test(
      'a known peer that answers no handshake for more than three rounds '
      'keeps its address, and is reached there once it answers',
      timeout: Timeout.none, () async {
    final (dialerId, peerId) = await pair(0x97, 0x98);
    final (dialer, _) = await startNode(dialerId, null);
    // The peer knows nobody: under the LAN's default trust it refuses the
    // dialer's handshake and answers nothing.
    final (peer, live) = await startNode(peerId, null);
    final peerHex = hex(peerId.publicKey);

    Future<void> roundClosed() {
      final closed = Completer<void>();
      dialer.debugOnLanRoundClosed = (pubkeyHex) {
        if (pubkeyHex == peerHex && !closed.isCompleted) closed.complete();
      };
      return closed.future;
    }

    dialer.debugResolveLanInstance(peerId.lanToken, live);
    var closed = roundClosed();
    dialer.putKnownPeer(peerId.publicKey);
    await closed;
    for (var round = 2; round <= 4; round++) {
      closed = roundClosed();
      await dialer.debugDropIpPath(Underlay.lan, peerId.publicKey);
      await dialer.debugSweepKnownPeers();
      await closed;
      expect(dialer.debugLanAddressesOf(peerId.publicKey), [live],
          reason: 'round $round, answered nowhere, counts nothing');
    }
    expect(dialer.debugHasIpSession(peerId.publicKey), isFalse);

    // The peer comes to know the dialer and answers its next handshake.
    peer.putKnownPeer(dialerId.publicKey);
    await dialer.debugDropIpPath(Underlay.lan, peerId.publicKey);
    final sweep = dialer.debugSweepKnownPeers();
    await reachedOverLan(dialer, peerId);
    await sweep;
  });

  /// Re-review 1, M8: the handshake at once, with a handshake in flight,
  /// goes to the newly resolved address as the instance resolves, not at the
  /// handshake's next transmission, and is the IK first message in flight,
  /// not a new handshake.  The test "a known peer's instance resolved at a
  /// new address is sent the handshake in flight" waits for the new address
  /// to be reached, which a retransmission would also do.
  test(
      'a known peer\'s instance resolved at a new address while its '
      'handshake is in flight is sent that handshake as it resolves',
      timeout: Timeout.none, () async {
    final (dialerId, peerId) = await pair(0x99, 0x9a);
    final dialer = await startDialer(dialerId, peerId);

    Future<(String, Future<Uint8List>)> recordingPort() async {
      final socket =
          await RawDatagramSocket.bind(InternetAddress.loopbackIPv4, 0);
      addTearDown(socket.close);
      final first = Completer<Uint8List>();
      socket.listen((event) {
        if (event != RawSocketEvent.read) return;
        final datagram = socket.receive();
        if (datagram != null && !first.isCompleted) {
          first.complete(datagram.data);
        }
      });
      return ('127.0.0.1:${socket.port}', first.future);
    }

    final (dead, deadFirst) = await recordingPort();
    final (fresh, freshFirst) = await recordingPort();
    dialer.debugResolveLanInstance(peerId.lanToken, dead);
    final sent = await deadFirst;
    expect(dialer.debugLanRoundReached(peerId.publicKey), {dead});

    dialer.debugResolveLanInstance(nextSlotToken(peerId), fresh);
    expect(dialer.debugLanRoundReached(peerId.publicKey), {dead, fresh},
        reason: 'sent as the instance resolves, before any retransmission');
    expect(await freshFirst, sent,
        reason: 'the IK first message in flight, not a new handshake');
  });

  /// Phones, 2026-12-24, p2-lan-loss step 3 and p2-networking-acts step 6:
  /// after Wi-Fi came back Bob's UDP transport was restarted a second time, as
  /// his IPv6 prefix arrived, four seconds after the session was made.  Alice
  /// resolved his new port and held the dead session until the silence check,
  /// so the LAN was lost for 40 s.  Here the heartbeat never comes, so only
  /// the handshake sent as the instance resolves can reach him.
  test(
      'a known peer whose transport restarted at a new port while its session '
      'stands is sent a handshake there at once, and the session it makes '
      'replaces the dead one',
      timeout: Timeout.none, () async {
    final (dialerId, peerId) = await pair(0x9b, 0x9c);
    final dialer = await startDialer(dialerId, peerId);
    final (before, left) = await startNode(peerId, dialerId);
    final lanPath = 'lan/${hex(peerId.publicKey)}';
    dialer.debugResolveLanInstance(peerId.lanToken, left);
    await reachedOverLan(dialer, peerId);
    await reachedOverLan(before, dialerId);

    // The peer is gone from its port, and the dialer is told nothing.
    await before.dispose();
    expect(dialer.peerUnderlays(peerId.publicKey), contains(Underlay.lan));
    final (after, live) = await startNode(peerId, dialerId);
    dialer.debugResolveLanInstance(peerId.lanToken, live);

    await reachedOverLan(after, dialerId);
    expect(dialer.debugUdpPeerIdForAddress(live), lanPath);
    await reachedOverLan(dialer, peerId);
  });

  /// "Callback when an agent reported discovered on this underlay is no
  /// longer discovered on it: its presence is no longer observed and it holds
  /// no session on the underlay" (GNA §3.1).  In the run of GLP issue 209 the
  /// side that stayed reported the peer lost as the new session replaced the
  /// old one, never discovered it again, and so did not report its later
  /// loss.
  test(
      'where a peer whose transport restarted makes a new LAN session, the '
      'side that stayed has the peer discovered as long as it holds a '
      'session with it, and lost once when it holds none',
      timeout: Timeout.none, () async {
    final (dialerId, peerId) = await pair(0x9f, 0xa0);
    final (stays, live) = await startNode(peerId, dialerId);
    final events = <String>[];
    final lost = Completer<void>();
    var gone = false;
    stays.lan!.onPeerDiscovered = (_) => events.add('discovered');
    stays.lan!.onPeerLost = (_) {
      events.add('lost');
      if (gone) lost.complete();
    };
    final before = await startDialer(dialerId, peerId);
    before.debugResolveLanInstance(peerId.lanToken, live);
    await reachedOverLan(before, peerId);
    await reachedOverLan(stays, dialerId);
    expect(events, ['discovered']);
    final session = stays.debugSessionHash(Underlay.lan, dialerId.publicKey);

    // The dialer comes back at another port, and the side that stayed is
    // told nothing of its leaving.
    await before.dispose();
    final after = await startDialer(dialerId, peerId);
    after.debugResolveLanInstance(peerId.lanToken, live);
    await reachedOverLan(after, peerId);
    await stateWhere(stays.store, (_) =>
        stays.peerUnderlays(dialerId.publicKey).contains(Underlay.lan));
    expect(stays.debugSessionHash(Underlay.lan, dialerId.publicKey),
        isNot(session));
    // As many times lost as found again, and found last.
    expect(events.last, 'discovered');
    expect(events.where((e) => e == 'discovered').length,
        events.where((e) => e == 'lost').length + 1);

    gone = true;
    await after.dispose();
    stays.debugRemoveStalePeers(
        now: DateTime.now().add(const Duration(hours: 2)));
    await lost.future;
    expect(events.last, 'lost');
  });

  /// The ports a peer has left are advertised beside the one it holds, and
  /// resolve after it too (Alice's log of the same run, 01:56:20.949), so an
  /// address resolved is no sign that the session is dead.
  test(
      'a session that stands is kept, its peer sent no handshake, where an '
      'instance resolves at a port the peer has left; and the peer is still '
      'followed to a new port after that',
      timeout: Timeout.none, () async {
    final (dialerId, peerId) = await pair(0x9d, 0x9e);
    final dialer = await startDialer(dialerId, peerId);
    final (peer, live) = await startNode(peerId, dialerId);
    final (dead, deadReached) = await port();
    final lanPath = 'lan/${hex(peerId.publicKey)}';
    final lost = <Underlay>[];
    dialer.debugResolveLanInstance(peerId.lanToken, live);
    await reachedOverLan(dialer, peerId);
    await reachedOverLan(peer, dialerId);
    final session = dialer.debugSessionHash(Underlay.lan, peerId.publicKey);
    expect(session, isNotNull);
    dialer.onPeerDisconnected = (key, underlay) => lost.add(underlay);

    final closed = Completer<void>();
    dialer.debugOnLanRoundClosed = (_) => closed.complete();
    dialer.debugResolveLanInstance(nextSlotToken(peerId), dead);
    await deadReached;
    await closed.future;
    dialer.debugOnLanRoundClosed = null;
    expect(dialer.debugSessionHash(Underlay.lan, peerId.publicKey), session,
        reason: 'the session is the one that stood');
    expect(dialer.debugUdpPeerIdForAddress(live), lanPath);
    expect(dialer.peerUnderlays(peerId.publicKey), contains(Underlay.lan));
    expect(lost, isEmpty);

    // The handshake given up holds no later one back.
    await peer.dispose();
    final (after, moved) = await startNode(peerId, dialerId);
    dialer.debugResolveLanInstance(peerId.lanToken, moved);
    await reachedOverLan(after, dialerId);
    expect(dialer.debugUdpPeerIdForAddress(moved), lanPath);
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

  /// iOS ends the registration of an app it suspends (device run, 2026-12-28,
  /// p1-two-phones-lan with a minute in the background: DNS-SD error -65569),
  /// and nobody new found the agent on the local network until its token
  /// turned.
  test('a LAN advertisement the platform ends is made again on the heartbeat',
      timeout: Timeout.none, () async {
    final nsd = FakeNsd.install();
    final (dialerId, peerId) = await pair(0x8f, 0x90);
    final dialer = await startDialer(dialerId, peerId);
    await nsd.browsing;
    final ended = nsd.registrations.single..complete();
    ended.fail();
    await pumpEventQueue();
    expect(nsd.served, isEmpty);

    await dialer.debugSweepKnownPeers();
    expect(nsd.served.map((r) => (r.name, r.port)), [(ended.name, ended.port)]);

    // One that stands is left alone.
    await dialer.debugSweepKnownPeers();
    expect(nsd.registrations, hasLength(2));
  });

  /// A peer back on the LAN under the same name at another port (device run,
  /// 2026-12-28, p2-lan-loss: Bob's instance moved from 37377 to 40106 as his
  /// Wi-Fi came back, and the iPad, the initiator, told of nothing, dialed
  /// 37377 for as long as the token stood).
  group('a known peer whose instance has moved', () {
    Future<(FakeNsd, Future<void>, Future<void>)> moved(
        TargetPlatform platform, int a, int b) async {
      debugDefaultTargetPlatformOverride = platform;
      addTearDown(() => debugDefaultTargetPlatformOverride = null);
      final nsd = FakeNsd.install()
        ..followsResolved = platform == TargetPlatform.android;
      final (dialerId, peerId) = await pair(a, b);
      final dialer = await startDialer(dialerId, peerId);
      await nsd.browsing;
      final closed = Completer<void>();
      dialer.debugOnLanRoundClosed = (_) {
        if (!closed.isCompleted) closed.complete();
      };
      final (left, leftReached) = await port();
      final (held, heldReached) = await port();
      int portOf(String address) => int.parse(address.split(':').last);
      nsd.serve(peerId.lanToken, '127.0.0.1', portOf(left));
      await leftReached;
      nsd.move(peerId.lanToken, portOf(held));
      return (nsd, closed.future, heldReached);
    }

    test('is found at its new port on iOS once a dial goes unanswered',
        timeout: Timeout.none, () async {
      final (nsd, closed, held) = await moved(TargetPlatform.iOS, 0x91, 0x92);
      await closed;
      await pumpEventQueue();
      expect(nsd.browsersStarted, 2,
          reason: 'only a new browser is told where the instance is now');
      await held;
    });

    test('is followed there on Android, whose browser stands',
        timeout: Timeout.none, () async {
      final (nsd, closed, held) =
          await moved(TargetPlatform.android, 0x93, 0x94);
      await held;
      await closed;
      await pumpEventQueue();
      expect(nsd.browsersStarted, 1);
    });
  });
}
