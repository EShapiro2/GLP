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

  /// The dialer, with its local prefixes placing the loopback within them, so
  /// that an instance's address is LAN contact and its path the LAN
  /// session's (decision 8), and [peer] known by key alone.
  Future<GrassrootsNetwork> startDialer(
      GrassrootsIdentity id, GrassrootsIdentity peer) async {
    final store = Store<AppState>(
      appReducer,
      initialState: const AppState(),
    );
    final network = GrassrootsNetwork(
      identity: id,
      underlays: const {Underlay.lan, Underlay.wan},
      store: store,
      sodium: sodium,
      localHostAddressReader: _loopbackHostAddresses,
      config: const GrassrootsNetworkConfig(
        announceInterval: Duration(minutes: 30),
      ),
    );
    expect(await network.initialize(), isTrue,
        reason: 'UDP must initialize on loopback');
    addTearDown(network.dispose);
    await stateWhere(store, (s) => s.localNetwork.networkId != null);
    store.dispatch(LocalNetworkChangedAction(localNetworkFromPrefixes(
        [localPrefixOf(InternetAddress('127.0.0.1'))])));
    network.putKnownPeer(peer.publicKey);
    return network;
  }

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

  test(
      'a known peer\'s instance resolved at a new address is dialed there, '
      'though a path to its old address stands with no session',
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

    // The peer's instance resolves at its new port.  The dial is made as the
    // match is recognized: the path is moved to the new address before the
    // resolution returns.
    final (newAddress, newReached) = await port();
    dialer.debugResolveLanInstance(nextSlotToken(peerId), newAddress);
    expect(dialer.debugUdpPeerIdForAddress(newAddress), lanPath,
        reason: 'a path to the old address with no session must not keep the '
            'initiator from dialing the address the instance resolved to');
    expect(dialer.debugUdpPeerIdForAddress(oldAddress), isNull);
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
}
