import 'dart:async';
import 'dart:io' show InternetAddress, InternetAddressType, RawDatagramSocket;

import 'package:cryptography/cryptography.dart';
import 'package:flutter/services.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:shared_preferences/shared_preferences.dart';
import 'package:redux/redux.dart';
import 'package:sodium_libs/sodium_libs_sumo.dart';

import 'package:grassroots_networking/src/grassroots_network.dart';
import 'package:grassroots_networking_core/src/headless/headless_grassroots_network.dart';
import 'package:grassroots_networking_core/src/models/identity.dart';
import 'package:grassroots_networking_core/src/models/underlay.dart';
import 'package:grassroots_networking_core/src/protocol/outbound_queue_store.dart';
import 'package:grassroots_networking_core/src/store/store.dart';
import 'package:grassroots_networking_core/src/transport/address_utils.dart';
import 'package:grassroots_networking_core/src/transport/ip_address_io.dart';
import 'package:grassroots_networking_core/src/transport/ip_address.dart';
import 'package:grassroots_networking_core/src/transport/local_network.dart';
import 'package:grassroots_networking_core/src/transport/peer_address.dart';

import 'helpers/event_waits.dart';
import 'helpers/sodium_test_bootstrap.dart';

/// Host candidates on both loopback families; [read] completes once the
/// layer holds them (see [LoopbackHostReader]).
class _DualLoopbackHostReader {
  final Completer<void> _read = Completer<void>();

  Future<List<InternetAddress>> call() async {
    Timer.run(() {
      if (!_read.isCompleted) _read.complete();
    });
    return [InternetAddress.loopbackIPv4, InternetAddress.loopbackIPv6];
  }

  Future<void> get read => _read.future;
}

/// The dials of a known peer over the WAN (GNA decision 52, device run 8 of
/// 2026-12-19: Bob dialled Alice's public address over the WAN every
/// heartbeat for the whole run, both phones behind one router that delivered
/// none of it).
///
/// Each node's local prefixes hold 127.0.0.1 and not ::1, so IPv4 loopback is
/// LAN contact and IPv6 loopback WAN contact (decision 8), as in the
/// underlay-sessions test.  A rendezvous server on IPv6 loopback reflects the
/// dialer's public address as `[::1]:port`, so a peer recorded at `[::1]` is
/// behind the dialer's own public IP: behind the same router.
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

  String hex(Uint8List key) =>
      key.map((byte) => byte.toRadixString(16).padLeft(2, '0')).join();

  Future<GrassrootsIdentity> identityFromSeed(int fill) async =>
      GrassrootsIdentity.create(
        keyPair: await Ed25519()
            .newKeyPairFromSeed(Uint8List.fromList(List.filled(32, fill))),
      );

  final ipv4LoopbackIsLocal =
      localNetworkFromPrefixes([localPrefixOf(InternetAddress('127.0.0.1'))]);

  final hostReaders = Expando<_DualLoopbackHostReader>();

  /// A node, initialized and not started: no heartbeat ticks, the test
  /// drives the sweeps itself.
  Future<GrassrootsNetwork> startNode(
    GrassrootsIdentity id, {
    Set<Underlay> underlays = const {Underlay.lan, Underlay.wan},
    Duration announceInterval = const Duration(minutes: 30),
    Store<AppState>? store,
  }) async {
    final nodeStore =
        store ?? Store<AppState>(appReducer, initialState: const AppState());
    final hosts = _DualLoopbackHostReader();
    final network = GrassrootsNetwork(
      identity: id,
      underlays: underlays,
      store: nodeStore,
      sodium: sodium,
      localHostAddressReader: hosts.call,
      localNetworkReader: () async => ipv4LoopbackIsLocal,
      config: GrassrootsNetworkConfig(announceInterval: announceInterval),
    );
    hostReaders[network] = hosts;
    addTearDown(network.dispose);
    expect(await network.initialize(), isTrue);
    // The local network is injected, not read from the machine: a host with
    // only loopback and link-local addresses has no fingerprint (Dan,
    // 2026-12-20), and a wait on one would never end there.  Until
    // 2026-12-20 the machine's own read was waited on by its fingerprint.
    // Wait for the construction-time read of the local network, which would
    // otherwise overwrite the injection (see the LAN trust test).
    await network.debugLocalNetworkRead;
    nodeStore.dispatch(LocalNetworkChangedAction(ipv4LoopbackIsLocal));
    return network;
  }

  /// Where [network] listens on [family], or null when it binds no socket of
  /// that family.
  Future<String?> listening(
      GrassrootsNetwork network, InternetAddressType family) async {
    await hostReaders[network]!.read;
    for (final candidate in network.debugLocalCandidates()) {
      if (parseAddressString(candidate)?.ip.type.toInternetAddressType() ==
          family) {
        return candidate;
      }
    }
    return null;
  }

  /// A rendezvous server on the loopback of one family, IPv6 at `[::1]` or
  /// IPv4 at `127.0.0.1`, declared to [node]; completes once it has
  /// reflected [node]'s address of that family, which it returns.
  Future<String> reflectPublicAddress(GrassrootsNetwork node,
      {required bool ipv6, required int seed}) async {
    final probe = await RawDatagramSocket.bind(
        ipv6 ? InternetAddress.anyIPv6 : InternetAddress.anyIPv4, 0);
    final port = probe.port;
    probe.close();
    final serverAddress = ipv6 ? '[::1]:$port' : '127.0.0.1:$port';
    final server = HeadlessGrassrootsNetwork(
      outboundQueueStore: MemoryOutboundQueueStore(),
      identity: await identityFromSeed(seed),
      serverAddress:
          ServerAddress(listenPort: port, publicAddress: serverAddress),
      rendezvousServer: true,
      sodium: sodium,
    );
    addTearDown(server.dispose);
    expect(await server.start(), isTrue);
    final family = ipv6 ? IpAddressType.ipv6 : IpAddressType.ipv4;
    final reflected = Completer<String>();
    node.wan!.onConnectivityStatusChanged = (oldAddress, newAddress) {
      final address = PeerAddress.tryParse(newAddress ?? '')?.ofFamily(family);
      if (address != null && !reflected.isCompleted) {
        expect(address.ip.address, ipv6 ? '::1' : '127.0.0.1');
        expect(node.wan!.getPublicAddress(), newAddress);
        reflected.complete(address.toAddressString());
      }
    };
    node.wan!.putRendezvousServer(server.getIdentity(), serverAddress);
    return reflected.future;
  }

  /// A rendezvous server on IPv6 loopback, declared to [node]; completes once
  /// it has reflected [node]'s public address, which is then `[::1]:port`.
  Future<String> reflectPublicAddressOverIpv6(GrassrootsNetwork node) =>
      reflectPublicAddress(node, ipv6: true, seed: 0x5e);

  /// The dialer, the deterministic initiator (the smaller key), and the
  /// callee, each known to the other; the callee recorded at its IPv6 (WAN)
  /// address and its LAN instance resolved at its IPv4 one.
  Future<
      ({
        GrassrootsNetwork dialer,
        GrassrootsIdentity dialerId,
        GrassrootsNetwork callee,
        GrassrootsIdentity calleeId,
        String calleeLan,
        String calleeWan,
      })?> pair(int seedA, int seedB,
      {Set<Underlay> dialerUnderlays = const {
        Underlay.lan,
        Underlay.wan
      }}) async {
    final ids = [await identityFromSeed(seedA), await identityFromSeed(seedB)]
      ..sort((x, y) => hex(x.publicKey).compareTo(hex(y.publicKey)));
    final dialerId = ids.first;
    final calleeId = ids.last;
    final dialer = await startNode(dialerId, underlays: dialerUnderlays);
    final callee = await startNode(calleeId);
    final calleeLan = await listening(callee, InternetAddressType.IPv4);
    final calleeWan = await listening(callee, InternetAddressType.IPv6);
    if (calleeLan == null || calleeWan == null) {
      markTestSkipped('needs UDP sockets on both IPv4 and IPv6 loopback');
      return null;
    }
    // The WAN answers only known keys (GNA §2.7).
    callee.putKnownPeer(dialerId.publicKey);
    dialer.wan!.putPeerAddress(calleeId.publicKey, calleeWan);
    return (
      dialer: dialer,
      dialerId: dialerId,
      callee: callee,
      calleeId: calleeId,
      calleeLan: calleeLan,
      calleeWan: calleeWan,
    );
  }

  test(
      'where the layer runs the LAN, a known peer recorded at the agent\'s own '
      'public IP, as the rendezvous server reflected it, is not dialled over '
      'the WAN, by the heartbeat sweep or by a reconnection sweep; the LAN '
      'covers it (decision 52)', () async {
    final linked = await pair(0xd1, 0xd2);
    if (linked == null) return;
    final dialer = linked.dialer;
    final calleePk = linked.calleeId.publicKey;
    final calleeHex = hex(calleePk);

    await reflectPublicAddressOverIpv6(dialer);

    // The LAN: the callee's instance resolves at its IPv4 address.
    dialer.debugResolveLanInstance(linked.calleeId.lanToken, linked.calleeLan);
    await stateWhere(dialer.store,
        (_) => dialer.peerUnderlays(calleePk).contains(Underlay.lan));

    // The heartbeat sweep, run to the end of its dials: the peer has no WAN
    // session, and its recorded address is under the WAN, yet it is behind
    // the dialer's own public IP.
    await dialer.debugSweepKnownPeers();
    expect(dialer.debugUdpPeerIdForAddress(linked.calleeWan), isNull,
        reason: 'no WAN path is associated to an address behind the '
            'agent\'s own public IP');
    expect(dialer.debugUdpPeerIdForAddress(linked.calleeLan), 'lan/$calleeHex');
    expect(dialer.peerUnderlays(calleePk), [Underlay.lan]);

    // A reconnection sweep (a connectivity change, [_connectToPeerViaUdp]'s
    // `[auto-udp]` dial) neither.
    await dialer.reconnectKnownPeers(reason: 'test');
    expect(dialer.debugUdpPeerIdForAddress(linked.calleeWan), isNull);
    expect(dialer.peerUnderlays(calleePk), [Underlay.lan]);
  }, timeout: Timeout.none);

  test(
      'opening a path is not traffic from the peer: a WAN path dialled to a '
      'silent address leaves the peer\'s WAN clock unset, and the liveness '
      'sweep tears the path down, aged from when it opened (device run 8)',
      () async {
    final dialerId = await identityFromSeed(0xd5);
    final silentId = await identityFromSeed(0xd6);
    final dialer = await startNode(dialerId);
    if (await listening(dialer, InternetAddressType.IPv6) == null) {
      markTestSkipped('needs a UDP socket on IPv6 loopback');
      return;
    }
    // A socket that never answers: the address is not delivered to.
    final silent = await RawDatagramSocket.bind(InternetAddress.loopbackIPv6, 0);
    addTearDown(silent.close);
    final silentAddress = '[::1]:${silent.port}';
    final silentPk = silentId.publicKey;
    dialer.putKnownPeer(silentPk);
    dialer.wan!.putPeerAddress(silentPk, silentAddress);

    // The dial associates a path and fails when its handshake wait ends.
    await dialer.reconnectKnownPeers(reason: 'test');
    expect(dialer.debugUdpPeerIdForAddress(silentAddress), 'wan/${hex(silentPk)}',
        reason: 'the failed dial leaves its path standing');
    final peer = dialer.store.state.peers.getPeerByPubkey(silentPk);
    expect(peer, isNotNull);
    expect(peer!.lastWanSeen, isNull,
        reason: 'no datagram came from the peer: associating a path is not '
            'traffic seen');

    // The path carried no traffic since it opened: it ages from its opening.
    // The liveness sweep is judged as at a time the test names, relative to
    // that opening, so no clock decides it: at the threshold the path is not
    // yet stale; past it, the sweep tears it down, the path gone when the
    // sweep returns.
    final opened = dialer.debugIpPathOpenedAt(Underlay.wan, silentPk);
    expect(opened, isNotNull);
    const threshold = Duration(seconds: 20);
    dialer.debugRemoveStalePeers(
        staleThreshold: threshold, now: opened!.add(threshold));
    expect(dialer.debugUdpPeerIdForAddress(silentAddress), 'wan/${hex(silentPk)}',
        reason: 'silent for no more than the threshold since it opened');
    dialer.debugRemoveStalePeers(
        staleThreshold: threshold,
        now: opened.add(threshold + const Duration(milliseconds: 1)));
    expect(dialer.debugUdpPeerIdForAddress(silentAddress), isNull,
        reason: 'silent past the threshold since it opened');
  }, timeout: Timeout.none);

  test(
      'a path the heartbeat\'s dial has just associated ages from its '
      'opening, though the peer\'s last WAN traffic is old: the liveness '
      'sweep of the same tick does not tear it down', () async {
    final silentId = await identityFromSeed(0xdc);
    final silentPk = silentId.publicKey;
    final longAgo = DateTime.now().subtract(const Duration(hours: 1));
    final store = Store<AppState>(appReducer,
        initialState: AppState(
          peers: PeersState(peers: {
            hex(silentPk): PeerState(
                publicKey: silentPk, lastSeen: longAgo, lastWanSeen: longAgo),
          }),
        ));
    final dialer = await startNode(await identityFromSeed(0xdd), store: store);
    if (await listening(dialer, InternetAddressType.IPv6) == null) {
      markTestSkipped('needs a UDP socket on IPv6 loopback');
      return;
    }
    final silent = await RawDatagramSocket.bind(InternetAddress.loopbackIPv6, 0);
    addTearDown(silent.close);
    final silentAddress = '[::1]:${silent.port}';
    dialer.putKnownPeer(silentPk);
    dialer.wan!.putPeerAddress(silentPk, silentAddress);
    expect(store.state.peers.getPeerByPubkey(silentPk)?.lastWanSeen, longAgo);

    // The heartbeat tick: the sweep's dial associates the path before its
    // first wait, and the liveness sweep follows in the same turn.
    // The liveness sweep is judged as at the path's opening, so no clock
    // decides it: by the peer's WAN clock the path is an hour silent, by its
    // opening not at all.
    final sweep = dialer.debugSweepKnownPeers();
    expect(dialer.debugUdpPeerIdForAddress(silentAddress), 'wan/${hex(silentPk)}');
    final opened = dialer.debugIpPathOpenedAt(Underlay.wan, silentPk);
    expect(opened, isNotNull);
    expect(opened!.difference(longAgo), greaterThan(const Duration(seconds: 20)));
    dialer.debugRemoveStalePeers(
        staleThreshold: const Duration(seconds: 20), now: opened);
    expect(dialer.debugUdpPeerIdForAddress(silentAddress), 'wan/${hex(silentPk)}',
        reason: 'the path opened just now: it is not stale by the peer\'s '
            'old WAN clock');
    await sweep;
  }, timeout: Timeout.none);

  test(
      'a known peer silent on every underlay keeps its peer state through the '
      'liveness sweep, which forgets only a stranger (device run 8: the known '
      'set passed as protected, as the reducer says)', () async {
    final knownId = await identityFromSeed(0xd7);
    final strangerId = await identityFromSeed(0xd8);
    final longAgo = DateTime.now().subtract(const Duration(hours: 1));
    final store = Store<AppState>(appReducer,
        initialState: AppState(
          peers: PeersState(peers: {
            hex(knownId.publicKey):
                PeerState(publicKey: knownId.publicKey, lastSeen: longAgo),
            hex(strangerId.publicKey):
                PeerState(publicKey: strangerId.publicKey, lastSeen: longAgo),
          }),
        ));
    final node = await startNode(await identityFromSeed(0xd9), store: store);
    node.putKnownPeer(knownId.publicKey);
    expect(store.state.peers.getPeerByPubkey(knownId.publicKey)?.lastSeen,
        longAgo);
    expect(store.state.peers.getPeerByPubkey(strangerId.publicKey), isNotNull);

    node.debugRemoveStalePeers(staleThreshold: const Duration(seconds: 20));

    expect(store.state.peers.getPeerByPubkey(strangerId.publicKey), isNull,
        reason: 'a stranger silent past the threshold is forgotten');
    expect(store.state.peers.getPeerByPubkey(knownId.publicKey), isNotNull,
        reason: 'a known peer is kept, so that its clocks and its recorded '
            'address survive a silence on every underlay');
  }, timeout: Timeout.none);

  test(
      'a dial reuses a standing path only at the address it selects: a path '
      'left at a dead address is re-associated at the peer\'s new recorded '
      'address, and the session opens there (device run 8)', () async {
    final ids = [await identityFromSeed(0xda), await identityFromSeed(0xdb)]
      ..sort((x, y) => hex(x.publicKey).compareTo(hex(y.publicKey)));
    final dialerId = ids.first;
    final calleeId = ids.last;
    final dialer = await startNode(dialerId);
    final callee = await startNode(calleeId);
    final calleeWan = await listening(callee, InternetAddressType.IPv6);
    if (calleeWan == null ||
        await listening(dialer, InternetAddressType.IPv6) == null) {
      markTestSkipped('needs UDP sockets on IPv6 loopback');
      return;
    }
    callee.putKnownPeer(dialerId.publicKey);
    final calleePk = calleeId.publicKey;
    final calleeHex = hex(calleePk);

    // The recorded address goes dead: nothing answers at it.
    final dead = await RawDatagramSocket.bind(InternetAddress.loopbackIPv6, 0);
    addTearDown(dead.close);
    final deadAddress = '[::1]:${dead.port}';
    dialer.putKnownPeer(calleePk);
    dialer.wan!.putPeerAddress(calleePk, deadAddress);
    await dialer.reconnectKnownPeers(reason: 'test');
    expect(dialer.debugUdpPeerIdForAddress(deadAddress), 'wan/$calleeHex');
    expect(dialer.peerUnderlays(calleePk), isEmpty);

    // The peer's new address is recorded; the next dial selects it, and the
    // path standing at the dead address is not reused.
    dialer.wan!.putPeerAddress(calleePk, calleeWan);
    await dialer.reconnectKnownPeers(reason: 'test');
    expect(dialer.debugUdpPeerIdForAddress(calleeWan), 'wan/$calleeHex',
        reason: 'the path is re-associated at the address selected');
    expect(dialer.debugUdpPeerIdForAddress(deadAddress), isNull);
    await stateWhere(dialer.store,
        (_) => dialer.peerUnderlays(calleePk).contains(Underlay.wan));
    expect(dialer.peerUnderlays(calleePk), [Underlay.wan]);
  }, timeout: Timeout.none);

  test(
      'the agent\'s public IP is kept per address family: after an IPv6 and '
      'then an IPv4 reflection, a known peer recorded at the IPv6 public IP is '
      'still not dialled over the WAN (decision 52)', () async {
    final linked = await pair(0xe1, 0xe2);
    if (linked == null) return;
    final dialer = linked.dialer;
    final calleePk = linked.calleeId.publicKey;

    final v6 = await reflectPublicAddress(dialer, ipv6: true, seed: 0x5e);
    // The IPv4 reflection comes last, and stands beside the IPv6 one.
    final v4 = await reflectPublicAddress(dialer, ipv6: false, seed: 0x5f);
    expect(dialer.wan!.getPublicAddress(), '$v6,$v4');

    await dialer.debugSweepKnownPeers();
    expect(dialer.debugUdpPeerIdForAddress(linked.calleeWan), isNull,
        reason: 'the callee is behind the agent\'s IPv6 public IP');
    await dialer.reconnectKnownPeers(reason: 'test');
    expect(dialer.debugUdpPeerIdForAddress(linked.calleeWan), isNull);
    expect(dialer.peerUnderlays(calleePk), isEmpty);
  }, timeout: Timeout.none);

  test(
      'a send to a known peer recorded at the agent\'s own public IP dials it '
      'not over the WAN: the message waits for the LAN and is delivered over '
      'it (decision 52)', () async {
    final linked = await pair(0xe3, 0xe4);
    if (linked == null) return;
    final dialer = linked.dialer;
    final calleePk = linked.calleeId.publicKey;
    await reflectPublicAddressOverIpv6(dialer);

    final arrived = Completer<Underlay>();
    linked.callee.onMessageReceived =
        (sender, payload, messageId, senderMessageId, underlay) {
      if (payload.length == 1 && payload[0] == 9 && !arrived.isCompleted) {
        arrived.complete(underlay);
      }
    };
    await dialer.send(calleePk, Uint8List.fromList([9]));
    // The send's own path opening, run to its end.
    await dialer.debugOpenPathsTo(calleePk);
    expect(dialer.debugUdpPeerIdForAddress(linked.calleeWan), isNull,
        reason: 'the send\'s dial makes no WAN path to an address behind '
            'the agent\'s own public IP');
    expect(dialer.peerUnderlays(calleePk), isEmpty);
    await stateWhere(
        dialer.store, (_) => dialer.queuedMessageCountForPeer(calleePk) == 1);

    // The LAN covers the peer: once its instance resolves, the message is
    // delivered over the LAN.
    dialer.debugResolveLanInstance(linked.calleeId.lanToken, linked.calleeLan);
    expect(await arrived.future, Underlay.lan);
    expect(dialer.debugUdpPeerIdForAddress(linked.calleeWan), isNull);
  }, timeout: Timeout.none);

  test(
      'while the agent\'s public IP is not known, a known peer recorded at a '
      'WAN address is dialled over the WAN as before (decision 52)', () async {
    final linked = await pair(0xe5, 0xe6);
    if (linked == null) return;
    final dialer = linked.dialer;
    final calleePk = linked.calleeId.publicKey;
    expect(dialer.wan!.getPublicAddress(), isNull);

    await dialer.debugSweepKnownPeers();
    expect(dialer.debugUdpPeerIdForAddress(linked.calleeWan),
        'wan/${hex(calleePk)}');
    await stateWhere(dialer.store,
        (_) => dialer.peerUnderlays(calleePk).contains(Underlay.wan));
    expect(dialer.peerUnderlays(calleePk), [Underlay.wan]);
  }, timeout: Timeout.none);

  test(
      'where the layer runs no LAN, a known peer recorded at the agent\'s own '
      'public IP is dialled over the WAN as before (decision 52)', () async {
    final linked = await pair(0xd3, 0xd4, dialerUnderlays: const {Underlay.wan});
    if (linked == null) return;
    final dialer = linked.dialer;
    final calleePk = linked.calleeId.publicKey;

    await reflectPublicAddressOverIpv6(dialer);

    await dialer.debugSweepKnownPeers();
    await stateWhere(dialer.store,
        (_) => dialer.peerUnderlays(calleePk).contains(Underlay.wan));
    expect(dialer.debugUdpPeerIdForAddress(linked.calleeWan),
        'wan/${hex(calleePk)}');
  }, timeout: Timeout.none);
}
