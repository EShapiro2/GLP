import 'dart:async';
import 'dart:io' show InternetAddress, InternetAddressType;

import 'package:cryptography/cryptography.dart';
import 'package:flutter/services.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:redux/redux.dart';
import 'package:shared_preferences/shared_preferences.dart';
import 'package:sodium_libs/sodium_libs_sumo.dart';

import 'package:grassroots_networking/src/grassroots_network.dart';
import 'package:grassroots_networking_core/src/headless/headless_grassroots_network.dart';
import 'package:grassroots_networking_core/src/models/identity.dart';
import 'package:grassroots_networking_core/src/models/packet.dart';
import 'package:grassroots_networking_core/src/models/underlay.dart';
import 'package:grassroots_networking_core/src/models/underlay_api.dart';
import 'package:grassroots_networking_core/src/protocol/outbound_queue_store.dart';
import 'package:grassroots_networking_core/src/store/store.dart';
import 'package:grassroots_networking_core/src/transport/address_utils.dart';
import 'package:grassroots_networking_core/src/transport/hole_punch_service.dart';
import 'package:grassroots_networking_core/src/transport/ip_address_io.dart';
import 'package:grassroots_networking_core/src/transport/local_network.dart';

import '../core/test/support/test_internet.dart';
import 'helpers/event_waits.dart';
import 'helpers/sodium_test_bootstrap.dart';

/// Agents with an address of each IP family, over an internet in memory (GNA
/// §4.3): a peer is known at one of each, is dialled at both, and is observed
/// at both by a rendezvous server, whichever family its session with the
/// server runs over.
void main() {
  TestWidgetsFlutterBinding.ensureInitialized();

  const v4 = InternetAddressType.IPv4;
  const v6 = InternetAddressType.IPv6;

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

  /// A phone on [host], initialized and not started, once it holds its own
  /// addresses: no heartbeat ticks, the test beats it by hand.
  Future<GrassrootsNetwork> phone(
    int fill,
    TestHost host, {
    Set<Underlay> underlays = const {Underlay.wan},
    List<String> localPrefixesOf = const [],
  }) async {
    final read = Completer<void>();
    final prefixes = localNetworkFromPrefixes([
      for (final address in localPrefixesOf)
        localPrefixOf(InternetAddress(address)),
    ]);
    final store =
        Store<AppState>(appReducer, initialState: const AppState());
    final network = GrassrootsNetwork(
      identity: await identityFromSeed(fill),
      underlays: underlays,
      store: store,
      sodium: sodium,
      localHostAddressReader: () async {
        Timer.run(() {
          if (!read.isCompleted) read.complete();
        });
        return host.addresses;
      },
      localNetworkReader: () async => prefixes,
      bindUdpSocket: host.bind,
      config: const GrassrootsNetworkConfig(
          announceInterval: Duration(minutes: 30)),
    );
    addTearDown(network.dispose);
    expect(await network.initialize(), isTrue);
    await network.debugLocalNetworkRead;
    store.dispatch(LocalNetworkChangedAction(prefixes));
    await read.future;
    return network;
  }

  /// The address of [network] on [host] of the family [type].
  String addressOf(
          GrassrootsNetwork network, TestHost host, InternetAddressType type) =>
      network.debugLocalCandidates().firstWhere((candidate) =>
          parseAddressString(candidate)!.ip.type.toInternetAddressType() ==
          type);

  /// The address of each family, as one.
  String bothOf(GrassrootsNetwork network, TestHost host) =>
      '${addressOf(network, host, v6)},${addressOf(network, host, v4)}';

  String? recorded(GrassrootsNetwork network, Uint8List pubkey) =>
      network.store.state.knownPeers.known[hex(pubkey)];

  Future<void> untilReachable(GrassrootsNetwork network, Uint8List pubkey) =>
      stateWhere(network.store,
          (_) => network.peerUnderlays(pubkey).contains(Underlay.wan));

  /// A rendezvous server, started, and the address it is declared at in each
  /// family.
  const serverV6 = '[2001:db8::1]:4400';
  const serverV4 = '192.0.2.1:4400';
  Future<HeadlessGrassrootsNetwork> rendezvousServer(
      int fill, TestInternet internet) async {
    final host = internet.host(ipv4: '192.0.2.1', ipv6: '2001:db8::1');
    final layer = HeadlessGrassrootsNetwork(
      identity: await identityFromSeed(fill),
      serverAddress: ServerAddress(listenPort: 4400, publicAddress: serverV4),
      rendezvousServer: true,
      sodium: sodium,
      outboundQueueStore: MemoryOutboundQueueStore(),
      heartbeatInterval: const Duration(minutes: 30),
      bindUdpSocket: host.bind,
    );
    addTearDown(layer.dispose);
    expect(await layer.start(), isTrue);
    return layer;
  }

  /// Completes once [network]'s public address is [address], as its store
  /// has it.
  Future<void> untilPublic(GrassrootsNetwork network, String address) =>
      stateWhere(network.store,
          (state) => state.transports.publicAddress == address);

  /// What [server] observes of [network].
  String observedAt(HeadlessGrassrootsNetwork server, GrassrootsNetwork network) =>
      (server.wan.observedPeerAddress(network.getIdentity()) as ObservedIp)
          .address;

  test('a peer is given an address of each family, and no two of one',
      () async {
    final internet = TestInternet();
    final network = await phone(
        0x51, internet.host(ipv4: '198.51.100.1', ipv6: '2001:db8:1::1'));
    final peer = (await identityFromSeed(0x52)).publicKey;
    network.wan!.putPeerAddress(peer, '203.0.113.1:5,[2001:db8:2::1]:6');
    expect(recorded(network, peer), '[2001:db8:2::1]:6,203.0.113.1:5');
    network.wan!.putPeerAddress(peer, '203.0.113.2:7');
    expect(recorded(network, peer), '203.0.113.2:7',
        reason: 'what is supplied replaces what was recorded');
    for (final bad in ['203.0.113.1:5,203.0.113.2:6', '203.0.113.1:5,', '']) {
      expect(() => network.wan!.putPeerAddress(peer, bad), throwsArgumentError);
      expect(() => network.wan!.punchUdp(bad), throwsArgumentError);
    }
  }, timeout: Timeout.none);

  test('a punch toward an address of each family goes to both, and in no '
      'family the phone has no address of', () async {
    for (final ipv6 in ['2001:db8:1::1', null]) {
      final internet = TestInternet();
      final network = await phone(
          0x53, internet.host(ipv4: '198.51.100.1', ipv6: ipv6));
      // A punch sends its first datagram at once.
      network.wan!.punchUdp('[2001:db8:2::1]:6,203.0.113.1:5');
      final punched = {
        for (final datagram in internet.sent)
          if (PunchPacket.isPunch(datagram.data)) datagram.to.address,
      };
      expect(punched, {if (ipv6 != null) '2001:db8:2::1', '203.0.113.1'});
      expect(internet.refused, isEmpty);
    }
  }, timeout: Timeout.none);

  test('a peer known at an address of each family is reached at whichever '
      'answers', () async {
    for (final answering in [v4, v6]) {
      final internet = TestInternet()
        ..lose = (from, to, data) => to.type != answering;
      final hostA = internet.host(ipv4: '198.51.100.1', ipv6: '2001:db8:1::1');
      final hostB = internet.host(ipv4: '203.0.113.1', ipv6: '2001:db8:2::1');
      final a = await phone(0x54, hostA);
      final b = await phone(0x55, hostB);
      b.putKnownPeer(a.getIdentity());
      a.wan!.putPeerAddress(b.getIdentity(), bothOf(b, hostB));
      await a.debugSweepKnownPeers();
      await untilReachable(a, b.getIdentity());
      await untilReachable(b, a.getIdentity());
      expect(a.wan!.observedPeerAddress(b.getIdentity()),
          ObservedAddress.ip(addressOf(b, hostB, answering)));
      // The observation replaces the recorded address of its own family
      // alone: the other is the peer's still.
      expect(recorded(a, b.getIdentity()), bothOf(b, hostB));
    }
  }, timeout: Timeout.none);

  test('a phone of one family alone reaches a peer known at both, and sends '
      'nothing in the other', () async {
    for (final (ipv4, ipv6) in [
      ('198.51.100.1', null),
      (null, '2001:db8:1::1'),
    ]) {
      final internet = TestInternet();
      final a = await phone(0x56, internet.host(ipv4: ipv4, ipv6: ipv6));
      final hostB = internet.host(ipv4: '203.0.113.1', ipv6: '2001:db8:2::1');
      final b = await phone(0x57, hostB);
      b.putKnownPeer(a.getIdentity());
      a.wan!.putPeerAddress(b.getIdentity(), bothOf(b, hostB));
      await a.debugSweepKnownPeers();
      await untilReachable(a, b.getIdentity());
      expect(internet.refused, isEmpty);
    }
  }, timeout: Timeout.none);

  test('a phone whose IPv6 address has no route to the internet reaches a peer '
      'known at both over IPv4', () async {
    final internet = TestInternet();
    final a = await phone(
        0x67, internet.host(ipv4: '198.51.100.1', localIpv6: 'fd00::1'));
    final hostB = internet.host(ipv4: '203.0.113.1', ipv6: '2001:db8:2::1');
    final b = await phone(0x68, hostB);
    b.putKnownPeer(a.getIdentity());
    a.wan!.putPeerAddress(b.getIdentity(), bothOf(b, hostB));
    await a.debugSweepKnownPeers();
    await untilReachable(a, b.getIdentity());
    expect(internet.refused, [InternetAddress('2001:db8:2::1')],
        reason: 'the system refused the IPv6 one and closed its socket');
    expect(a.wan!.observedPeerAddress(b.getIdentity()),
        ObservedAddress.ip(addressOf(b, hostB, v4)));
  }, timeout: Timeout.none);

  test('an address observed on a session replaces the recorded one of its own '
      'family alone', () async {
    final internet = TestInternet();
    final hostA = internet.host(ipv4: '198.51.100.1', ipv6: '2001:db8:1::1');
    final hostB = internet.host(ipv4: '203.0.113.1', ipv6: '2001:db8:2::1');
    final a = await phone(0x58, hostA);
    final b = await phone(0x59, hostB);
    // What B records of A is out of date in both families.
    b.wan!.putPeerAddress(
        a.getIdentity(), '[2001:db8:1::1]:8,198.51.100.1:9');
    a.wan!.putPeerAddress(b.getIdentity(), addressOf(b, hostB, v4));
    await a.debugSweepKnownPeers();
    await untilReachable(b, a.getIdentity());
    expect(recorded(b, a.getIdentity()),
        '[2001:db8:1::1]:8,${addressOf(a, hostA, v4)}');
  }, timeout: Timeout.none);

  test('a peer at the phone\'s own public IPv4 address is dialled at its IPv6 '
      'one alone (decision 52)', () async {
    final internet = TestInternet();
    final server = await rendezvousServer(0x5a, internet);
    final host = internet.host(ipv4: '198.51.100.1', ipv6: '2001:db8:1::1');
    final a = await phone(0x5b, host,
        underlays: const {Underlay.lan, Underlay.wan},
        localPrefixesOf: ['10.0.0.7']);
    a.wan!.putRendezvousServer(server.getIdentity(), serverV4);
    await untilPublic(a, addressOf(a, host, v4));

    final hostB = internet.host(ipv6: '2001:db8:2::1');
    final b = await phone(0x5c, hostB);
    b.putKnownPeer(a.getIdentity());
    a.wan!.putPeerAddress(
        b.getIdentity(), '${addressOf(b, hostB, v6)},198.51.100.1:5');
    await a.debugSweepKnownPeers();
    await untilReachable(a, b.getIdentity());
    expect(internet.sent.where((d) => d.to.address == '198.51.100.1' &&
        d.from.address == '198.51.100.1'), isEmpty);
  }, timeout: Timeout.none);

  test('a phone with an address of each family is observed by its rendezvous '
      'server at both, and learns both', () async {
    for (final v6First in [true, false]) {
      final internet = TestInternet();
      final server = await rendezvousServer(0x5d, internet);
      final host = internet.host(ipv4: '198.51.100.1', ipv6: '2001:db8:1::1');
      final network = await phone(0x5e, host);
      final reported = <(String?, String?)>[];
      network.wan!.onConnectivityStatusChanged =
          (previous, now) => reported.add((previous, now));
      network.wan!.putRendezvousServer(server.getIdentity(),
          v6First ? '$serverV6,$serverV4' : '$serverV4,$serverV6');
      final both = bothOf(network, host);
      await untilPublic(network, both);
      expect(network.wan!.getPublicAddress(), both);
      expect(observedAt(server, network), both);
      // Either may be learned first: the session's own waits for its
      // attestation exchange.
      final first = reported.first.$2;
      expect(first,
          anyOf(addressOf(network, host, v6), addressOf(network, host, v4)));
      expect(reported, [(null, first), (first, both)]);
    }
  }, timeout: Timeout.none);

  test('a phone of one family alone, or declared one address of the server, '
      'is observed at one, and sends nothing in the other', () async {
    for (final (declared, ipv6) in [
      (serverV4, '2001:db8:1::1'),
      ('$serverV6,$serverV4', null),
    ]) {
      final internet = TestInternet();
      final server = await rendezvousServer(0x5f, internet);
      final host = internet.host(ipv4: '198.51.100.1', ipv6: ipv6);
      final network = await phone(0x60, host);
      network.wan!.putRendezvousServer(server.getIdentity(), declared);
      await untilPublic(network, addressOf(network, host, v4));
      expect(observedAt(server, network), addressOf(network, host, v4));
      expect(internet.sent.where((d) => d.data[0] ==
          PacketType.otherFamilyAnnounce.value), isEmpty);
      expect(internet.refused, isEmpty);
    }
  }, timeout: Timeout.none);

  test('a phone announces itself to its server from the other family again '
      'where one was lost, and then at every heartbeat', () async {
    final internet = TestInternet();
    bool isAnnounce(Uint8List data) =>
        data[0] == PacketType.otherFamilyAnnounce.value;
    var lost = 0;
    internet.lose = (from, to, data) => isAnnounce(data) && lost++ < 2;
    final server = await rendezvousServer(0x61, internet);
    final host = internet.host(ipv4: '198.51.100.1', ipv6: '2001:db8:1::1');
    final network = await phone(0x62, host);
    network.wan!
        .putRendezvousServer(server.getIdentity(), '$serverV6,$serverV4');
    await untilPublic(network, bothOf(network, host));
    expect(internet.sent.where((d) => isAnnounce(d.data)), hasLength(3));
    expect(network.debugAnnouncesAgain(server.getIdentity()), isFalse,
        reason: 'the third was answered');

    for (var beat = 0; beat < 3; beat++) {
      final arrived = Completer<bool>();
      server.debugOnOtherFamilyAnnounce = (from, taken) {
        expect(from, addressOf(network, host, v4));
        arrived.complete(taken);
      };
      await network.debugBroadcastAnnounceOverIp();
      expect(await arrived.future, isTrue);
    }
  }, timeout: Timeout.none);

  test(
      'two phones behind firewalls, one whose session with the server is over '
      'IPv4 and one whose is over IPv6, connect in the family both are '
      'observed in', () async {
    for (final ipv6 in ['2001:db8:1::1', null]) {
      final internet = TestInternet();
      final server = await rendezvousServer(0x64, internet);
      final hostA =
          internet.host(ipv4: '198.51.100.1', ipv6: ipv6, firewall: true);
      final hostB = internet.host(
          ipv4: '203.0.113.1', ipv6: '2001:db8:2::1', firewall: true);
      final a = await phone(0x65, hostA);
      final b = await phone(0x66, hostB);
      // The one is declared the server's IPv4 address alone.
      a.wan!.putRendezvousServer(server.getIdentity(), serverV4);
      b.wan!
          .putRendezvousServer(server.getIdentity(), '$serverV6,$serverV4');
      await untilPublic(a, addressOf(a, hostA, v4));
      await untilPublic(b, bothOf(b, hostB));

      // What the rendezvous agent does with the two addresses, and the
      // phones with each other's: `peer_address/2`, `declare(address(P, A))`
      // and `punch_udp/1`.
      final ofA = observedAt(server, a);
      final ofB = observedAt(server, b);
      a.wan!.putPeerAddress(b.getIdentity(), ofB);
      b.wan!.putPeerAddress(a.getIdentity(), ofA);
      a.wan!.punchUdp(ofB);
      b.wan!.punchUdp(ofA);
      unawaited(a.debugSweepKnownPeers());
      unawaited(b.debugSweepKnownPeers());
      await untilReachable(a, b.getIdentity());
      await untilReachable(b, a.getIdentity());
      expect(a.wan!.observedPeerAddress(b.getIdentity()),
          ObservedAddress.ip(addressOf(b, hostB, v4)));
      expect(internet.refused, isEmpty);
    }
  }, timeout: Timeout.none);
}
