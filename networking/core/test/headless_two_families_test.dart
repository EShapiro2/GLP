import 'dart:async';
import 'dart:io';
import 'dart:typed_data';

import 'package:cryptography/cryptography.dart';
import 'package:sodium/sodium_sumo.dart';
import 'package:test/test.dart';

import 'package:grassroots_networking_core/grassroots_networking_core.dart';
import 'package:grassroots_networking_core/src/transport/hole_punch_service.dart';

import 'helpers/event_waits.dart';
import 'support/test_internet.dart';

/// An agent with an address of each IP family is known at both, so that two
/// agents a rendezvous server sees in different families have one in common
/// (GNA §4.3, "Observed address").
///
/// The layers run on a [TestInternet], so nothing here needs IPv6 of the
/// machine.  Needs a native libsodium, as `headless_api_test.dart` does;
/// self-skips when absent.
void main() {
  SodiumSumo? sodium;
  String? sodiumUnavailable;

  setUpAll(() async {
    try {
      sodium = await initHeadlessSodium();
    } on Object catch (e) {
      sodiumUnavailable = 'libsodium unavailable, skipping: $e';
    }
  });

  bool skipped() {
    if (sodiumUnavailable == null) return false;
    markTestSkipped(sodiumUnavailable!);
    return true;
  }

  Future<GrassrootsIdentity> identityFromSeed(int fill) async =>
      GrassrootsIdentity.create(
        keyPair: await Ed25519()
            .newKeyPairFromSeed(Uint8List.fromList(List.filled(32, fill))),
      );

  /// An agent on [host], started; no heartbeat of its falls inside a test
  /// that names none.
  Future<HeadlessGrassrootsNetwork> agent(int fill, TestHost host,
      {Duration heartbeat = const Duration(minutes: 30)}) async {
    final layer = HeadlessGrassrootsNetwork(
      identity: await identityFromSeed(fill),
      sodium: sodium!,
      outboundQueueStore: MemoryOutboundQueueStore(),
      heartbeatInterval: heartbeat,
      bindUdpSocket: host.bind,
    );
    addTearDown(layer.dispose);
    expect(await layer.start(), isTrue);
    return layer;
  }

  test('two agents meet over either family of a test internet', () async {
    if (skipped()) return;
    for (final (a, b, address) in [
      ('198.51.100.1', '203.0.113.1', '203.0.113.1'),
      ('2001:db8:1::1', '2001:db8:2::1', '[2001:db8:2::1]'),
    ]) {
      final internet = TestInternet();
      final v6 = a.contains(':');
      TestHost host(String at) =>
          v6 ? internet.host(ipv6: at) : internet.host(ipv4: at);
      final dialer = await agent(0x11, host(a));
      final other = await agent(0x12, host(b));
      other.putKnownPeer(dialer.getIdentity());
      final port = other.debugLocalPort(
          v6 ? InternetAddressType.IPv6 : InternetAddressType.IPv4);
      dialer.wan.putPeerAddress(other.getIdentity(), '$address:$port');
      unawaited(dialer.send(other.getIdentity(), Uint8List.fromList([1])));
      await untilBothReachable(dialer, other);
      expect(dialer.wan.observedPeerAddress(other.getIdentity()),
          ObservedAddress.ip('$address:$port'));
    }
  }, timeout: Timeout.none);

  /// The addresses of [layer] on [host], by family, as another agent dials
  /// them.
  String addressOf(
      HeadlessGrassrootsNetwork layer, TestHost host, InternetAddressType type) {
    final own = host.addresses.singleWhere((a) => a.type == type);
    return AddressInfo(own.toIpAddress(), layer.debugLocalPort(type)!)
        .toAddressString();
  }

  const v6 = InternetAddressType.IPv6;
  const v4 = InternetAddressType.IPv4;

  /// What [layer] holds as the recorded address of [pubkey].
  String? recorded(HeadlessGrassrootsNetwork layer, Uint8List pubkey) =>
      layer.store.state.knownPeers.known[hexOf(pubkey)];

  test('a peer is given an address of each family, and no two of one',
      () async {
    if (skipped()) return;
    final host = TestInternet().host(ipv4: '198.51.100.1');
    final layer = await agent(0x21, host);
    final peer = (await identityFromSeed(0x22)).publicKey;
    layer.wan.putPeerAddress(peer, '203.0.113.2:7,[2001:db8:2::1]:8');
    expect(recorded(layer, peer), '[2001:db8:2::1]:8,203.0.113.2:7');
    for (final refused in [
      '203.0.113.2:7,203.0.113.3:7',
      '203.0.113.2:7,',
      'nonsense',
    ]) {
      expect(() => layer.wan.putPeerAddress(peer, refused), throwsArgumentError,
          reason: refused);
      expect(() => layer.wan.punchUdp(refused), throwsArgumentError,
          reason: refused);
    }
    expect(recorded(layer, peer), '[2001:db8:2::1]:8,203.0.113.2:7');
  }, timeout: Timeout.none);

  test(
      'a peer known at an address of each family is reached at whichever '
      'answers', () async {
    if (skipped()) return;
    for (final answering in [v4, v6]) {
      final internet = TestInternet();
      // Nothing gets through in the other family, either way.
      internet.lose = (from, to, data) => from.type != answering;
      final here =
          internet.host(ipv4: '198.51.100.1', ipv6: '2001:db8:1::1');
      final there =
          internet.host(ipv4: '203.0.113.1', ipv6: '2001:db8:2::1');
      final dialer = await agent(0x23, here);
      final other = await agent(0x24, there);
      other.putKnownPeer(dialer.getIdentity());
      dialer.wan.putPeerAddress(
          other.getIdentity(),
          '${addressOf(other, there, v6)},${addressOf(other, there, v4)}');
      unawaited(dialer.send(other.getIdentity(), Uint8List.fromList([1])));
      await untilBothReachable(dialer, other);
      expect(dialer.wan.observedPeerAddress(other.getIdentity()),
          ObservedAddress.ip(addressOf(other, there, answering)));
    }
  }, timeout: Timeout.none);

  test('an agent of one family alone reaches a peer known at both', () async {
    if (skipped()) return;
    final internet = TestInternet();
    final here = internet.host(ipv4: '198.51.100.1');
    final there = internet.host(ipv4: '203.0.113.1', ipv6: '2001:db8:2::1');
    final dialer = await agent(0x25, here);
    final other = await agent(0x26, there);
    other.putKnownPeer(dialer.getIdentity());
    dialer.wan.putPeerAddress(
        other.getIdentity(),
        '${addressOf(other, there, v6)},${addressOf(other, there, v4)}');
    unawaited(dialer.send(other.getIdentity(), Uint8List.fromList([1])));
    await untilBothReachable(dialer, other);
    expect(dialer.wan.observedPeerAddress(other.getIdentity()),
        ObservedAddress.ip(addressOf(other, there, v4)));
  }, timeout: Timeout.none);

  test('an agent whose IPv6 address has no route to the internet reaches a '
      'peer known at both over IPv4', () async {
    if (skipped()) return;
    final internet = TestInternet();
    final a = await agent(
        0x28, internet.host(ipv4: '198.51.100.1', localIpv6: 'fd00::1'));
    final hostB = internet.host(ipv4: '203.0.113.1', ipv6: '2001:db8:2::1');
    final b = await agent(0x29, hostB);
    b.putKnownPeer(a.getIdentity());
    a.wan.putPeerAddress(b.getIdentity(),
        '${addressOf(b, hostB, v6)},${addressOf(b, hostB, v4)}');
    unawaited(a.send(b.getIdentity(), Uint8List.fromList([1])));
    await untilBothReachable(a, b);
    expect(a.wan.observedPeerAddress(b.getIdentity()),
        ObservedAddress.ip(addressOf(b, hostB, v4)));
  }, timeout: Timeout.none);

  test('a punch toward an address of each family goes to both', () async {
    if (skipped()) return;
    final internet = TestInternet();
    final layer = await agent(
        0x27, internet.host(ipv4: '198.51.100.1', ipv6: '2001:db8:1::1'));
    layer.wan.punchUdp('[2001:db8:2::1]:8,203.0.113.2:7');
    expect([
      for (final datagram in internet.sent)
        if (PunchPacket.isPunch(datagram.data)) datagram.to.address,
    ], unorderedEquals(['2001:db8:2::1', '203.0.113.2']));
  }, timeout: Timeout.none);

  test(
      'an address observed on a session replaces the recorded one of its own '
      'family alone', () async {
    if (skipped()) return;
    final internet = TestInternet();
    final here = internet.host(ipv4: '198.51.100.1');
    final there = internet.host(ipv4: '203.0.113.1');
    final dialer = await agent(0x28, here);
    final other = await agent(0x29, there);
    // The dialer was at another IPv4 address, and is at an IPv6 one.
    other.wan.putPeerAddress(
        dialer.getIdentity(), '[2001:db8:1::1]:8,198.51.100.200:9');
    dialer.wan.putPeerAddress(
        other.getIdentity(), addressOf(other, there, v4));
    unawaited(dialer.send(other.getIdentity(), Uint8List.fromList([1])));
    await untilBothReachable(dialer, other);
    expect(recorded(other, dialer.getIdentity()),
        '[2001:db8:1::1]:8,${addressOf(dialer, here, v4)}');
  }, timeout: Timeout.none);

  // ===== The server's side: a client observed at both =====

  /// A rendezvous server on [host], started, the address it is declared at in
  /// each family, and each announce it was sent from the other family with
  /// whether it took it.
  Future<
      ({
        HeadlessGrassrootsNetwork layer,
        String v6,
        String v4,
        List<(String, bool)> announces,
        Stream<(String, bool)> onAnnounce,
      })> rendezvousServer(int fill, TestInternet internet,
      {Duration heartbeat = const Duration(minutes: 30)}) async {
    final host = internet.host(ipv4: '192.0.2.1', ipv6: '2001:db8::1');
    final layer = HeadlessGrassrootsNetwork(
      identity: await identityFromSeed(fill),
      serverAddress:
          ServerAddress(listenPort: 4400, publicAddress: '192.0.2.1:4400'),
      rendezvousServer: true,
      sodium: sodium!,
      outboundQueueStore: MemoryOutboundQueueStore(),
      heartbeatInterval: heartbeat,
      bindUdpSocket: host.bind,
    );
    addTearDown(layer.dispose);
    final announces = <(String, bool)>[];
    final events = StreamController<(String, bool)>.broadcast();
    layer.debugOnOtherFamilyAnnounce = (from, taken) {
      announces.add((from, taken));
      events.add((from, taken));
    };
    expect(await layer.start(), isTrue);
    return (
      layer: layer,
      v6: '[2001:db8::1]:4400',
      v4: '192.0.2.1:4400',
      announces: announces,
      onAnnounce: events.stream,
    );
  }

  /// Completes once [layer]'s public address is [address], as it reports it.
  Future<void> untilPublic(HeadlessGrassrootsNetwork layer, String address) {
    final done = Completer<void>();
    void check() {
      if (!done.isCompleted && layer.wan.getPublicAddress() == address) {
        done.complete();
      }
    }

    layer.wan.onConnectivityStatusChanged = (_, __) => check();
    check();
    return done.future;
  }

  bool isAnnounce(Uint8List data) =>
      data[0] == PacketType.otherFamilyAnnounce.value;

  test(
      'a client with an address of each family is observed at both, '
      'whichever its session runs over, and learns both', () async {
    if (skipped()) return;
    for (final v6First in [true, false]) {
      final internet = TestInternet();
      final server = await rendezvousServer(0x31, internet);
      final host = internet.host(ipv4: '198.51.100.1', ipv6: '2001:db8:1::1');
      final client = await agent(0x32, host);
      final serverKey = server.layer.getIdentity();
      client.wan.putRendezvousServer(
          serverKey,
          v6First
              ? '${server.v6},${server.v4}'
              : '${server.v4},${server.v6}');

      final both =
          '${addressOf(client, host, v6)},${addressOf(client, host, v4)}';
      await untilPublic(client, both);
      await untilBothReachable(client, server.layer);
      expect(server.layer.wan.observedPeerAddress(client.getIdentity()),
          ObservedAddress.ip(both));
      expect(client.wan.observedPeerAddress(serverKey),
          ObservedAddress.ip(v6First ? server.v6 : server.v4),
          reason: 'one path, at the address declared first');
    }
  }, timeout: Timeout.none);

  test('a client declared one address of the server, or having one, is '
      'observed at one', () async {
    if (skipped()) return;
    for (final (declared, ipv6) in [
      ('192.0.2.1:4400', '2001:db8:1::1'),
      ('[2001:db8::1]:4400,192.0.2.1:4400', null),
    ]) {
      final internet = TestInternet();
      final server = await rendezvousServer(0x33, internet);
      final host = internet.host(ipv4: '198.51.100.1', ipv6: ipv6);
      final client = await agent(0x34, host);
      client.wan.putRendezvousServer(server.layer.getIdentity(), declared);
      await untilPublic(client, addressOf(client, host, v4));
      await untilBothReachable(client, server.layer);
      expect(server.layer.wan.observedPeerAddress(client.getIdentity()),
          ObservedAddress.ip(addressOf(client, host, v4)));
      expect(server.announces, isEmpty);
    }
  }, timeout: Timeout.none);

  test('an announce from the other family lost on the way is sent again',
      () async {
    if (skipped()) return;
    final internet = TestInternet();
    var lost = 0;
    internet.lose = (from, to, data) => isAnnounce(data) && lost++ < 2;
    final server = await rendezvousServer(0x35, internet);
    final host = internet.host(ipv4: '198.51.100.1', ipv6: '2001:db8:1::1');
    final client = await agent(0x36, host);
    client.wan.putRendezvousServer(
        server.layer.getIdentity(), '${server.v6},${server.v4}');
    await untilPublic(client,
        '${addressOf(client, host, v6)},${addressOf(client, host, v4)}');
    expect(lost, 3, reason: 'two lost, and the one that arrived');
    expect(client.debugAnnouncesAgain(server.layer.getIdentity()), isFalse,
        reason: 'the third was answered');
  }, timeout: Timeout.none);

  test(
      'an announce replayed from another address, or changed, or from the '
      'family of the session itself, moves nothing', () async {
    if (skipped()) return;
    final internet = TestInternet();
    final server = await rendezvousServer(0x37, internet);
    final host = internet.host(ipv4: '198.51.100.1', ipv6: '2001:db8:1::1');
    final client = await agent(0x38, host);
    client.wan.putRendezvousServer(
        server.layer.getIdentity(), '${server.v6},${server.v4}');
    final both =
        '${addressOf(client, host, v6)},${addressOf(client, host, v4)}';
    await untilPublic(client, both);
    await untilBothReachable(client, server.layer);
    final announce =
        internet.sent.firstWhere((datagram) => isAnnounce(datagram.data)).data;

    /// What the server makes of [data] sent to its address of [type] from
    /// elsewhere.
    Future<bool> sentFromElsewhere(
        Uint8List data, InternetAddressType type) async {
      final elsewhere =
          internet.host(ipv4: '198.51.100.66', ipv6: '2001:db8:66::1');
      final socket = await elsewhere.bind(
          type == v6 ? InternetAddress.anyIPv6 : InternetAddress.anyIPv4, 0);
      final verdict = server.onAnnounce.first;
      socket.send(
          data,
          InternetAddress(type == v6 ? '2001:db8::1' : '192.0.2.1'),
          4400);
      return (await verdict).$2;
    }

    expect(await sentFromElsewhere(announce, v4), isFalse,
        reason: 'its nonce was used');
    final changed = Uint8List.fromList(announce)..last ^= 1;
    expect(await sentFromElsewhere(changed, v4), isFalse,
        reason: 'the session does not open it');
    final ofNoSession = Uint8List.fromList(announce)
      ..[GrassrootsPacket.headerSize] ^= 1;
    expect(await sentFromElsewhere(ofNoSession, v4), isFalse,
        reason: 'it names no session');
    expect(await sentFromElsewhere(announce.sublist(0, 9), v4), isFalse,
        reason: 'it is cut short');
    expect(
        await sentFromElsewhere(
            await client
                .debugOtherFamilyAnnounce(server.layer.getIdentity()),
            v6),
        isFalse,
        reason: 'the session itself says where the client is in its family');
    expect(server.layer.wan.observedPeerAddress(client.getIdentity()),
        ObservedAddress.ip(both));
    expect(client.wan.getPublicAddress(), both);
  }, timeout: Timeout.none);

  test('an agent that is no rendezvous server takes none', () async {
    if (skipped()) return;
    final internet = TestInternet();
    final server = await rendezvousServer(0x39, internet);
    final host = internet.host(ipv4: '198.51.100.1', ipv6: '2001:db8:1::1');
    final there = internet.host(ipv4: '203.0.113.1', ipv6: '2001:db8:2::1');
    final client = await agent(0x3a, host);
    final other = await agent(0x3b, there);
    final verdict = Completer<bool>();
    other.debugOnOtherFamilyAnnounce = (_, taken) => verdict.complete(taken);
    client.wan.putRendezvousServer(
        server.layer.getIdentity(), '${server.v6},${server.v4}');
    await untilBothReachable(client, server.layer);
    other.putKnownPeer(client.getIdentity());
    client.wan.putPeerAddress(
        other.getIdentity(), addressOf(other, there, v6));
    unawaited(client.send(other.getIdentity(), Uint8List.fromList([1])));
    await untilBothReachable(client, other);
    final socket = await host.bind(InternetAddress.anyIPv4, 0);
    socket.send(await client.debugOtherFamilyAnnounce(other.getIdentity()),
        InternetAddress('203.0.113.1'), other.debugLocalPort(v4)!);
    expect(await verdict.future, isFalse);
    expect(other.wan.observedPeerAddress(client.getIdentity()),
        ObservedAddress.ip(addressOf(client, host, v6)));
  }, timeout: Timeout.none);

  test(
      'an address of the other family no longer heard from is forgotten, and '
      'the session stands', () async {
    if (skipped()) return;
    final internet = TestInternet();
    const heartbeat = Duration(seconds: 1);
    final server =
        await rendezvousServer(0x3c, internet, heartbeat: heartbeat);
    final host = internet.host(ipv4: '198.51.100.1', ipv6: '2001:db8:1::1');
    final client = await agent(0x3d, host, heartbeat: heartbeat);
    client.wan.putRendezvousServer(
        server.layer.getIdentity(), '${server.v6},${server.v4}');
    final both =
        '${addressOf(client, host, v6)},${addressOf(client, host, v4)}';
    await untilPublic(client, both);
    await untilBothReachable(client, server.layer);
    var disconnected = 0;
    server.layer.onPeerDisconnected = (_, __) => disconnected++;

    /// Completes at the first of the server's heartbeats that finds the
    /// client observed at [address], [ticks] of them at the least.
    Future<void> untilObserved(String address, {int ticks = 1}) {
      final done = Completer<void>();
      var seen = 0;
      server.layer.debugOnHeartbeat = () {
        if (++seen >= ticks &&
            !done.isCompleted &&
            server.layer.wan.observedPeerAddress(client.getIdentity()) ==
                ObservedAddress.ip(address)) {
          done.complete();
        }
      };
      return done.future;
    }

    // Heard at every heartbeat, it is kept.
    await untilObserved(both, ticks: 4);
    internet.lose = (from, to, data) => from.type == v4 || to.type == v4;
    await untilObserved(addressOf(client, host, v6));
    // Heard again, it is observed again.
    internet.lose = null;
    await untilObserved(both);
    expect(disconnected, 0);
  }, timeout: Timeout.none);

  test(
      'two agents behind firewalls, one whose session with the server is over '
      'IPv4 and one whose is over IPv6, connect in the family both are '
      'observed in', () async {
    if (skipped()) return;
    for (final hostA in <TestHost Function(TestInternet)>[
      // Of both families, declared the server's IPv4 address alone.
      (internet) => internet.host(
          ipv4: '198.51.100.1', ipv6: '2001:db8:1::1', firewall: true),
      (internet) => internet.host(ipv4: '198.51.100.1', firewall: true),
    ]) {
      final internet = TestInternet();
      final server = await rendezvousServer(0x41, internet);
      final serverKey = server.layer.getIdentity();
      final a = await agent(0x42, hostA(internet));
      final hostB = internet.host(
          ipv4: '203.0.113.1', ipv6: '2001:db8:2::1', firewall: true);
      final b = await agent(0x43, hostB);
      a.wan.putRendezvousServer(serverKey, server.v4);
      b.wan.putRendezvousServer(serverKey, '${server.v6},${server.v4}');
      final bothOfB = '${addressOf(b, hostB, v6)},${addressOf(b, hostB, v4)}';
      await untilPublic(b, bothOfB);
      await untilBothReachable(a, server.layer);
      await untilBothReachable(b, server.layer);

      // What the rendezvous agent does with the two addresses, and the
      // agents with each other's: `peer_address/2`, `declare(address(P, A))`
      // and `punch_udp/1`.
      String observed(HeadlessGrassrootsNetwork layer) =>
          (server.layer.wan.observedPeerAddress(layer.getIdentity())
                  as ObservedIp)
              .address;
      expect(observed(b), bothOfB);
      for (final (layer, peer) in [(a, b), (b, a)]) {
        layer.wan.putPeerAddress(peer.getIdentity(), observed(peer));
        layer.wan.punchUdp(observed(peer));
        unawaited(layer.send(peer.getIdentity(), Uint8List.fromList([1])));
      }
      await untilBothReachable(a, b);
      expect(a.wan.observedPeerAddress(b.getIdentity()),
          ObservedAddress.ip(addressOf(b, hostB, v4)));
    }
  }, timeout: Timeout.none);
}

String hexOf(Uint8List bytes) =>
    bytes.map((b) => b.toRadixString(16).padLeft(2, '0')).join();
