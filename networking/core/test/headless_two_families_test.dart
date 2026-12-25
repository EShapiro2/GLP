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

  /// An agent on [host], started.
  Future<HeadlessGrassrootsNetwork> agent(int fill, TestHost host) async {
    final layer = HeadlessGrassrootsNetwork(
      identity: await identityFromSeed(fill),
      sodium: sodium!,
      outboundQueueStore: MemoryOutboundQueueStore(),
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
}

String hexOf(Uint8List bytes) =>
    bytes.map((b) => b.toRadixString(16).padLeft(2, '0')).join();
