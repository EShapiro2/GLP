import 'dart:async';
import 'dart:io';
import 'dart:typed_data';

import 'package:cryptography/cryptography.dart';
import 'package:sodium/sodium_sumo.dart';
import 'package:test/test.dart';

import 'package:grassroots_networking_core/grassroots_networking_core.dart';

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
}
