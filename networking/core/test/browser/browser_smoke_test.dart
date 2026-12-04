@TestOn('browser')
@Tags(['browser'])
library;

import 'dart:typed_data';

import 'package:cryptography/cryptography.dart';
import 'package:test/test.dart';

import 'package:grassroots_networking_core/grassroots_networking_core.dart';

import 'browser_sodium.dart';

/// The layer compiles and starts in a browser (plan 4, Task 2): the headless
/// profile's pure-Dart code on the WebSocket carrier, no socket bound, no
/// address of its own (GNA ip.tex, "WAN in a Browser": a browser has none).
void main() {
  test(
      'a browser layer starts on the WebSocket carrier and derives its '
      'rendezvous URL', () async {
    final sodium = await browserSodium();
    final identity = await GrassrootsIdentity.create(
      keyPair: await Ed25519()
          .newKeyPairFromSeed(Uint8List.fromList(List.filled(32, 7))),
    );
    final layer = HeadlessGrassrootsNetwork(
      identity: identity,
      sodium: sodium,
      outboundQueueStore: MemoryOutboundQueueStore(),
      wanCarrier: WanCarrier.websocket,
    );
    addTearDown(layer.dispose);

    expect(defaultRendezvousUrl('203.0.113.7:9516'),
        Uri.parse('wss://203.0.113.7/rv'));
    // Review Focus 1: an IPv6 server, its host bracketed.
    expect(defaultRendezvousUrl('[2001:db8::7]:9516'),
        Uri.parse('wss://[2001:db8::7]/rv'));

    expect(await layer.start(), isTrue);
    expect(layer.wan.getPublicAddress(), isNull);
  }, timeout: Timeout.none);
}
