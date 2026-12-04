@TestOn('browser')
@Tags(['browser'])
library;

import 'dart:async';
import 'dart:convert';
import 'dart:typed_data';

import 'package:cryptography/cryptography.dart';
import 'package:grassroots_networking_core/browser.dart';
import 'package:grassroots_networking_core/grassroots_networking_core.dart';
import 'package:test/test.dart';

import 'browser_sodium.dart';

/// A WebRTC local path (GNA, Section "Browsers": "The session is a LAN
/// session where the selected pair joins the two sides' own addresses on the
/// same local network"): two browser layers on one network, their cards
/// swapped by the test as the rendezvous agent swaps them, meet over their
/// host candidates, which each hides behind a `.local` name, and each reports
/// the other on the LAN, a message going each way on it.
///
/// Every wait is on the event it tests, with no clock (networking/CLAUDE.md,
/// rule 4).

String _hex(Uint8List bytes) =>
    bytes.map((b) => b.toRadixString(16).padLeft(2, '0')).join();

class _Layer {
  _Layer(this.network);

  final BrowserGrassrootsNetwork network;
  final connected = Completer<Underlay>();
  final disconnected = Completer<Underlay>();
  final received = Completer<(String, Underlay)>();

  static Future<_Layer> make(int seed) async {
    final network = BrowserGrassrootsNetwork(
      identity: await GrassrootsIdentity.create(
        keyPair: await Ed25519()
            .newKeyPairFromSeed(Uint8List.fromList(List.filled(32, seed))),
      ),
      sodium: await browserSodium(),
      outboundQueueStore: MemoryOutboundQueueStore(),
    );
    final layer = _Layer(network);
    network.onPeerConnected = (pk, underlay, application) {
      if (!layer.connected.isCompleted) layer.connected.complete(underlay);
    };
    network.onPeerDisconnected = (pk, underlay) {
      if (!layer.disconnected.isCompleted) {
        layer.disconnected.complete(underlay);
      }
    };
    network.onMessageReceived = (sender, payload, id, senderId, underlay) {
      if (!layer.received.isCompleted) {
        layer.received.complete((utf8.decode(payload), underlay));
      }
    };
    expect(await network.start(), isTrue);
    return layer;
  }

  Uint8List get key => network.getIdentity();
}

void main() {
  test('two browser layers on one network meet on the LAN and exchange a '
      'message each way on it', () async {
    final a = await _Layer.make(0x61);
    final b = await _Layer.make(0x62);
    addTearDown(a.network.dispose);
    a.network.putKnownPeer(b.key);
    b.network.putKnownPeer(a.key);

    final aCard = await a.network.wan.webRtcCard(b.key);
    final bCard = await b.network.wan.webRtcCard(a.key);
    await a.network.wan.punchWebRtc(b.key, bCard);
    await b.network.wan.punchWebRtc(a.key, aCard);

    expect(await a.connected.future, Underlay.lan);
    expect(await b.connected.future, Underlay.lan);
    expect(a.network.peerUnderlays(b.key), [Underlay.lan]);
    expect(b.network.peerUnderlays(a.key), [Underlay.lan]);

    expect(await a.network.send(b.key, utf8.encode('a to b')), isNotNull);
    expect(await b.network.send(a.key, utf8.encode('b to a')), isNotNull);
    expect(await b.received.future, ('a to b', Underlay.lan));
    expect(await a.received.future, ('b to a', Underlay.lan));

    // The other side's close is reported on the LAN too.
    await b.network.dispose();
    expect(await a.disconnected.future, Underlay.lan);
    expect(a.network.peerUnderlays(b.key), isEmpty);
    expect(_hex(a.key), isNot(_hex(b.key)));
  }, timeout: Timeout.none);
}
