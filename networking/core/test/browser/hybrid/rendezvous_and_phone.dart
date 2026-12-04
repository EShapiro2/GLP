/// The VM half of `browser_layer_test.dart` (plan 4, Task 4), run beside the
/// browser by `spawnHybridUri`: a rendezvous server, listening for the
/// browser's WebSocket beside its UDP port, and a phone-like layer, the
/// headless profile over UDP with a WebRTC engine of its own
/// (`WebRtcDartEngine`), as plan 2's tests run it.
///
/// It speaks to the test in JSON over the channel, in this order:
///   → {server, serverAddress, webSocket, phone}   once both are started;
///   ← {browser}                                     the browser's key;
///   → {phoneCard}                                   the phone's card to it;
///   ← {browserCard}                                 the browser's card;
///   → {connected: underlay}                         the phone reached it;
///   → {received: payload}                           each message from it;
///   ← {send: payload}                               the phone sends it.
/// Keys and payloads are hex.  The test carries the cards as `rv_agent.glp`
/// would: nothing in the layer relays.
library;

import 'dart:async';
import 'dart:io';
import 'dart:typed_data';

import 'package:cryptography/cryptography.dart';
import 'package:grassroots_networking_core/grassroots_networking_core.dart';
import 'package:stream_channel/stream_channel.dart';

import '../../support/webrtc_dart_engine.dart';

String _hex(Uint8List bytes) =>
    bytes.map((b) => b.toRadixString(16).padLeft(2, '0')).join();

Uint8List _bytes(String hex) => Uint8List.fromList([
      for (var i = 0; i < hex.length; i += 2)
        int.parse(hex.substring(i, i + 2), radix: 16),
    ]);

Future<GrassrootsIdentity> _identity(int fill) async =>
    GrassrootsIdentity.create(
      keyPair: await Ed25519()
          .newKeyPairFromSeed(Uint8List.fromList(List.filled(32, fill))),
    );

Future<int> _freeUdpPort() async {
  final socket = await RawDatagramSocket.bind(InternetAddress.loopbackIPv4, 0);
  final port = socket.port;
  socket.close();
  return port;
}

Future<void> hybridMain(StreamChannel<Object?> channel) async {
  final sodium = await initHeadlessSodium();

  final port = await _freeUdpPort();
  final server = HeadlessGrassrootsNetwork(
    identity: await _identity(0x51),
    serverAddress:
        ServerAddress(listenPort: port, publicAddress: '127.0.0.1:$port'),
    rendezvousServer: true,
    webSocketPort: 0,
    sodium: sodium,
    outboundQueueStore: MemoryOutboundQueueStore(),
  );
  final phone = HeadlessGrassrootsNetwork(
    identity: await _identity(0x52),
    sodium: sodium,
    outboundQueueStore: MemoryOutboundQueueStore(),
    webRtcEngine: WebRtcDartEngine(),
  );
  await server.start();
  await phone.start();

  Uint8List? browser;
  phone.onPeerConnected = (pk, underlay, application) {
    if (browser != null && _hex(pk) == _hex(browser!)) {
      channel.sink.add({'connected': underlay.name});
    }
  };
  phone.onMessageReceived = (sender, payload, id, senderId, underlay) {
    channel.sink.add({'received': _hex(payload)});
  };

  channel.stream.listen((message) async {
    final m = (message as Map).cast<String, Object?>();
    if (m['browser'] case final String key) {
      browser = _bytes(key);
      phone.putKnownPeer(browser!);
      final card = await phone.wan.webRtcCard(browser!);
      channel.sink.add({'phoneCard': card});
    } else if (m['browserCard'] case final String card) {
      await phone.wan.punchWebRtc(browser!, card);
    } else if (m['send'] case final String payload) {
      await phone.send(browser!, _bytes(payload));
    }
  }, onDone: () async {
    await phone.dispose();
    await server.dispose();
  });

  channel.sink.add({
    'server': _hex(server.getIdentity()),
    'serverAddress': '127.0.0.1:${server.boundPort}',
    'webSocket': 'ws://127.0.0.1:${server.webSocketBoundPort}/rv',
    'phone': _hex(phone.getIdentity()),
  });
}
