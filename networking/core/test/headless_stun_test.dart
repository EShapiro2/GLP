import 'dart:async';
import 'dart:io';
import 'dart:typed_data';

import 'package:cryptography/cryptography.dart';
import 'package:sodium/sodium_sumo.dart';
import 'package:test/test.dart';

import 'package:grassroots_networking_core/grassroots_networking_core.dart';

/// A rendezvous server answers a STUN Binding request (RFC 8489) on its UDP
/// port with the address it saw the request come from, so that a browser can
/// list it as its STUN server; an agent that is not a rendezvous server does
/// not.
///
/// Needs a native libsodium, as `headless_rendezvous_servers_test.dart` does;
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

  /// A UDP port nothing listens on.
  Future<int> deadPort() async {
    final socket =
        await RawDatagramSocket.bind(InternetAddress.loopbackIPv4, 0);
    final port = socket.port;
    socket.close();
    return port;
  }

  Future<HeadlessGrassrootsNetwork> startLayer(int fill,
      {required bool rendezvousServer}) async {
    final port = rendezvousServer ? await deadPort() : null;
    final layer = HeadlessGrassrootsNetwork(
      identity: await identityFromSeed(fill),
      serverAddress: port == null
          ? null
          : ServerAddress(listenPort: port, publicAddress: '127.0.0.1:$port'),
      rendezvousServer: rendezvousServer,
      sodium: sodium!,
      outboundQueueStore: MemoryOutboundQueueStore(),
    );
    addTearDown(layer.dispose);
    expect(await layer.start(), isTrue);
    return layer;
  }

  Uint8List bindingRequest(int txid) => Uint8List.fromList([
        0x00, 0x01, 0x00, 0x00, 0x21, 0x12, 0xA4, 0x42, //
        for (var i = 0; i < 12; i++) txid,
      ]);

  /// A client socket on loopback and the future of the first datagram it
  /// receives.
  Future<(RawDatagramSocket, Future<Uint8List>)> client() async {
    final socket =
        await RawDatagramSocket.bind(InternetAddress.loopbackIPv4, 0);
    addTearDown(socket.close);
    final first = Completer<Uint8List>();
    socket.listen((event) {
      if (event != RawSocketEvent.read) return;
      final datagram = socket.receive();
      if (datagram != null && !first.isCompleted) first.complete(datagram.data);
    });
    return (socket, first.future);
  }

  /// The address a Binding success response reports.
  (InternetAddress, int) mapped(Uint8List data) {
    final view = ByteData.sublistView(data);
    expect(view.getUint16(0), 0x0101);
    expect(view.getUint16(20), 0x0020);
    expect(data[25], 0x01);
    final ip = InternetAddress.fromRawAddress(Uint8List.fromList(
        [for (var i = 0; i < 4; i++) data[28 + i] ^ data[4 + i]]));
    return (ip, view.getUint16(26) ^ 0x2112);
  }

  test(
      'a rendezvous server answers a STUN Binding request with the address '
      'it sees', () async {
    if (skipped()) return;
    final server = await startLayer(0xb1, rendezvousServer: true);
    final (socket, response) = await client();

    socket.send(
        bindingRequest(7), InternetAddress.loopbackIPv4, server.boundPort!);
    final data = await response;

    expect(data.sublist(8, 20), List.filled(12, 7));
    expect(mapped(data), (InternetAddress.loopbackIPv4, socket.port));
  }, timeout: Timeout.none);

  test('an agent that is not a rendezvous server does not answer STUN',
      () async {
    if (skipped()) return;
    final agent = await startLayer(0xb2, rendezvousServer: false);
    final server = await startLayer(0xb3, rendezvousServer: true);
    final (socket, response) = await client();

    // One socket asks the agent (transaction A), then the server
    // (transaction B); the first response to arrive must be the server's.
    socket.send(
        bindingRequest(0xA), InternetAddress.loopbackIPv4, agent.boundPort!);
    socket.send(
        bindingRequest(0xB), InternetAddress.loopbackIPv4, server.boundPort!);
    final data = await response;

    expect(data.sublist(8, 20), List.filled(12, 0xB));
    expect(mapped(data), (InternetAddress.loopbackIPv4, socket.port));
  }, timeout: Timeout.none);
}
