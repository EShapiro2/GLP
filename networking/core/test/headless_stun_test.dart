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

  /// Sends a Binding request from a fresh loopback socket to [port]; the
  /// datagram that comes back within [wait], or null, and the socket's port.
  Future<(Uint8List?, int)> bind(int port, Duration wait) async {
    final socket =
        await RawDatagramSocket.bind(InternetAddress.loopbackIPv4, 0);
    addTearDown(socket.close);
    final request = Uint8List.fromList([
      0x00, 0x01, 0x00, 0x00, 0x21, 0x12, 0xA4, 0x42, //
      1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12,
    ]);
    final response = Completer<Uint8List?>();
    socket.listen((event) {
      if (event != RawSocketEvent.read) return;
      final datagram = socket.receive();
      if (datagram != null && !response.isCompleted) {
        response.complete(datagram.data);
      }
    });
    socket.send(request, InternetAddress.loopbackIPv4, port);
    final data = await response.future.timeout(wait, onTimeout: () => null);
    return (data, socket.port);
  }

  test(
      'a rendezvous server answers a STUN Binding request with the address '
      'it sees', () async {
    if (skipped()) return;
    final server = await startLayer(0xb1, rendezvousServer: true);

    final (data, ownPort) =
        await bind(server.boundPort!, const Duration(seconds: 2));

    expect(data, isNotNull, reason: 'no STUN response within 2 s');
    final view = ByteData.sublistView(data!);
    expect(view.getUint16(0), 0x0101);
    expect(data.sublist(8, 20), [1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12]);
    expect(view.getUint16(20), 0x0020);
    expect(data[25], 0x01);
    expect(view.getUint16(26) ^ 0x2112, ownPort);
    final ip = InternetAddress.fromRawAddress(Uint8List.fromList(
        [for (var i = 0; i < 4; i++) data[28 + i] ^ data[4 + i]]));
    expect(ip, InternetAddress.loopbackIPv4);
  }, timeout: Timeout.none);

  test('an agent that is not a rendezvous server does not answer STUN',
      () async {
    if (skipped()) return;
    final agent = await startLayer(0xb2, rendezvousServer: false);

    final (data, _) = await bind(agent.boundPort!, const Duration(seconds: 1));

    expect(data, isNull);
  }, timeout: Timeout.none);
}
