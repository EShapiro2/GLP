// A datagram from source port 0 is dropped unanswered (RFC 768: no reply is
// expected), and a refused send does not end the process.

import 'dart:io';
import 'dart:typed_data';

import 'package:cryptography/cryptography.dart';
import 'package:redux/redux.dart';
import 'package:sodium/sodium_sumo.dart';
import 'package:test/test.dart';
import 'package:grassroots_networking_core/grassroots_networking_core.dart';

void main() {
  late SodiumSumo sodium;
  setUpAll(() async {
    sodium = await initHeadlessSodium();
  });

  Future<UdpTransportService> started() async {
    final identity = await GrassrootsIdentity.create(
      keyPair: await Ed25519()
          .newKeyPairFromSeed(Uint8List.fromList(List.filled(32, 0x51))),
    );
    final service = UdpTransportService(
      identity: identity,
      store: Store<AppState>(appReducer, initialState: const AppState()),
      protocolHandler: ProtocolHandler(identity: identity, sodium: sodium),
      sessionOf: (_) => PeerTransport.wan,
    );
    addTearDown(service.dispose);
    expect(await service.initialize(), isTrue);
    await service.start();
    return service;
  }

  Uint8List handshake() => GrassrootsPacket(
        type: PacketType.noiseHandshake,
        payload: Uint8List.fromList(List.filled(48, 7)),
      ).serialize();

  test('a datagram from source port 0 opens no path and reaches no one',
      () async {
    final service = await started();
    final received = <String>[];
    service.onUdpDataReceived = (session, peerId, data) => received.add(peerId);

    service.debugReceiveDatagram(
        Datagram(handshake(), InternetAddress.loopbackIPv4, 0));
    expect(received, isEmpty);

    // The same from a real port is delivered, on a path of its own.
    service.debugReceiveDatagram(
        Datagram(handshake(), InternetAddress.loopbackIPv4, 40999));
    expect(received, hasLength(1));
  });
}
