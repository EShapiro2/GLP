// A peer that moves to a new address and then goes leaves nothing at its old
// address: a handshake from that address, a new peer's, opens a path.
// Device run of 2026-12-27: a home router gave a Pixel an outside port that
// an earlier key had left, and the server dropped all its datagrams.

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
          .newKeyPairFromSeed(Uint8List.fromList(List.filled(32, 0x61))),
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

  final loopback = InternetAddress.loopbackIPv4;
  const old = 41001;
  const moved = 41002;
  final peerHex = 'ab' * 32;

  test(
      'a handshake from the address a gone peer left opens a path, not '
      'a silent drop', () async {
    final service = await started();
    final received = <String>[];
    service.onUdpDataReceived = (session, peerId, data) => received.add(peerId);

    // The peer contacts the server from its old port and is identified.
    service.debugReceiveDatagram(Datagram(handshake(), loopback, old));
    final id = service.mapIncomingConnectionToPubkey(
        '127.0.0.1:$old', peerHex);
    // Then from a new port, and is identified there: its path moves.
    service.debugReceiveDatagram(Datagram(handshake(), loopback, moved));
    service.mapIncomingConnectionToPubkey('127.0.0.1:$moved', peerHex);

    // It goes.
    await service.disconnectFromPeer(id);

    // Another peer's handshake arrives from the old port.
    received.clear();
    service.debugReceiveDatagram(Datagram(handshake(), loopback, old));
    expect(received, ['127.0.0.1:$old'],
        reason: 'delivered on a new inbound path');
  });
}
