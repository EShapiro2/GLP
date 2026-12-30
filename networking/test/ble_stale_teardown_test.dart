import 'dart:typed_data';

import 'package:cryptography/cryptography.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:grassroots_networking/grassroots_networking.dart';
import 'package:grassroots_networking_core/src/session/noise_session_manager.dart';
import 'package:sodium_libs/sodium_libs_sumo.dart';

import 'helpers/sodium_test_bootstrap.dart';

/// The teardown of a silent BLE attachment ends the pair's PAN session with
/// its legs: "A peer silent for two consecutive intervals is stale on that
/// underlay" (GNA §2.5, Heartbeat), and "When this check marks a connection
/// as stale, the agent severs both GATT legs before synthesizing the
/// disconnect" (§2.5, Role per underlay).  A session left standing after its
/// legs are cleared outlives them, since the later path drop finds no peer to
/// report, and a new leg could join it hours later (Grassroots-Audit #271,
/// finding 2).
void main() {
  TestWidgetsFlutterBinding.ensureInitialized();

  late SodiumSumo sodium;
  setUpAll(() async {
    sodium = await initTestSodium();
  });

  Future<GrassrootsIdentity> identity() async =>
      GrassrootsIdentity.create(keyPair: await Ed25519().newKeyPair());

  GrassrootsPacket handshake(Uint8List payload) =>
      GrassrootsPacket(type: PacketType.noiseHandshake, payload: payload);

  Future<void> establish(NoiseSessionManager initiator,
      NoiseSessionManager responder, GrassrootsIdentity responderId,
      PeerTransport transport) async {
    final m1 = await initiator.startHandshake(transport, responderId.publicKey,
        pattern: NoisePattern.ik, peerId: 'to-responder');
    final m2 = await responder.handleHandshakePacket(handshake(m1!),
        transport: transport,
        peerId: 'to-initiator',
        acceptFirstMessage: (pattern, _) => pattern == NoisePattern.ik);
    await initiator.handleHandshakePacket(handshake(m2.responsePayload!),
        transport: transport,
        peerId: 'to-responder',
        acceptFirstMessage: (_, __) => false);
  }

  test(
      'the stale BLE teardown severs both GATT legs and ends the pair\'s PAN '
      'session, leaving the peer\'s WAN session standing', () async {
    final alice = await identity();
    final bob = await identity();
    final aliceSessions = NoiseSessionManager(identity: alice, sodium: sodium);
    final bobSessions = NoiseSessionManager(identity: bob, sodium: sodium);
    await establish(aliceSessions, bobSessions, bob, PeerTransport.bleDirect);
    await establish(aliceSessions, bobSessions, bob, PeerTransport.wan);
    expect(aliceSessions.hasSession(PeerTransport.bleDirect, bob.publicKey),
        isTrue);

    final legs = endStaleBleAttachment(
      PeerState(
        publicKey: bob.publicKey,
        bleCentralDeviceId: 'central:bob-adv',
        blePeripheralDeviceId: 'peripheral:bob-conn',
      ),
      aliceSessions,
    );

    expect(legs, ['central:bob-adv', 'peripheral:bob-conn']);
    expect(aliceSessions.hasSession(PeerTransport.bleDirect, bob.publicKey),
        isFalse);
    expect(aliceSessions.hasSession(PeerTransport.wan, bob.publicKey), isTrue);
  }, timeout: Timeout.none);
}
