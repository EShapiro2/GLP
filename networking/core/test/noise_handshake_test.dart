import 'dart:typed_data';

import 'package:cryptography/cryptography.dart';
import 'package:redux/redux.dart';
import 'package:sodium/sodium_sumo.dart';
import 'package:test/test.dart';

import 'package:grassroots_networking_core/grassroots_networking_core.dart';

/// The two handshakes of GNA §2.6, Session Establishment, at the protocol
/// level: the session manager and, for the ANNOUNCE a session carries, the
/// router. "When the initiator expects a specific responder key, it runs
/// Noise IK: it sends its own static key in the first message, encrypted to
/// the expected key, so only the holder of that key can read or answer it,
/// and the responder never transmits its static key"; "Only a first contact
/// with an unrecognized presence under Open trust has no expected key: there
/// the peers exchange ANNOUNCE first and run Noise XX"; "The responder
/// enforces the trust level"; the final message "(message 2 of IK, message 3
/// of XX)" retransmitted "until the other side's attestation message
/// arrives"; layers whose versions do not agree refused at the
/// handshake.
///
/// GATT is a connection id per leg, `central:` or `peripheral:`, as the BLE
/// carrier names its paths; the GATT carrier itself is not driven here, as
/// `GrassrootsNetwork` takes no fake BLE host (Implementation Notes).
///
/// Needs a native libsodium; self-skips when absent.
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

  NoiseSessionManager manager(GrassrootsIdentity id,
          {LayerVersions versions = LayerVersions.smartphone}) =>
      NoiseSessionManager(identity: id, sodium: sodium!, versions: versions);

  GrassrootsPacket handshake(Uint8List payload) =>
      GrassrootsPacket(type: PacketType.noiseHandshake, payload: payload);

  String hexOf(Uint8List bytes) =>
      bytes.map((b) => b.toRadixString(16).padLeft(2, '0')).join();

  /// Whether [needle] occurs in [haystack].
  bool contains(Uint8List haystack, Uint8List needle) =>
      hexOf(haystack).contains(hexOf(needle));

  /// The sender's version and the message kind an envelope opens with.
  (int, int) envelopeHead(Uint8List payload) =>
      (
        LayerVersions.decode(payload).version,
        payload[LayerVersions.length]
      );

  bool Function(NoisePattern, Uint8List) knownOnly(Uint8List known) =>
      (pattern, key) =>
          pattern == NoisePattern.ik && hexOf(key) == hexOf(known);

  for (final transport in PeerTransport.values) {
    final (initiatorLeg, responderLeg) = transport == PeerTransport.bleDirect
        ? ('central:bob-adv', 'peripheral:alice-conn')
        : ('bob-hex', '127.0.0.1:9601');

    test(
        'IK between known peers over ${transport.name}: the initiator expects '
        'the key, and neither key travels in clear', () async {
      if (skipped()) return;
      final alice = await identityFromSeed(0x31);
      final bob = await identityFromSeed(0x32);
      final aliceSessions = manager(alice);
      final bobSessions = manager(bob);

      final m1 = (await aliceSessions.startHandshake(
        transport,
        bob.publicKey,
        pattern: NoisePattern.ik,
        peerId: initiatorLeg,
      ))!;
      expect(envelopeHead(m1), (10, 0x11));
      expect(contains(m1, alice.publicKey), isFalse,
          reason: 'the initiator\'s key travels encrypted to the expected one');
      expect(aliceSessions.handshakeRetransmitPayload(transport, bob.publicKey),
          m1,
          reason: 'message 1 is retransmitted until message 2 arrives');

      final asked = <(NoisePattern, String)>[];
      final atBob = await bobSessions.handleHandshakePacket(
        handshake(m1),
        transport: transport,
        peerId: responderLeg,
        acceptFirstMessage: (pattern, key) {
          asked.add((pattern, hexOf(key)));
          return knownOnly(alice.publicKey)(pattern, key);
        },
      );
      expect(asked, [(NoisePattern.ik, hexOf(alice.publicKey))],
          reason: 'the responder learns the initiator from message 1 alone');
      expect(atBob.remotePubkey, alice.publicKey);
      expect(atBob.pattern, NoisePattern.ik);
      expect(atBob.sessionEstablished, isTrue);
      expect(atBob.sentFinal, isTrue);
      expect(atBob.provesPeer, isFalse,
          reason: 'message 1 may be a recorded one');
      final m2 = atBob.responsePayload!;
      expect(envelopeHead(m2), (10, 0x12));
      expect(contains(m2, bob.publicKey), isFalse,
          reason: 'the responder never transmits its static key');
      expect(bobSessions.finalHandshakePayload(transport, alice.publicKey), m2,
          reason: 'message 2 is retransmitted until the attestation arrives');

      final atAlice = await aliceSessions.handleHandshakePacket(
        handshake(m2),
        transport: transport,
        peerId: initiatorLeg,
        acceptFirstMessage: (_, __) => fail('message 2 is no first message'),
      );
      expect(atAlice.remotePubkey, bob.publicKey);
      expect(atAlice.sessionEstablished, isTrue);
      expect(atAlice.sentFinal, isFalse);
      expect(atAlice.provesPeer, isTrue);
      expect(aliceSessions.finalHandshakePayload(transport, bob.publicKey),
          isNull);
      expect(aliceSessions.handshakeHashFor(transport, bob.publicKey),
          bobSessions.handshakeHashFor(transport, alice.publicKey));

      final clear = GrassrootsPacket(
          type: PacketType.fragment, payload: Uint8List.fromList([7, 7]));
      final sealed = await aliceSessions.encryptPacket(clear,
          transport: transport, remotePubkey: bob.publicKey);
      final (opened, sender, _) = await bobSessions.decryptPacket(sealed,
          transport: transport, peerId: responderLeg);
      expect(opened.payload, clear.payload);
      expect(sender, alice.publicKey);
    });
  }

  test(
      'over GATT a second leg is identified by the ANNOUNCE the session '
      'carries on it, which the router hands on as in-session', () async {
    if (skipped()) return;
    final alice = await identityFromSeed(0x33);
    final bob = await identityFromSeed(0x34);
    final aliceSessions = manager(alice);
    final bobSessions = manager(bob);
    const transport = PeerTransport.bleDirect;

    final m1 = (await aliceSessions.startHandshake(transport, bob.publicKey,
        pattern: NoisePattern.ik, peerId: 'central:bob-adv'))!;
    final atBob = await bobSessions.handleHandshakePacket(handshake(m1),
        transport: transport,
        peerId: 'peripheral:alice-conn',
        acceptFirstMessage: knownOnly(alice.publicKey));
    await aliceSessions.handleHandshakePacket(handshake(atBob.responsePayload!),
        transport: transport,
        peerId: 'central:bob-adv',
        acceptFirstMessage: (_, __) => false);

    // Bob's reverse leg: Bob dials Alice, and the leg reaches Alice as a
    // peripheral path no handshake ran on.
    final announce = GrassrootsPacket(
      type: PacketType.announce,
      payload: ProtocolHandler(identity: bob, sodium: sodium!)
          .createAnnouncePayload(),
    );
    final sealed = await bobSessions.encryptPacket(announce,
        transport: transport, remotePubkey: alice.publicKey);
    expect(sealed.type, PacketType.secureAnnounce);

    final store = Store<AppState>(appReducer, initialState: const AppState());
    // The first leg's handshake recorded Bob on it, as the layer does when a
    // handshake completes: the pair's PAN session is live.
    store.dispatch(PeerAnnounceReceivedAction(
      publicKey: bob.publicKey,
      protocolVersion: LayerVersions.smartphone.version,
      underSession: true,
      bleCentralDeviceId: 'central:bob-adv',
    ));
    final router = MessageRouter(
      store: store,
      protocolHandler: ProtocolHandler(identity: alice, sodium: sodium!),
      fragmentHandler: FragmentHandler(),
    );
    router.decryptSessionPacket = (packet, t, {String? peerId}) async {
      try {
        return await aliceSessions.decryptPacket(packet,
            transport: t, peerId: peerId);
      } catch (_) {
        return null;
      }
    };
    final announced = <(String, bool)>[];
    router.onPeerAnnounced =
        (data, t, {String? udpPeerId, bool inSession = false}) =>
            announced.add((hexOf(data.publicKey), inSession));

    await router.processPacket(
      GrassrootsPacket.deserialize(sealed.serialize()),
      transport: transport,
      bleDeviceId: 'peripheral:bob-reverse',
      bleRole: BleRole.peripheral,
    );
    expect(announced, [(hexOf(bob.publicKey), true)]);
    expect(
        store.state.peers.getPeerByPubkey(bob.publicKey)?.blePeripheralDeviceId,
        'peripheral:bob-reverse',
        reason: 'the leg is now Bob\'s');

    // A session ANNOUNCE whose record names another key than its session's
    // is dropped.
    final mallory = await identityFromSeed(0x35);
    final forged = await bobSessions.encryptPacket(
        GrassrootsPacket(
          type: PacketType.announce,
          payload: ProtocolHandler(identity: mallory, sodium: sodium!)
              .createAnnouncePayload(),
        ),
        transport: transport,
        remotePubkey: alice.publicKey);
    await router.processPacket(forged,
        transport: transport,
        bleDeviceId: 'peripheral:bob-reverse',
        bleRole: BleRole.peripheral);
    expect(announced, hasLength(1));
  });

  test(
      'a second GATT leg joins the standing PAN session: the router reports '
      'the leg joined once, when the ANNOUNCE its session carries first maps '
      'it, and the session that opened it is not replaced (decision 50)',
      () async {
    if (skipped()) return;
    final alice = await identityFromSeed(0x38);
    final bob = await identityFromSeed(0x39);
    final aliceSessions = manager(alice);
    final bobSessions = manager(bob);
    const transport = PeerTransport.bleDirect;

    final m1 = (await aliceSessions.startHandshake(transport, bob.publicKey,
        pattern: NoisePattern.ik, peerId: 'central:bob-adv'))!;
    final atBob = await bobSessions.handleHandshakePacket(handshake(m1),
        transport: transport,
        peerId: 'peripheral:alice-conn',
        acceptFirstMessage: knownOnly(alice.publicKey));
    await aliceSessions.handleHandshakePacket(handshake(atBob.responsePayload!),
        transport: transport,
        peerId: 'central:bob-adv',
        acceptFirstMessage: (_, __) => false);

    final store = Store<AppState>(appReducer, initialState: const AppState());
    // The first leg's handshake recorded Bob on it, as the layer does when a
    // handshake completes: the pair's PAN session is live.
    store.dispatch(PeerAnnounceReceivedAction(
      publicKey: bob.publicKey,
      protocolVersion: LayerVersions.smartphone.version,
      underSession: true,
      bleCentralDeviceId: 'central:bob-adv',
    ));
    final router = MessageRouter(
      store: store,
      protocolHandler: ProtocolHandler(identity: alice, sodium: sodium!),
      fragmentHandler: FragmentHandler(),
    );
    router.decryptSessionPacket = (packet, t, {String? peerId}) async {
      try {
        return await aliceSessions.decryptPacket(packet,
            transport: t, peerId: peerId);
      } catch (_) {
        return null;
      }
    };
    final joined = <(String, String)>[];
    router.onBleLegJoined =
        (pubkey, deviceId) => joined.add((hexOf(pubkey), deviceId));

    Future<GrassrootsPacket> bobAnnounce() async => GrassrootsPacket.deserialize(
        (await bobSessions.encryptPacket(
                GrassrootsPacket(
                  type: PacketType.announce,
                  payload: ProtocolHandler(identity: bob, sodium: sodium!)
                      .createAnnouncePayload(),
                ),
                transport: transport,
                remotePubkey: alice.publicKey))
            .serialize());

    // A packet sealed before the reverse leg comes up, still in flight on
    // the first leg.
    final inFlight = await bobSessions.encryptPacket(
        GrassrootsPacket(type: PacketType.announce, payload: Uint8List(3)),
        transport: transport,
        remotePubkey: alice.publicKey);

    // Bob's reverse leg reaches Alice as a peripheral path: the join.
    await router.processPacket(await bobAnnounce(),
        transport: transport,
        bleDeviceId: 'peripheral:bob-reverse',
        bleRole: BleRole.peripheral);
    expect(joined, [(hexOf(bob.publicKey), 'peripheral:bob-reverse')]);

    // The heartbeat on the same leg maps nothing new and is no join.
    await router.processPacket(await bobAnnounce(),
        transport: transport,
        bleDeviceId: 'peripheral:bob-reverse',
        bleRole: BleRole.peripheral);
    expect(joined, hasLength(1));

    // The packet sealed before the join still opens: no session replaced.
    final (opened, sender, _) = await aliceSessions.decryptPacket(inFlight,
        transport: transport, peerId: 'central:bob-adv');
    expect(opened.payload, Uint8List(3));
    expect(sender, bob.publicKey);
  });

  test(
      'a second GATT leg does not join a stale PAN session: a packet under '
      'the session on a leg not yet the peer\'s is dropped, the leg left '
      'unmapped and the session\'s clock not refreshed, when the session was '
      'silent past two heartbeat intervals or has no traffic on record (GNA '
      '§2.5, Heartbeat; decision 50; Grassroots-Audit #271)', () async {
    if (skipped()) return;
    final alice = await identityFromSeed(0x3a);
    final bob = await identityFromSeed(0x3b);
    final aliceSessions = manager(alice);
    final bobSessions = manager(bob);
    const transport = PeerTransport.bleDirect;

    final m1 = (await aliceSessions.startHandshake(transport, bob.publicKey,
        pattern: NoisePattern.ik, peerId: 'central:bob-adv'))!;
    final atBob = await bobSessions.handleHandshakePacket(handshake(m1),
        transport: transport,
        peerId: 'peripheral:alice-conn',
        acceptFirstMessage: knownOnly(alice.publicKey));
    await aliceSessions.handleHandshakePacket(handshake(atBob.responsePayload!),
        transport: transport,
        peerId: 'central:bob-adv',
        acceptFirstMessage: (_, __) => false);

    final eightHoursAgo = DateTime.now().subtract(const Duration(hours: 8));
    final staleBob = PeerState(
      publicKey: bob.publicKey,
      lastSeen: eightHoursAgo,
      lastBleSeen: eightHoursAgo,
      bleCentralDeviceId: 'central:bob-adv',
    );

    for (final initial in [
      // Held eight hours with its first leg still on record, silent.
      AppState(peers: PeersState(peers: {hexOf(bob.publicKey): staleBob})),
      // Held with no traffic on record: its legs gone, its clock cleared.
      const AppState(),
    ]) {
      final store = Store<AppState>(appReducer, initialState: initial);
      final router = MessageRouter(
        store: store,
        protocolHandler: ProtocolHandler(identity: alice, sodium: sodium!),
        fragmentHandler: FragmentHandler(),
      );
      router.decryptSessionPacket = (packet, t, {String? peerId}) async {
        try {
          return await aliceSessions.decryptPacket(packet,
              transport: t, peerId: peerId);
        } catch (_) {
          return null;
        }
      };
      final joined = <String>[];
      router.onBleLegJoined = (_, deviceId) => joined.add(deviceId);

      final announce = GrassrootsPacket.deserialize((await bobSessions
              .encryptPacket(
                  GrassrootsPacket(
                    type: PacketType.announce,
                    payload: ProtocolHandler(identity: bob, sodium: sodium!)
                        .createAnnouncePayload(),
                  ),
                  transport: transport,
                  remotePubkey: alice.publicKey))
          .serialize());
      await router.processPacket(announce,
          transport: transport,
          bleDeviceId: 'peripheral:bob-reverse',
          bleRole: BleRole.peripheral);

      expect(joined, isEmpty);
      final peer = store.state.peers.getPeerByPubkey(bob.publicKey);
      expect(peer?.blePeripheralDeviceId, isNull);
      expect(peer?.lastBleSeen,
          initial.peers.peers.isEmpty ? isNull : eightHoursAgo);
    }
  }, timeout: Timeout.none);

  test(
      'XX for an Open first contact: three messages, each delivered key '
      'checked against the claim, the initiator sending the final one',
      () async {
    if (skipped()) return;
    final alice = await identityFromSeed(0x36);
    final bob = await identityFromSeed(0x37);
    final aliceSessions = manager(alice);
    final bobSessions = manager(bob);
    const transport = PeerTransport.wan;
    // After ANNOUNCE each holds the other's claimed key; Open accepts XX.
    bool openFor(NoisePattern pattern, Uint8List key) =>
        pattern == NoisePattern.xx && hexOf(key) == hexOf(alice.publicKey);

    final m1 = (await aliceSessions.startHandshake(transport, bob.publicKey,
        pattern: NoisePattern.xx, peerId: hexOf(bob.publicKey)))!;
    expect(envelopeHead(m1), (10, 0x01));
    final atBob = await bobSessions.handleHandshakePacket(handshake(m1),
        transport: transport,
        peerId: hexOf(alice.publicKey),
        acceptFirstMessage: openFor);
    expect(atBob.sessionEstablished, isFalse);
    final m2 = atBob.responsePayload!;
    expect(envelopeHead(m2), (10, 0x02));
    expect(bobSessions.handshakeRetransmitPayload(transport, alice.publicKey),
        m2);

    final atAlice = await aliceSessions.handleHandshakePacket(handshake(m2),
        transport: transport,
        peerId: hexOf(bob.publicKey),
        acceptFirstMessage: (_, __) => false);
    expect(atAlice.sessionEstablished, isTrue);
    expect(atAlice.sentFinal, isTrue);
    expect(atAlice.provesPeer, isTrue);
    final m3 = atAlice.responsePayload!;
    expect(envelopeHead(m3), (10, 0x03));
    expect(aliceSessions.finalHandshakePayload(transport, bob.publicKey), m3);

    final done = await bobSessions.handleHandshakePacket(handshake(m3),
        transport: transport,
        peerId: hexOf(alice.publicKey),
        acceptFirstMessage: (_, __) => false);
    expect(done.sessionEstablished, isTrue);
    expect(done.provesPeer, isTrue);
    expect(done.remotePubkey, alice.publicKey);
    expect(aliceSessions.handshakeHashFor(transport, bob.publicKey),
        bobSessions.handshakeHashFor(transport, alice.publicKey));

    // A retransmitted message 2 after completion is answered with the same
    // message 3, establishing nothing again.
    final again = await aliceSessions.handleHandshakePacket(handshake(m2),
        transport: transport,
        peerId: hexOf(bob.publicKey),
        acceptFirstMessage: (_, __) => false);
    expect(again.sessionEstablished, isFalse);
    expect(again.responsePayload, m3);
  });

  test(
      'XX: a delivered static that is not the claimed key\'s aborts the '
      'handshake', () async {
    if (skipped()) return;
    final alice = await identityFromSeed(0x38);
    final bob = await identityFromSeed(0x39);
    final mallory = await identityFromSeed(0x3a);
    final aliceSessions = manager(alice);
    final mallorySessions = manager(mallory);
    const transport = PeerTransport.wan;

    final m1 = (await aliceSessions.startHandshake(transport, bob.publicKey,
        pattern: NoisePattern.xx))!;
    final atMallory = await mallorySessions.handleHandshakePacket(
        handshake(m1),
        transport: transport,
        acceptFirstMessage: (_, __) => true);
    // The claim (after the versions and the kind) is rewritten to Bob's.
    final tampered = Uint8List.fromList(atMallory.responsePayload!)
      ..setRange(LayerVersions.length + 1, LayerVersions.length + 33,
          bob.publicKey);
    final result = await aliceSessions.handleHandshakePacket(
        handshake(tampered),
        transport: transport,
        acceptFirstMessage: (_, __) => false);
    expect(result.sessionEstablished, isFalse);
    expect(aliceSessions.hasSession(transport, bob.publicKey), isFalse);
  });

  test(
      'IK: a first message sent to another key than the responder\'s does not '
      'open, and a responder answers only from what its trust check accepts',
      () async {
    if (skipped()) return;
    final alice = await identityFromSeed(0x3b);
    final bob = await identityFromSeed(0x3c);
    final carol = await identityFromSeed(0x3d);
    final aliceSessions = manager(alice);
    final bobSessions = manager(bob);
    final carolSessions = manager(carol);
    const transport = PeerTransport.wan;

    // Alice expects Carol's key; Bob, who holds another, cannot read it.
    final toCarol = (await aliceSessions.startHandshake(transport,
        carol.publicKey, pattern: NoisePattern.ik))!;
    await expectLater(
        bobSessions.handleHandshakePacket(handshake(toCarol),
            transport: transport, acceptFirstMessage: (_, __) => true),
        throwsFormatException);

    // Carol's trust check refuses Alice: no response, no state.
    var responded = false;
    await expectLater(
        carolSessions.handleHandshakePacket(handshake(toCarol),
            transport: transport,
            acceptFirstMessage: knownOnly(bob.publicKey),
            sendResponse: (_, __) async => responded = true),
        throwsStateError);
    expect(responded, isFalse);
    expect(carolSessions.hasSession(transport, alice.publicKey), isFalse);
    expect(carolSessions.finalHandshakePayload(transport, alice.publicKey),
        isNull);

    // And no XX first message, from any key, where the check refuses XX.
    final xx = (await bobSessions.startHandshake(transport, carol.publicKey,
        pattern: NoisePattern.xx))!;
    await expectLater(
        carolSessions.handleHandshakePacket(handshake(xx),
            transport: transport,
            acceptFirstMessage: (pattern, _) => pattern == NoisePattern.ik,
            sendResponse: (_, __) async => responded = true),
        throwsStateError);
    expect(responded, isFalse);
    expect(carolSessions.hasSession(transport, bob.publicKey), isFalse);
  });

  test(
      'IK: a retransmitted message 1 is answered with the same message 2, the '
      'session it established standing; a replayed message 1 ends nothing, '
      'and a new handshake replaces the session once it completes',
      () async {
    if (skipped()) return;
    final alice = await identityFromSeed(0x3e);
    final bob = await identityFromSeed(0x3f);
    final aliceSessions = manager(alice);
    final bobSessions = manager(bob);
    const transport = PeerTransport.wan;
    final completed = <String>[];
    bobSessions.onSessionCompleted =
        (t, pk, peerId) => completed.add('${t.name} ${hexOf(pk)} $peerId');

    Future<Uint8List> sealFrom(NoiseSessionManager sessions, int byte) async =>
        (await sessions.encryptPacket(
                GrassrootsPacket(
                    type: PacketType.fragment,
                    payload: Uint8List.fromList([byte])),
                transport: transport,
                remotePubkey: bob.publicKey))
            .serialize();

    /// The payload Bob opens and the session it opens under, in hex.
    Future<(String, String)> openAtBob(Uint8List sealed) async {
      final (opened, _, hash) = await bobSessions.decryptPacket(
          GrassrootsPacket.deserialize(sealed),
          transport: transport,
          peerId: 'alice-leg',
          remotePubkey: alice.publicKey);
      return (hexOf(opened.payload), hexOf(hash));
    }

    // The first handshake; m1 is what a third party records.
    final m1 = (await aliceSessions.startHandshake(transport, bob.publicKey,
        pattern: NoisePattern.ik))!;
    final first = await bobSessions.handleHandshakePacket(handshake(m1),
        transport: transport, acceptFirstMessage: knownOnly(alice.publicKey));
    await aliceSessions.handleHandshakePacket(
        handshake(first.responsePayload!),
        transport: transport,
        acceptFirstMessage: (_, __) => false);
    final hash = bobSessions.handshakeHashFor(transport, alice.publicKey);
    final again = await bobSessions.handleHandshakePacket(handshake(m1),
        transport: transport, acceptFirstMessage: knownOnly(alice.publicKey));
    expect(again.sessionEstablished, isFalse);
    expect(again.responsePayload, first.responsePayload);
    expect(bobSessions.handshakeHashFor(transport, alice.publicKey), hash);

    // Alice restarts and runs a new handshake.  Bob answers it, and the
    // standing session stays until it completes.
    final restarted = manager(alice);
    final fresh = (await restarted.startHandshake(transport, bob.publicKey,
        pattern: NoisePattern.ik))!;
    final answered = await bobSessions.handleHandshakePacket(handshake(fresh),
        transport: transport, acceptFirstMessage: knownOnly(alice.publicKey));
    expect(answered.sessionEstablished, isFalse,
        reason: 'message 1 alone completes no handshake');
    expect(answered.replacedSession, isFalse);
    expect(answered.responsePayload, isNotNull);
    expect(bobSessions.handshakeHashFor(transport, alice.publicKey), hash,
        reason: 'the live session stands');
    expect(await openAtBob(await sealFrom(aliceSessions, 1)),
        ('01', hexOf(hash!)),
        reason: 'the standing session still carries the pair');
    final retransmitted = await bobSessions.handleHandshakePacket(
        handshake(fresh),
        transport: transport,
        acceptFirstMessage: knownOnly(alice.publicKey));
    expect(retransmitted.responsePayload, answered.responsePayload,
        reason: 'a retransmitted message 1 gets the same message 2');
    expect(completed, isEmpty);

    // The new handshake completes: Alice's first packet under it opens, and
    // its session takes the standing one's place.
    final atRestarted = await restarted.handleHandshakePacket(
        handshake(answered.responsePayload!),
        transport: transport,
        acceptFirstMessage: (_, __) => false);
    expect(atRestarted.sessionEstablished, isTrue);
    final newHash = restarted.handshakeHashFor(transport, bob.publicKey)!;
    expect(newHash, isNot(hash));
    expect(await openAtBob(await sealFrom(restarted, 2)), ('02', hexOf(newHash)));
    expect(completed, ['wan ${hexOf(alice.publicKey)} alice-leg'],
        reason: 'the completion is reported once, before the packet');
    expect(bobSessions.handshakeHashFor(transport, alice.publicKey), newHash);
    expect(bobSessions.finalHandshakePayload(transport, alice.publicKey),
        answered.responsePayload);

    // The first handshake's recorded message 1, replayed against the live
    // session: answered, and never completed, so it ends nothing.
    final replayed = await bobSessions.handleHandshakePacket(handshake(m1),
        transport: transport, acceptFirstMessage: knownOnly(alice.publicKey));
    expect(replayed.sessionEstablished, isFalse);
    expect(replayed.replacedSession, isFalse);
    expect(bobSessions.handshakeHashFor(transport, alice.publicKey), newHash,
        reason: 'a replayed message 1 leaves the live session standing');
    expect(await openAtBob(await sealFrom(restarted, 3)), ('03', hexOf(newHash)));
    expect(completed, hasLength(1));
  });

  test(
      'XX: a message 1 against a live session leaves it standing; a '
      'completed XX handshake replaces it', () async {
    if (skipped()) return;
    final alice = await identityFromSeed(0x3f);
    final bob = await identityFromSeed(0x40);
    final aliceSessions = manager(alice);
    final bobSessions = manager(bob);
    const transport = PeerTransport.wan;
    bool openFor(NoisePattern pattern, Uint8List key) =>
        pattern == NoisePattern.xx && hexOf(key) == hexOf(alice.publicKey);

    Future<Uint8List> sealFrom(NoiseSessionManager sessions, int byte) async =>
        (await sessions.encryptPacket(
                GrassrootsPacket(
                    type: PacketType.fragment,
                    payload: Uint8List.fromList([byte])),
                transport: transport,
                remotePubkey: bob.publicKey))
            .serialize();

    /// The payload Bob opens and the session it opens under, in hex.
    Future<(String, String)> openAtBob(Uint8List sealed) async {
      final (opened, _, hash) = await bobSessions.decryptPacket(
          GrassrootsPacket.deserialize(sealed),
          transport: transport,
          peerId: 'alice-leg',
          remotePubkey: alice.publicKey);
      return (hexOf(opened.payload), hexOf(hash));
    }

    Future<NoiseHandshakeResult> atBob(Uint8List payload) =>
        bobSessions.handleHandshakePacket(handshake(payload),
            transport: transport, peerId: 'alice-leg', acceptFirstMessage: openFor);

    Future<NoiseHandshakeResult> atAlice(
            NoiseSessionManager sessions, Uint8List payload) =>
        sessions.handleHandshakePacket(handshake(payload),
            transport: transport,
            peerId: 'bob-leg',
            acceptFirstMessage: (_, __) => false);

    // The first XX handshake; m1 is what a third party records.
    final m1 = (await aliceSessions.startHandshake(transport, bob.publicKey,
        pattern: NoisePattern.xx, peerId: 'bob-leg'))!;
    final m2 = (await atBob(m1)).responsePayload!;
    final m3 = (await atAlice(aliceSessions, m2)).responsePayload!;
    expect((await atBob(m3)).sessionEstablished, isTrue);
    final hash = bobSessions.handshakeHashFor(transport, alice.publicKey)!;
    expect(await openAtBob(await sealFrom(aliceSessions, 1)), ('01', hexOf(hash)));

    // The recorded message 1, replayed against the live session: answered,
    // and never completed, so it ends nothing.
    final replayed = await atBob(m1);
    expect(replayed.sessionEstablished, isFalse);
    expect(replayed.replacedSession, isFalse);
    expect(replayed.responsePayload, isNotNull);
    expect(bobSessions.hasSession(transport, alice.publicKey), isTrue);
    expect(bobSessions.handshakeHashFor(transport, alice.publicKey), hash,
        reason: 'a replayed message 1 leaves the live session standing');
    expect(await openAtBob(await sealFrom(aliceSessions, 2)), ('02', hexOf(hash)));
    // The standing session's own message 3, retransmitted, completes nothing.
    final staleFinal = await atBob(m3);
    expect(staleFinal.sessionEstablished, isFalse);
    expect(bobSessions.handshakeHashFor(transport, alice.publicKey), hash);

    // Alice restarts and runs a new XX handshake.  Bob answers it, and the
    // standing session stays until it completes.
    final restarted = manager(alice);
    final fresh = (await restarted.startHandshake(transport, bob.publicKey,
        pattern: NoisePattern.xx, peerId: 'bob-leg'))!;
    final answered = await atBob(fresh);
    expect(answered.sessionEstablished, isFalse,
        reason: 'message 1 alone completes no handshake');
    expect(answered.replacedSession, isFalse);
    final freshM2 = answered.responsePayload!;
    expect(bobSessions.handshakeHashFor(transport, alice.publicKey), hash,
        reason: 'the live session stands');
    expect(await openAtBob(await sealFrom(aliceSessions, 3)), ('03', hexOf(hash)),
        reason: 'the standing session still carries the pair');
    expect(bobSessions.handshakeRetransmitPayload(transport, alice.publicKey),
        freshM2,
        reason: 'message 2 is retransmitted until message 3 arrives');
    expect((await atBob(fresh)).responsePayload, freshM2,
        reason: 'a retransmitted message 1 gets the same message 2');

    // The new handshake completes with its message 3, and its session takes
    // the standing one's place.
    final atRestarted = await atAlice(restarted, freshM2);
    expect(atRestarted.sessionEstablished, isTrue);
    final freshM3 = atRestarted.responsePayload!;
    final done = await atBob(freshM3);
    expect(done.sessionEstablished, isTrue);
    expect(done.replacedSession, isTrue);
    expect(done.remotePubkey, alice.publicKey);
    final newHash = restarted.handshakeHashFor(transport, bob.publicKey)!;
    expect(newHash, isNot(hash));
    expect(bobSessions.handshakeHashFor(transport, alice.publicKey), newHash);
    expect(bobSessions.handshakeRetransmitPayload(transport, alice.publicKey),
        isNull);
    expect(await openAtBob(await sealFrom(restarted, 4)), ('04', hexOf(newHash)));
    await expectLater(
        () async => openAtBob(await sealFrom(aliceSessions, 5)),
        throwsA(anything),
        reason: 'the replaced session carries nothing');

    // Its message 3, retransmitted, completes nothing again.
    final again = await atBob(freshM3);
    expect(again.sessionEstablished, isFalse);
    expect(again.replacedSession, isFalse);
    expect(bobSessions.handshakeHashFor(transport, alice.publicKey), newHash);
  });

  test('glare: crossed IK first messages leave the smaller key\'s handshake',
      () async {
    if (skipped()) return;
    final x = await identityFromSeed(0x41);
    final y = await identityFromSeed(0x42);
    final (small, large) =
        hexOf(x.publicKey).compareTo(hexOf(y.publicKey)) < 0 ? (x, y) : (y, x);
    final smallSessions = manager(small);
    final largeSessions = manager(large);
    const transport = PeerTransport.wan;
    bool accept(NoisePattern p, Uint8List k) => p == NoisePattern.ik;

    final fromSmall = (await smallSessions.startHandshake(
        transport, large.publicKey,
        pattern: NoisePattern.ik))!;
    final fromLarge = (await largeSessions.startHandshake(
        transport, small.publicKey,
        pattern: NoisePattern.ik))!;

    final atSmall = await smallSessions.handleHandshakePacket(
        handshake(fromLarge),
        transport: transport,
        acceptFirstMessage: accept);
    expect(atSmall.responsePayload, isNull,
        reason: 'the smaller key keeps its own handshake');
    final atLarge = await largeSessions.handleHandshakePacket(
        handshake(fromSmall),
        transport: transport,
        acceptFirstMessage: accept);
    expect(atLarge.sessionEstablished, isTrue,
        reason: 'the larger key answers the smaller\'s');
    final done = await smallSessions.handleHandshakePacket(
        handshake(atLarge.responsePayload!),
        transport: transport,
        acceptFirstMessage: accept);
    expect(done.sessionEstablished, isTrue);
    expect(smallSessions.handshakeHashFor(transport, large.publicKey),
        largeSessions.handshakeHashFor(transport, small.publicKey));
  });

  /// GNA §3.3 (proximity.tex): "Upon BLE connection to a recognized
  /// presence, the peers establish the IK session ... over the GATT
  /// connection directly", and the Implementation Notes: "A new handshake
  /// against a live session waits beside it and replaces it when it
  /// completes".  A GATT leg that comes up while the pair's PAN session
  /// stands runs its own IK handshake, so the leg is identified on both
  /// sides by the handshake that completes on it (the redial storm of the
  /// Pixel run of 2026-12-12: a leg that no handshake identified was
  /// invisible to the dial guards).
  test(
      'IK over GATT: a new leg toward a peer with a standing session runs '
      'its own handshake beside it, which replaces the session when it '
      'completes, each side told the leg it completed on', () async {
    if (skipped()) return;
    final alice = await identityFromSeed(0x51);
    final bob = await identityFromSeed(0x52);
    final aliceSessions = manager(alice);
    final bobSessions = manager(bob);
    const transport = PeerTransport.bleDirect;
    final completed = <String>[];
    bobSessions.onSessionCompleted =
        (t, pk, peerId) => completed.add('${hexOf(pk)} $peerId');

    // The pair's session, made on the first leg.
    final m1 = (await aliceSessions.startHandshake(transport, bob.publicKey,
        pattern: NoisePattern.ik, peerId: 'central:first'))!;
    final first = await bobSessions.handleHandshakePacket(handshake(m1),
        transport: transport,
        peerId: 'peripheral:first',
        acceptFirstMessage: knownOnly(alice.publicKey));
    await aliceSessions.handleHandshakePacket(
        handshake(first.responsePayload!),
        transport: transport,
        peerId: 'central:first',
        acceptFirstMessage: (_, __) => false);
    final hash = aliceSessions.handshakeHashFor(transport, bob.publicKey)!;

    // Without beside, a standing session starts nothing, as before.
    expect(
        await aliceSessions.startHandshake(transport, bob.publicKey,
            pattern: NoisePattern.ik, peerId: 'central:second'),
        isNull);

    // A second leg comes up: its handshake runs beside the session.
    final beside = await aliceSessions.startHandshake(
        transport, bob.publicKey,
        pattern: NoisePattern.ik,
        peerId: 'central:second',
        besideSession: true);
    expect(beside, isNotNull);
    expect(aliceSessions.handshakeHashFor(transport, bob.publicKey), hash,
        reason: 'the standing session carries the pair meanwhile');
    expect(aliceSessions.handshakeRetransmitPayload(transport, bob.publicKey),
        beside,
        reason: 'message 1 is retransmitted until message 2 arrives');

    final answered = await bobSessions.handleHandshakePacket(
        handshake(beside!),
        transport: transport,
        peerId: 'peripheral:second',
        acceptFirstMessage: knownOnly(alice.publicKey));
    expect(answered.responsePayload, isNotNull);
    expect(bobSessions.handshakeHashFor(transport, alice.publicKey), hash);

    final done = await aliceSessions.handleHandshakePacket(
        handshake(answered.responsePayload!),
        transport: transport,
        peerId: 'central:second',
        acceptFirstMessage: (_, __) => false);
    expect(done.sessionEstablished, isTrue,
        reason: 'message 2 completes the initiator\'s handshake');
    final newHash = aliceSessions.handshakeHashFor(transport, bob.publicKey)!;
    expect(newHash, isNot(hash), reason: 'the new session replaces the old');
    expect(aliceSessions.handshakeRetransmitPayload(transport, bob.publicKey),
        isNull);

    // Alice's first packet under it opens at Bob, on the second leg, and
    // replaces Bob's standing session there too.
    final sealed = (await aliceSessions.encryptPacket(
            GrassrootsPacket(
                type: PacketType.fragment, payload: Uint8List.fromList([7])),
            transport: transport,
            remotePubkey: bob.publicKey))
        .serialize();
    final (opened, _, openedHash) = await bobSessions.decryptPacket(
        GrassrootsPacket.deserialize(sealed),
        transport: transport,
        peerId: 'peripheral:second',
        remotePubkey: alice.publicKey);
    expect(opened.payload, [7]);
    expect(hexOf(openedHash), hexOf(newHash));
    expect(completed, ['${hexOf(alice.publicKey)} peripheral:second'],
        reason: 'the responder learns the leg the handshake completed on');
  });

  test(
      'glare beside a standing session: crossed first messages of two new '
      'legs leave the smaller key\'s handshake, and the larger drops its own',
      () async {
    if (skipped()) return;
    final x = await identityFromSeed(0x53);
    final y = await identityFromSeed(0x54);
    final (small, large) =
        hexOf(x.publicKey).compareTo(hexOf(y.publicKey)) < 0 ? (x, y) : (y, x);
    final smallSessions = manager(small);
    final largeSessions = manager(large);
    const transport = PeerTransport.bleDirect;
    bool accept(NoisePattern p, Uint8List k) => p == NoisePattern.ik;

    // The pair's session.
    final m1 = (await smallSessions.startHandshake(transport, large.publicKey,
        pattern: NoisePattern.ik, peerId: 'central:a'))!;
    final r1 = await largeSessions.handleHandshakePacket(handshake(m1),
        transport: transport, peerId: 'peripheral:a', acceptFirstMessage: accept);
    await smallSessions.handleHandshakePacket(handshake(r1.responsePayload!),
        transport: transport, peerId: 'central:a', acceptFirstMessage: accept);

    // Each side's new leg starts a handshake beside it, and they cross.
    final fromSmall = (await smallSessions.startHandshake(
        transport, large.publicKey,
        pattern: NoisePattern.ik, peerId: 'central:b', besideSession: true))!;
    final fromLarge = (await largeSessions.startHandshake(
        transport, small.publicKey,
        pattern: NoisePattern.ik, peerId: 'central:c', besideSession: true))!;

    final atSmall = await smallSessions.handleHandshakePacket(
        handshake(fromLarge),
        transport: transport,
        peerId: 'peripheral:c',
        acceptFirstMessage: accept);
    expect(atSmall.responsePayload, isNull,
        reason: 'the smaller key keeps its own handshake');
    final atLarge = await largeSessions.handleHandshakePacket(
        handshake(fromSmall),
        transport: transport,
        peerId: 'peripheral:b',
        acceptFirstMessage: accept);
    expect(atLarge.responsePayload, isNotNull,
        reason: 'the larger key answers the smaller\'s');
    expect(
        largeSessions.handshakeRetransmitPayload(transport, small.publicKey),
        isNull,
        reason: 'and drops its own, which is retransmitted no more');
    final done = await smallSessions.handleHandshakePacket(
        handshake(atLarge.responsePayload!),
        transport: transport,
        peerId: 'central:b',
        acceptFirstMessage: accept);
    expect(done.sessionEstablished, isTrue);

    // The larger key's next new-leg handshake starts afresh.
    expect(
        await largeSessions.startHandshake(transport, small.publicKey,
            pattern: NoisePattern.ik, peerId: 'central:c', besideSession: true),
        isNotNull);
  });

  test(
      'onSessionEnded tells each session a reset ends, once it is gone, and '
      'no handshake that made none', () async {
    if (skipped()) return;
    final alice = await identityFromSeed(0x61);
    final bob = await identityFromSeed(0x62);
    final aliceSessions = manager(alice);
    final bobSessions = manager(bob);
    final ended = <(PeerTransport, String, bool)>[];
    aliceSessions.onSessionEnded = (transport, pk) => ended.add(
        (transport, hexOf(pk), aliceSessions.hasSession(transport, pk)));
    bool accept(NoisePattern p, Uint8List k) => p == NoisePattern.ik;

    Future<void> connect(PeerTransport transport) async {
      final m1 = (await aliceSessions.startHandshake(transport, bob.publicKey,
          pattern: NoisePattern.ik))!;
      final answered = await bobSessions.handleHandshakePacket(handshake(m1),
          transport: transport, acceptFirstMessage: accept);
      await aliceSessions.handleHandshakePacket(
          handshake(answered.responsePayload!),
          transport: transport,
          acceptFirstMessage: accept);
    }

    await aliceSessions.startHandshake(PeerTransport.wan, bob.publicKey,
        pattern: NoisePattern.ik);
    aliceSessions.reset(PeerTransport.wan, bob.publicKey);
    aliceSessions.reset(PeerTransport.wan, bob.publicKey);
    expect(ended, isEmpty, reason: 'no session stood');

    await connect(PeerTransport.wan);
    await connect(PeerTransport.lan);
    aliceSessions.reset(PeerTransport.wan, bob.publicKey);
    expect(ended, [(PeerTransport.wan, hexOf(bob.publicKey), false)]);
    aliceSessions.resetTransport(PeerTransport.lan);
    expect(ended.last, (PeerTransport.lan, hexOf(bob.publicKey), false));
    expect(ended, hasLength(2));
  });

  test('a version-6 handshake is refused at the handshake', () async {
    if (skipped()) return;
    final alice = await identityFromSeed(0x43);
    final bob = await identityFromSeed(0x44);
    final bobSessions = manager(bob);
    const transport = PeerTransport.wan;

    // A version-6 peer opens with XX message 1 in the envelope of that
    // version: handshake payload version 2, message 1, the claim, its
    // signature over the claim and the ephemeral, the ephemeral.
    final ephemeral = Uint8List.fromList(List.generate(32, (i) => i + 1));
    final secret = SecureKey.fromList(sodium!, alice.privateKey);
    final signature = sodium!.crypto.sign.detached(
        message: Uint8List.fromList([...alice.publicKey, ...ephemeral]),
        secretKey: secret);
    secret.dispose();
    final v6 = Uint8List.fromList(
        [2, 1, ...alice.publicKey, ...signature, ...ephemeral]);
    var asked = false;
    await expectLater(
        bobSessions.handleHandshakePacket(handshake(v6),
            transport: transport,
            acceptFirstMessage: (_, __) => asked = true),
        throwsFormatException);
    expect(asked, isFalse, reason: 'refused before it is read');

    // This version's envelope bearing version 6 is refused too.
    final m1 = (await manager(alice).startHandshake(transport, bob.publicKey,
        pattern: NoisePattern.ik))!;
    final relabelled = Uint8List.fromList(m1)..setRange(0, 2, [0, 6]);
    await expectLater(
        bobSessions.handleHandshakePacket(handshake(relabelled),
            transport: transport, acceptFirstMessage: (_, __) => true),
        throwsFormatException);
    expect(bobSessions.hasSession(transport, alice.publicKey), isFalse);

    // And bearing version 7, the version before the attestation message
    // carried the application's version number (GNA §2.6).
    final version7 = Uint8List.fromList(m1)..setRange(0, 2, [0, 7]);
    await expectLater(
        bobSessions.handleHandshakePacket(handshake(version7),
            transport: transport, acceptFirstMessage: (_, __) => true),
        throwsFormatException);
    expect(bobSessions.hasSession(transport, alice.publicKey), isFalse);

    // And bearing version 8, the version whose receiver acknowledged every
    // fragment of a message before it saved the message, and sent a
    // whole-message acknowledgment (GNA, 2026-11-08).
    final version8 = Uint8List.fromList(m1)..setRange(0, 2, [0, 8]);
    await expectLater(
        bobSessions.handleHandshakePacket(handshake(version8),
            transport: transport, acceptFirstMessage: (_, __) => true),
        throwsFormatException);
    expect(bobSessions.hasSession(transport, alice.publicKey), isFalse);

    // And a version-6 ANNOUNCE.
    final handler = ProtocolHandler(identity: alice, sodium: sodium!);
    final record = Uint8List.fromList([...alice.publicKey, 0, 6]);
    final resigned =
        Uint8List.fromList([...record, ...handler.signBytes(record)]);
    expect(() => handler.decodeAnnounce(resigned), throwsFormatException);
  });

  test(
      'a server ahead of a smartphone, and compatible back to the version the '
      'smartphone works with, makes a session with it by IK and by XX, and '
      'each knows the versions of the other (GNA §2.6, "Versions")', () async {
    if (skipped()) return;
    const transport = PeerTransport.lan;
    const ahead = LayerVersions(
        kind: LayerKind.server,
        version: 13,
        earliest: 10,
        withSmartphone: 10,
        withServer: 13);
    for (final pattern in NoisePattern.values) {
      final phoneId = await identityFromSeed(0x45);
      final serverId = await identityFromSeed(0x46);
      final phone = manager(phoneId);
      final server = manager(serverId, versions: ahead);
      var from = phone;
      var to = server;
      Uint8List? message = await phone.startHandshake(
          transport, serverId.publicKey,
          pattern: pattern);
      while (message != null) {
        final result = await to.handleHandshakePacket(handshake(message),
            transport: transport, acceptFirstMessage: (_, __) => true);
        message = result.responsePayload;
        (from, to) = (to, from);
      }
      expect(phone.peerVersions(transport, serverId.publicKey)!.version, 13);
      final atServer = server.peerVersions(transport, phoneId.publicKey)!;
      expect(atServer.kind, LayerKind.smartphone);
      expect(ahead.talksAs(atServer), 10);
    }
  });

  test(
      'a peer whose versions do not agree with ours is refused at its first '
      'message, before the trust check, and answered nothing', () async {
    if (skipped()) return;
    const transport = PeerTransport.wan;
    final phoneId = await identityFromSeed(0x47);
    final serverId = await identityFromSeed(0x48);
    final server = manager(serverId, versions: LayerVersions.server);
    // It works with a version of a server's layer that this server has not.
    final phone = manager(phoneId,
        versions: const LayerVersions(
            kind: LayerKind.smartphone,
            version: 11,
            earliest: 10,
            withSmartphone: 10,
            withServer: 11));
    final m1 = (await phone.startHandshake(transport, serverId.publicKey,
        pattern: NoisePattern.ik))!;
    var asked = false;
    await expectLater(
        server.handleHandshakePacket(handshake(m1),
            transport: transport,
            acceptFirstMessage: (_, __) => asked = true),
        throwsFormatException);
    expect(asked, isFalse);
    expect(server.hasSession(transport, phoneId.publicKey), isFalse);
  });

  test('a version declaration altered on the way makes no session', () async {
    if (skipped()) return;
    const transport = PeerTransport.wan;
    final alice = await identityFromSeed(0x49);
    final bob = await identityFromSeed(0x4a);
    final m1 = (await manager(alice).startHandshake(transport, bob.publicKey,
        pattern: NoisePattern.ik))!;
    // Version 11, still compatible back to 10: the two would agree.
    final altered = Uint8List.fromList(m1)..setRange(0, 2, [0, 11]);
    final bobSessions = manager(bob);
    await expectLater(
        bobSessions.handleHandshakePacket(handshake(altered),
            transport: transport, acceptFirstMessage: (_, __) => true),
        throwsFormatException);
    expect(bobSessions.hasSession(transport, alice.publicKey), isFalse);
  });

  test(
      'a packet accepted once is refused for the rest of its session, however '
      'many newer ones came between (GLP issue 254)', () async {
    if (skipped()) return;
    const transport = PeerTransport.wan;
    final alice = await identityFromSeed(0x31);
    final bob = await identityFromSeed(0x32);
    final aliceSessions = manager(alice);
    final bobSessions = manager(bob);
    final m1 = (await aliceSessions.startHandshake(transport, bob.publicKey,
        pattern: NoisePattern.ik, peerId: 'bob-hex'))!;
    final atBob = await bobSessions.handleHandshakePacket(handshake(m1),
        transport: transport,
        peerId: '127.0.0.1:9601',
        acceptFirstMessage: knownOnly(alice.publicKey));
    await aliceSessions.handleHandshakePacket(handshake(atBob.responsePayload!),
        transport: transport,
        peerId: 'bob-hex',
        acceptFirstMessage: (_, __) => false);

    Future<GrassrootsPacket> packet(int n) => aliceSessions.encryptPacket(
        GrassrootsPacket(
            type: PacketType.announce, payload: Uint8List.fromList([n & 0xff])),
        transport: transport,
        remotePubkey: bob.publicKey);
    Future<int> open(GrassrootsPacket p) async => (await bobSessions
            .decryptPacket(p,
                transport: transport, remotePubkey: alice.publicKey))
        .$1
        .payload
        .single;

    final packets = [for (var n = 0; n < 2100; n++) await packet(n)];
    expect(await open(packets[0]), 0);
    expect(await open(packets[2]), 2, reason: 'one is late');
    expect(await open(packets[1]), 1, reason: 'a late one is accepted once');
    await expectLater(open(packets[1]), throwsStateError);
    for (var n = 3; n < 2090; n++) {
      await open(packets[n]);
    }
    for (final n in [0, 1, 2, 41, 42, 2089]) {
      await expectLater(open(packets[n]), throwsStateError,
          reason: 'packet $n was accepted before');
    }

    // A jump over more than the window: what was accepted stays refused, and
    // one in the window that is late is accepted once.
    final later = [for (var n = 0; n < 2200; n++) await packet(n)];
    expect(await open(later.last), 2199 & 0xff);
    await expectLater(open(packets[2089]), throwsStateError);
    expect(await open(later[2198]), 2198 & 0xff);
    await expectLater(open(later[2198]), throwsStateError);
  });
}
