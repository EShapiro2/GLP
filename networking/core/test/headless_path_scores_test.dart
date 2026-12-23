import 'dart:async';
import 'dart:io';
import 'dart:typed_data';

import 'package:cryptography/cryptography.dart';
import 'package:sodium/sodium_sumo.dart';
import 'package:test/test.dart';

import 'package:grassroots_networking_core/grassroots_networking_core.dart';

import 'helpers/event_waits.dart';
import 'support/webrtc_dart_engine.dart';

/// The headless layer keeps a record of each path to a peer and reports the
/// peer's addresses by `onPeerAddress` (GNA, decision 45).  It holds one
/// session per peer, so it has no order to choose; the records are fed by its
/// sessions, over the loopback here.
///
/// Every wait is on the event it tests, with no clock (networking/CLAUDE.md,
/// rule 4).  Needs a native libsodium, as `headless_api_test.dart` does;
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

  Future<HeadlessGrassrootsNetwork> node(
    int fill, {
    OutboundQueueStore? queueStore,
    HeadlessKnownPeersStore? knownPeersStore,
    ServerAddress? serverAddress,
    WebRtcEngine? engine,
    Duration heartbeatInterval =
        HeadlessGrassrootsNetwork.defaultHeartbeatInterval,
  }) async {
    final layer = HeadlessGrassrootsNetwork(
      identity: await GrassrootsIdentity.create(
        keyPair: await Ed25519()
            .newKeyPairFromSeed(Uint8List.fromList(List.filled(32, fill))),
      ),
      sodium: sodium!,
      outboundQueueStore: queueStore ?? MemoryOutboundQueueStore(),
      knownPeersStore: knownPeersStore,
      serverAddress: serverAddress,
      rendezvousServer: serverAddress != null,
      webRtcEngine: engine,
      heartbeatInterval: heartbeatInterval,
    );
    addTearDown(layer.dispose);
    expect(await layer.start(), isTrue);
    return layer;
  }

  String hexOf(Uint8List bytes) =>
      bytes.map((b) => b.toRadixString(16).padLeft(2, '0')).join();

  /// The reports of [layer], and a wait for the first.
  (List<(String, Underlay, String, PeerAddressStatus)>, Future<void>) reports(
      HeadlessGrassrootsNetwork layer) {
    final all = <(String, Underlay, String, PeerAddressStatus)>[];
    final first = Completer<void>();
    layer.onPeerAddress = (pk, underlay, address, status) {
      all.add((hexOf(pk), underlay, address, status));
      if (!first.isCompleted) first.complete();
    };
    return (all, first.future);
  }

  test(
      'a session and a settled message score the address on each side, and '
      'the side that was not given the address reports it answered', () async {
    if (skipped()) return;
    final queue = WatchedQueueStore(MemoryOutboundQueueStore());
    final a = await node(0x71, queueStore: queue);
    final b = await node(0x72);
    final (atA, _) = reports(a);
    final (atB, firstAtB) = reports(b);
    final addressOfA = '127.0.0.1:${a.boundPort}';
    final addressOfB = '127.0.0.1:${b.boundPort}';

    b.putKnownPeer(a.getIdentity());
    a.wan.putPeerAddress(b.getIdentity(), addressOfB);
    final given = a.pathRecords(b.getIdentity()).single;
    expect((given.underlay, given.address, given.source),
        (Underlay.wan, addressOfB, PathSource.glp));
    expect((given.score, given.lastAnsweredAt), (50, null));

    final messageId =
        await a.send(b.getIdentity(), Uint8List.fromList([1]));
    await untilBothReachable(a, b);
    await queue.untilSaved(hexOf(a.getIdentity()),
        (entries) => entries.every((e) => e.messageId != messageId));

    final record = a.pathRecords(b.getIdentity()).single;
    expect((record.address, record.source), (addressOfB, PathSource.glp));
    expect(record.score, greaterThanOrEqualTo(70),
        reason: 'the completed session is a sample of 100');
    expect(record.lastAnsweredAt, isNotNull);
    expect(record.misses, 0);
    expect(record.acked, greaterThan(0),
        reason: 'the fragments acknowledged are in the open window');
    expect(record.acked, lessThanOrEqualTo(record.sent));
    expect(atA, isEmpty, reason: 'GLP supplied the address');

    await firstAtB;
    expect(atB, [
      (
        hexOf(a.getIdentity()),
        Underlay.wan,
        addressOfA,
        PeerAddressStatus.answered
      ),
    ]);
    final observed = b.pathRecords(a.getIdentity()).single;
    expect((observed.address, observed.source),
        (addressOfA, PathSource.session));
  }, timeout: Timeout.none);

  test(
      'a recorded first message sent from elsewhere makes a session, and '
      'neither raises a score nor reports an address', () async {
    if (skipped()) return;
    final a = await node(0x7b);
    final b = await node(0x7c);
    b.putKnownPeer(a.getIdentity());
    final (atB, _) = reports(b);

    // A dials the recorder, which hands its first message to B as its own.
    final recorder =
        await RawDatagramSocket.bind(InternetAddress.loopbackIPv4, 0);
    addTearDown(recorder.close);
    final recorded = Completer<Uint8List>();
    final inSession = Completer<void>();
    recorder.listen((event) {
      if (event != RawSocketEvent.read) return;
      for (var d = recorder.receive(); d != null; d = recorder.receive()) {
        if (d.port == a.boundPort && !recorded.isCompleted) {
          recorded.complete(d.data);
        }
        if (d.port == b.boundPort &&
            d.data.first != PacketType.noiseHandshake.value &&
            !inSession.isCompleted) {
          inSession.complete();
        }
      }
    });
    a.wan.putPeerAddress(b.getIdentity(), '127.0.0.1:${recorder.port}');
    unawaited(a.send(b.getIdentity(), Uint8List.fromList([1])));
    recorder.send(
        await recorded.future, InternetAddress.loopbackIPv4, b.boundPort!);

    // B holds a session by it, and sends into it.
    await inSession.future;
    expect(b.pathRecords(a.getIdentity()).where((r) => r.score != 50), isEmpty);
    expect(
        b.pathRecords(a.getIdentity()).where((r) => r.lastAnsweredAt != null),
        isEmpty);
    expect(atB, isEmpty);
  }, timeout: Timeout.none);

  test(
      'an exception the application throws at a report is its own, and the '
      'session reported stands', () async {
    if (skipped()) return;
    final thrown = Completer<Object>();
    final a = await node(0x7d);
    final b = await runZonedGuarded(() => node(0x7e), (error, _) {
      if (!thrown.isCompleted) thrown.complete(error);
    })!;
    final mistake = StateError('the application\'s mistake');
    b.onPeerAddress = (pk, underlay, address, status) => throw mistake;
    b.putKnownPeer(a.getIdentity());
    a.wan.putPeerAddress(b.getIdentity(), '127.0.0.1:${b.boundPort}');
    await a.send(b.getIdentity(), Uint8List.fromList([1]));
    await untilBothReachable(a, b);
    expect(await thrown.future, same(mistake));
  }, timeout: Timeout.none);

  test(
      'attempts that run out on a peer heard within the heartbeat interval end '
      'the window and count a failure, and a removed peer keeps no record',
      () async {
    if (skipped()) return;
    // So long that the test cannot outlast it.
    final a = await node(0x73, heartbeatInterval: const Duration(minutes: 30));
    final b = await node(0x74);
    b.putKnownPeer(a.getIdentity());
    a.wan.putPeerAddress(b.getIdentity(), '127.0.0.1:${b.boundPort}');
    await a.send(b.getIdentity(), Uint8List.fromList([1]));
    await untilBothReachable(a, b);

    a.debugExhaustAttempts(b.getIdentity());
    final record = a.pathRecords(b.getIdentity()).single;
    expect(record.misses, 1);
    expect((record.sent, record.acked), (0, 0));

    a.removeKnownPeer(b.getIdentity());
    expect(a.pathRecords(b.getIdentity()), isEmpty);
  }, timeout: Timeout.none);

  test('an address read back from the store is recorded when it is dialed, '
      'and reported answered', () async {
    if (skipped()) return;
    final b = await node(0x76);
    final addressOfB = '127.0.0.1:${b.boundPort}';
    final stored = MemoryKnownPeersStore()
      ..save({
        hexOf(b.getIdentity()):
            KnownPeerRecord(address: addressOfB, webRtc: false),
      });
    final a = await node(0x75, knownPeersStore: stored);
    final (atA, _) = reports(a);
    b.putKnownPeer(a.getIdentity());

    await a.send(b.getIdentity(), Uint8List.fromList([1]));
    await untilBothReachable(a, b);
    expect(a.pathRecords(b.getIdentity()).single.source, PathSource.dialed);
    expect(atA, [
      (
        hexOf(b.getIdentity()),
        Underlay.wan,
        addressOfB,
        PeerAddressStatus.answered
      ),
    ]);
  }, timeout: Timeout.none);

  test(
      'a rendezvous server holds a client\'s record while its session stands, '
      'and the client the server\'s while it is declared', () async {
    if (skipped()) return;
    final server = await node(0x77,
        serverAddress: ServerAddress(
            listenPort: 0, publicAddress: '203.0.113.20:9000'));
    final client = await node(0x78);
    client.wan.putRendezvousServer(
        server.getIdentity(), '127.0.0.1:${server.boundPort}');
    expect(client.pathRecords(server.getIdentity()).single.source,
        PathSource.glp);
    await untilBothReachable(client, server);
    expect(server.pathRecords(client.getIdentity()), hasLength(1));

    client.wan.removeRendezvousServer(server.getIdentity());
    expect(client.pathRecords(server.getIdentity()), isEmpty);
    await server.stop();
    expect(server.pathRecords(client.getIdentity()), isEmpty);
  }, timeout: Timeout.none);

  test('a WebRTC path has one record, without an address, and no report',
      () async {
    if (skipped()) return;
    final a = await node(0x79, engine: WebRtcDartEngine());
    final b = await node(0x7a, engine: WebRtcDartEngine());
    final (atA, _) = reports(a);
    a.putKnownPeer(b.getIdentity());
    b.putKnownPeer(a.getIdentity());
    final cardA = await a.wan.webRtcCard(b.getIdentity());
    final cardB = await b.wan.webRtcCard(a.getIdentity());
    await a.wan.punchWebRtc(b.getIdentity(), cardB);
    await b.wan.punchWebRtc(a.getIdentity(), cardA);
    await untilBothReachable(a, b);

    final record = a.pathRecords(b.getIdentity()).single;
    expect((record.underlay, record.address, record.source),
        (Underlay.wan, null, null));
    expect(record.score, greaterThanOrEqualTo(70));
    expect(atA, isEmpty);
  }, timeout: Timeout.none);
}
