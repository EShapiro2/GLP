import 'dart:async';
import 'dart:typed_data';

import 'package:cryptography/cryptography.dart';
import 'package:sodium/sodium_sumo.dart';
import 'package:test/test.dart';

import 'package:grassroots_networking_core/grassroots_networking_core.dart';

import 'support/fake_webrtc_engine.dart';
import 'support/webrtc_dart_engine.dart';

/// The headless layer connects to a peer over a WebRTC data channel from a
/// swapped pair of cards (GNA §4.3, `wan.webRtcCard(pk)` and
/// `wan.punchWebRtc(pk, card)`): each side makes its card, GLP carries it to
/// the other, and each completes the connection from the other's.  Inside the
/// channel, the same packets as over UDP: the Noise IK handshake, started by
/// the side whose key is the smaller, the attestation exchange, then the
/// messages.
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

  Future<GrassrootsIdentity> identityFromSeed(int fill) async =>
      GrassrootsIdentity.create(
        keyPair: await Ed25519()
            .newKeyPairFromSeed(Uint8List.fromList(List.filled(32, fill))),
      );

  /// A headless layer with no server address, given [engine], started; with
  /// [heartbeatInterval] in place of the default.
  Future<(HeadlessGrassrootsNetwork, _Events)> layer(
    int fill, {
    WebRtcEngine? engine,
    Duration heartbeatInterval =
        HeadlessGrassrootsNetwork.defaultHeartbeatInterval,
  }) async {
    final network = HeadlessGrassrootsNetwork(
      identity: await identityFromSeed(fill),
      sodium: sodium!,
      outboundQueueStore: MemoryOutboundQueueStore(),
      webRtcEngine: engine,
      heartbeatInterval: heartbeatInterval,
    );
    addTearDown(network.dispose);
    final events = _Events(network);
    expect(await network.start(), isTrue);
    return (network, events);
  }

  /// Two layers over webrtc_dart, each a known peer of the other, connected
  /// by swapped cards.
  Future<(HeadlessGrassrootsNetwork, _Events, HeadlessGrassrootsNetwork,
      _Events)> connectedPair(int fillA, int fillB,
      {Duration heartbeatInterval =
          HeadlessGrassrootsNetwork.defaultHeartbeatInterval}) async {
    final (a, aEvents) = await layer(fillA,
        engine: WebRtcDartEngine(), heartbeatInterval: heartbeatInterval);
    final (b, bEvents) = await layer(fillB,
        engine: WebRtcDartEngine(), heartbeatInterval: heartbeatInterval);
    a.putKnownPeer(b.getIdentity());
    b.putKnownPeer(a.getIdentity());

    final cardA = await a.wan.webRtcCard(b.getIdentity());
    final cardB = await b.wan.webRtcCard(a.getIdentity());
    await a.wan.punchWebRtc(b.getIdentity(), cardB);
    await b.wan.punchWebRtc(a.getIdentity(), cardA);
    return (a, aEvents, b, bEvents);
  }

  test(
      'two headless layers connect by cards and each reports the other '
      'connected over the WAN, unattested', () async {
    if (skipped()) return;
    final (a, aEvents, b, bEvents) = await connectedPair(0xe1, 0xe2);

    expect(await aEvents.connected(b.getIdentity()), (Underlay.wan, null));
    expect(await bEvents.connected(a.getIdentity()), (Underlay.wan, null));
    expect(a.isPeerReachable(b.getIdentity()), isTrue);
    expect(b.isPeerReachable(a.getIdentity()), isTrue);
  }, timeout: Timeout.none);

  test('a message sent each way is delivered once', () async {
    if (skipped()) return;
    final (a, aEvents, b, bEvents) = await connectedPair(0xe3, 0xe4);
    await aEvents.connected(b.getIdentity());
    await bEvents.connected(a.getIdentity());

    final toB = Uint8List.fromList([1, 2, 3]);
    final toA = Uint8List.fromList([4, 5, 6]);
    final atB = bEvents.received(a.getIdentity(), toB);
    final atA = aEvents.received(b.getIdentity(), toA);
    expect(await a.send(b.getIdentity(), toB), isNotNull);
    expect(await b.send(a.getIdentity(), toA), isNotNull);
    expect(await atB, Underlay.wan);
    expect(await atA, Underlay.wan);

    // A second message each way, sent after the first was delivered: once it
    // has arrived, the first has been delivered exactly once.
    final againToB = Uint8List.fromList([7]);
    final againToA = Uint8List.fromList([8]);
    final againAtB = bEvents.received(a.getIdentity(), againToB);
    final againAtA = aEvents.received(b.getIdentity(), againToA);
    await a.send(b.getIdentity(), againToB);
    await b.send(a.getIdentity(), againToA);
    await againAtB;
    await againAtA;
    expect(bEvents.count(a.getIdentity(), toB), 1);
    expect(aEvents.count(b.getIdentity(), toA), 1);
  }, timeout: Timeout.none);

  test('the store shows each peer authenticated and reachable on its first '
      'session', () async {
    if (skipped()) return;
    final (a, aEvents, b, bEvents) = await connectedPair(0xe5, 0xe6);
    await aEvents.connected(b.getIdentity());
    await bEvents.connected(a.getIdentity());

    // Each side's store: whether the peer's WAN session is authenticated,
    // whether it is attested, and whether the peer is reachable.
    ({bool? authenticated, bool attested, bool? reachable}) facts(
        HeadlessGrassrootsNetwork layer, Uint8List peer) {
      final state = layer.store.state.peers.getPeerByPubkey(peer);
      return (
        authenticated: state?.wanAuthenticated,
        attested: state?.attestationFor(Underlay.wan) != null,
        reachable: state?.isReachable,
      );
    }

    const live = (authenticated: true, attested: true, reachable: true);
    expect({
      'at a': facts(a, b.getIdentity()),
      'at b': facts(b, a.getIdentity()),
    }, {
      'at a': live,
      'at b': live,
    });
  }, timeout: Timeout.none);

  /// A heartbeat so long that the silence sweep (two intervals) cannot run
  /// within a test: what reports a peer gone is then the channel's close.
  const noSweep = Duration(hours: 1);

  test("one side's dispose is reported by the other from the channel's close",
      () async {
    if (skipped()) return;
    final (a, aEvents, b, bEvents) =
        await connectedPair(0xe7, 0xe8, heartbeatInterval: noSweep);
    await aEvents.connected(b.getIdentity());
    await bEvents.connected(a.getIdentity());

    final gone = bEvents.nextDisconnect(a.getIdentity());
    await a.dispose();

    expect(await gone, Underlay.wan);
    expect(b.isPeerReachable(a.getIdentity()), isFalse);
  }, timeout: Timeout.none);

  test(
      'a second card replaces the connection: each side reports the other '
      'gone, and connected again once the new cards are swapped', () async {
    if (skipped()) return;
    final (a, aEvents, b, bEvents) =
        await connectedPair(0xf1, 0xf2, heartbeatInterval: noSweep);
    await aEvents.connected(b.getIdentity());
    await bEvents.connected(a.getIdentity());

    final aGone = aEvents.nextDisconnect(b.getIdentity());
    final bGone = bEvents.nextDisconnect(a.getIdentity());
    final aAgain = aEvents.nextConnect(b.getIdentity());
    final bAgain = bEvents.nextConnect(a.getIdentity());
    final cardA = await a.wan.webRtcCard(b.getIdentity());
    // a ended its connection itself; b learns it from the channel's close.
    expect(await aGone, Underlay.wan);
    expect(await bGone, Underlay.wan);

    final cardB = await b.wan.webRtcCard(a.getIdentity());
    await a.wan.punchWebRtc(b.getIdentity(), cardB);
    await b.wan.punchWebRtc(a.getIdentity(), cardA);
    expect(await aAgain, Underlay.wan);
    expect(await bAgain, Underlay.wan);

    final toB = Uint8List.fromList([9, 9]);
    final atB = bEvents.received(a.getIdentity(), toB);
    await a.send(b.getIdentity(), toB);
    expect(await atB, Underlay.wan);
  }, timeout: Timeout.none);

  test('webRtcCard for a key that is not a known peer is a StateError',
      () async {
    if (skipped()) return;
    final (a, _) = await layer(0xe9, engine: WebRtcDartEngine());
    final stranger = (await identityFromSeed(0xea)).publicKey;

    await expectLater(
        a.wan.webRtcCard(stranger), throwsA(isA<StateError>()));
  }, timeout: Timeout.none);

  test('without an engine, webRtcCard is a StateError', () async {
    if (skipped()) return;
    final (a, _) = await layer(0xeb);
    final peer = (await identityFromSeed(0xec)).publicKey;
    a.putKnownPeer(peer);

    await expectLater(a.wan.webRtcCard(peer), throwsA(isA<StateError>()));
  }, timeout: Timeout.none);

  test('the declared rendezvous servers are the ICE servers', () async {
    if (skipped()) return;
    final engine = FakeWebRtcEngine();
    final (a, _) = await layer(0xed, engine: engine);
    final peer = (await identityFromSeed(0xee)).publicKey;
    a.putKnownPeer(peer);
    final v4Server = (await identityFromSeed(0xef)).publicKey;
    final v6Server = (await identityFromSeed(0xf0)).publicKey;

    a.wan.putRendezvousServer(v4Server, '192.0.2.7:9516');
    await a.wan.webRtcCard(peer);
    expect(engine.stunUrlsAtCreate.last, ['stun:192.0.2.7:9516']);

    // Read at each card: the servers declared now.
    a.wan.removeRendezvousServer(v4Server);
    a.wan.putRendezvousServer(v6Server, '[2001:db8::7]:9516');
    await a.wan.webRtcCard(peer);
    expect(engine.stunUrlsAtCreate.last, ['stun:[2001:db8::7]:9516']);
  }, timeout: Timeout.none);
}

/// What a layer reports, each awaited as the event it is: the first
/// connection of a peer, with its underlay and application, the next
/// connection and the next disconnection of a peer, and the arrival of a
/// payload from a peer.
class _Events {
  _Events(HeadlessGrassrootsNetwork layer) {
    layer.onPeerConnected = (pk, underlay, application) {
      final done = _connected.putIfAbsent(_hex(pk), Completer.new);
      if (!done.isCompleted) done.complete((underlay, application));
      for (final next in _connects.remove(_hex(pk)) ?? const []) {
        next.complete(underlay);
      }
    };
    layer.onPeerDisconnected = (pk, underlay) {
      for (final done in _disconnects.remove(_hex(pk)) ?? const []) {
        done.complete(underlay);
      }
    };
    layer.onMessageReceived = (sender, payload, id, senderId, underlay) {
      _messages.add((_hex(sender), _hex(payload), underlay));
      for (final wait in _messageWaits.toList()) {
        if (wait.$1 == _hex(sender) && wait.$2 == _hex(payload)) {
          _messageWaits.remove(wait);
          wait.$3.complete(underlay);
        }
      }
    };
  }

  final Map<String, Completer<(Underlay, Application?)>> _connected = {};
  final Map<String, List<Completer<Underlay>>> _connects = {};
  final Map<String, List<Completer<Underlay>>> _disconnects = {};
  final List<(String, String, Underlay)> _messages = [];
  final List<(String, String, Completer<Underlay>)> _messageWaits = [];

  /// The underlay and the application [pk] was first reported connected
  /// with.
  Future<(Underlay, Application?)> connected(Uint8List pk) =>
      _connected.putIfAbsent(_hex(pk), Completer.new).future;

  /// The underlay of the first connection of [pk] reported after this call.
  Future<Underlay> nextConnect(Uint8List pk) {
    final done = Completer<Underlay>();
    _connects.putIfAbsent(_hex(pk), () => []).add(done);
    return done.future;
  }

  /// The underlay of the first disconnection of [pk] reported after this
  /// call.
  Future<Underlay> nextDisconnect(Uint8List pk) {
    final done = Completer<Underlay>();
    _disconnects.putIfAbsent(_hex(pk), () => []).add(done);
    return done.future;
  }

  /// The underlay [payload] from [sender] arrived over, once it has.
  Future<Underlay> received(Uint8List sender, Uint8List payload) {
    for (final message in _messages) {
      if (message.$1 == _hex(sender) && message.$2 == _hex(payload)) {
        return Future.value(message.$3);
      }
    }
    final done = Completer<Underlay>();
    _messageWaits.add((_hex(sender), _hex(payload), done));
    return done.future;
  }

  /// How many times [payload] from [sender] has been delivered so far.
  int count(Uint8List sender, Uint8List payload) => _messages
      .where((m) => m.$1 == _hex(sender) && m.$2 == _hex(payload))
      .length;
}

String _hex(Uint8List bytes) =>
    bytes.map((b) => b.toRadixString(16).padLeft(2, '0')).join();
