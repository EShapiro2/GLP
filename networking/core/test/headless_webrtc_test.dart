import 'dart:async';
import 'dart:typed_data';

import 'package:cryptography/cryptography.dart';
import 'package:sodium/sodium_sumo.dart';
import 'package:test/test.dart';

import 'package:grassroots_networking_core/grassroots_networking_core.dart';

import 'helpers/event_waits.dart';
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

  /// A headless layer of [identity] with no server address, given [engine],
  /// started; with [heartbeatInterval] in place of the default.
  Future<(HeadlessGrassrootsNetwork, _Events)> layerOf(
    GrassrootsIdentity identity, {
    WebRtcEngine? engine,
    Duration heartbeatInterval =
        HeadlessGrassrootsNetwork.defaultHeartbeatInterval,
    OutboundQueueStore? outboundQueueStore,
    bool Function(WebRtcSelectedPair pair)? webRtcIsLan,
  }) async {
    final network = HeadlessGrassrootsNetwork(
      identity: identity,
      sodium: sodium!,
      outboundQueueStore: outboundQueueStore ?? MemoryOutboundQueueStore(),
      webRtcEngine: engine,
      heartbeatInterval: heartbeatInterval,
      webRtcIsLan: webRtcIsLan,
    );
    addTearDown(network.dispose);
    final events = _Events(network);
    expect(await network.start(), isTrue);
    return (network, events);
  }

  /// [layerOf] the identity of [fill].
  Future<(HeadlessGrassrootsNetwork, _Events)> layer(
    int fill, {
    WebRtcEngine? engine,
    Duration heartbeatInterval =
        HeadlessGrassrootsNetwork.defaultHeartbeatInterval,
  }) async =>
      layerOf(await identityFromSeed(fill),
          engine: engine, heartbeatInterval: heartbeatInterval);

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

  test(
      "a second card whose gather fails still reports the replaced "
      "connection's close, once", () async {
    if (skipped()) return;
    final engine = _HeldEngine();
    final (a, aEvents) =
        await layer(0xf5, engine: engine, heartbeatInterval: noSweep);
    final (b, bEvents) = await layer(0xf6,
        engine: WebRtcDartEngine(), heartbeatInterval: noSweep);
    a.putKnownPeer(b.getIdentity());
    b.putKnownPeer(a.getIdentity());
    final cardA = await a.wan.webRtcCard(b.getIdentity());
    final cardB = await b.wan.webRtcCard(a.getIdentity());
    await a.wan.punchWebRtc(b.getIdentity(), cardB);
    await b.wan.punchWebRtc(a.getIdentity(), cardA);
    await aEvents.connected(b.getIdentity());
    await bEvents.connected(a.getIdentity());

    final aGone = aEvents.nextDisconnect(b.getIdentity());
    final bGone = bEvents.nextDisconnect(a.getIdentity());
    engine.failNextGather = true;
    await expectLater(
        a.wan.webRtcCard(b.getIdentity()), throwsA(isA<StateError>()));
    expect(await aGone, Underlay.wan);
    // b learns of the close from the channel's, after a reported its own.
    expect(await bGone, Underlay.wan);
    expect(aEvents.disconnectCount(b.getIdentity()), 1);
    expect(a.isPeerReachable(b.getIdentity()), isFalse);
  }, timeout: Timeout.none);

  test(
      'after removeKnownPeer, punchWebRtc with the peer\'s card is a '
      'StateError, and the peer is not reported connected', () async {
    if (skipped()) return;
    final (a, aEvents) = await layer(0xf7, engine: WebRtcDartEngine());
    final (b, _) = await layer(0xf8, engine: WebRtcDartEngine());
    a.putKnownPeer(b.getIdentity());
    b.putKnownPeer(a.getIdentity());
    await a.wan.webRtcCard(b.getIdentity());
    final cardB = await b.wan.webRtcCard(a.getIdentity());

    a.removeKnownPeer(b.getIdentity());
    await expectLater(a.wan.punchWebRtc(b.getIdentity(), cardB),
        throwsA(isA<StateError>()));
    expect(a.isPeerReachable(b.getIdentity()), isFalse);
    expect(aEvents.everConnected(b.getIdentity()), isFalse);
  }, timeout: Timeout.none);

  test(
      'a connection answered but not yet open is ended when its peer is '
      'removed, and the peer is never reported connected', () async {
    if (skipped()) return;
    // The held side is the one with the smaller key: once its path opened it
    // would start the handshake, which the removed peer would answer.
    final keys = {
      for (final fill in [0xf9, 0xfa])
        fill: _hex((await identityFromSeed(fill)).publicKey),
    };
    final (smallFill, largeFill) = keys[0xf9]!.compareTo(keys[0xfa]!) < 0
        ? (0xf9, 0xfa)
        : (0xfa, 0xf9);
    final engine = _HeldEngine()..holdChannels = true;
    final (small, smallEvents) = await layer(smallFill, engine: engine);
    final (large, _) = await layer(largeFill, engine: WebRtcDartEngine());
    small.putKnownPeer(large.getIdentity());
    large.putKnownPeer(small.getIdentity());
    final cardSmall = await small.wan.webRtcCard(large.getIdentity());
    final cardLarge = await large.wan.webRtcCard(small.getIdentity());
    await small.wan.punchWebRtc(large.getIdentity(), cardLarge);
    await large.wan.punchWebRtc(small.getIdentity(), cardSmall);
    // Answered; its path cannot open while the peer's channel is held.
    final peer = engine.peers.single;

    small.removeKnownPeer(large.getIdentity());
    peer.release();
    await peer.closed.future;
    expect(small.isPeerReachable(large.getIdentity()), isFalse);
    expect(smallEvents.everConnected(large.getIdentity()), isFalse);
  }, timeout: Timeout.none);

  // A session on a LAN WebRTC path is keyed `lan/` by the carrier (GNA,
  // Section "Browsers": the selected pair joining the two sides' own
  // addresses on one local network), and a message on it is settled: the
  // recipient's acknowledgment goes back on the path the message came on,
  // so the sender takes the message off its queue.  Two layers whose
  // engines report a host pair at `.local` names, as two browsers on one
  // network do, under the browser profile's rule.
  test(
      'on a LAN WebRTC path, a message is acknowledged on that path and '
      'settled: the sender takes it off its queue', () async {
    if (skipped()) return;
    bool lanRule(WebRtcSelectedPair pair) =>
        isLanWebRtcPair(pair, isLocal: isLocalNetworkAddress);
    final aQueue = _WatchedQueueStore();
    final (a, aEvents) = await layerOf(await identityFromSeed(0xf1),
        engine: _LanPairEngine(),
        outboundQueueStore: aQueue,
        webRtcIsLan: lanRule);
    final (b, bEvents) = await layerOf(await identityFromSeed(0xf2),
        engine: _LanPairEngine(), webRtcIsLan: lanRule);
    a.putKnownPeer(b.getIdentity());
    b.putKnownPeer(a.getIdentity());
    final cardA = await a.wan.webRtcCard(b.getIdentity());
    final cardB = await b.wan.webRtcCard(a.getIdentity());
    await a.wan.punchWebRtc(b.getIdentity(), cardB);
    await b.wan.punchWebRtc(a.getIdentity(), cardA);
    expect((await aEvents.connected(b.getIdentity())).$1, Underlay.lan);
    expect((await bEvents.connected(a.getIdentity())).$1, Underlay.lan);

    final payload = Uint8List.fromList([9, 9, 9]);
    final atB = bEvents.received(a.getIdentity(), payload);
    final id = await a.send(b.getIdentity(), payload);
    expect(id, isNotNull);
    final settled = aQueue.settled(id!);
    expect(await atB, Underlay.lan);
    await settled;
    expect(bEvents.count(a.getIdentity(), payload), 1);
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

  test(
      'a handshake of a known key other than the card\'s, on the card\'s '
      'WebRTC path, is refused and the path closed: no session and no '
      'connection for that key', () async {
    if (skipped()) return;
    // l holds the largest key, so it waits for the handshake on its path,
    // and m, whose key is smaller, starts it.
    final ids = [
      for (final fill in [0xd1, 0xd2, 0xd3]) await identityFromSeed(fill),
    ]..sort((x, y) => _hex(x.publicKey).compareTo(_hex(y.publicKey)));
    final [kId, mId, lId] = ids;
    final k = kId.publicKey;
    final lEngine = FakeWebRtcEngine();
    final mEngine = FakeWebRtcEngine()..link(lEngine);
    final (l, lEvents) = await layerOf(lId, engine: lEngine);
    final (m, _) = await layerOf(mId, engine: mEngine);
    l.putKnownPeer(k);
    l.putKnownPeer(m.getIdentity());
    m.putKnownPeer(l.getIdentity());

    // l's card is made toward k, and completed with m's card: l's path to k
    // carries m.
    final lCard = await l.wan.webRtcCard(k);
    final mCard = await m.wan.webRtcCard(l.getIdentity());
    final refused = lEngine.peers.single.whenClosed.then((_) => 'refused');
    final mSession = stateWhere(
            l.store,
            (s) =>
                s.peers.getPeerByPubkey(m.getIdentity())?.wanAuthenticated ??
                false)
        .then((_) => "m's session on k's path");
    await l.wan.punchWebRtc(k, mCard);
    await m.wan.punchWebRtc(l.getIdentity(), lCard);

    expect(await Future.any([refused, mSession]), 'refused');
    expect(lEvents.everConnected(m.getIdentity()), isFalse);
    expect(l.isPeerReachable(m.getIdentity()), isFalse);
    expect(
        l.store.state.peers.getPeerByPubkey(m.getIdentity())?.wanAuthenticated,
        isNot(true));
    // k is known still, and was never reported connected.
    expect(l.store.state.knownPeers.known.containsKey(_hex(k)), isTrue);
    expect(lEvents.everConnected(k), isFalse);
    expect(l.isPeerReachable(k), isFalse);
  }, timeout: Timeout.none);

  test(
      'a peer removed while its card is made: webRtcCard is a StateError, '
      'and the connection made for it is closed', () async {
    if (skipped()) return;
    final engine = FakeWebRtcEngine();
    final (a, _) = await layer(0xd4, engine: engine);
    final peer = (await identityFromSeed(0xd5)).publicKey;
    a.putKnownPeer(peer);
    final entered = Completer<void>();
    final gate = Completer<void>();
    engine.createGate = () {
      entered.complete();
      return gate.future;
    };

    final card = a.wan.webRtcCard(peer);
    await entered.future;
    a.removeKnownPeer(peer);
    gate.complete();

    await expectLater(card, throwsA(isA<StateError>()));
    await engine.peers.single.whenClosed;
    expect(engine.peers.single.isClosed, isTrue);
    await expectLater(
        a.wan.punchWebRtc(peer, 'not used'), throwsA(isA<StateError>()));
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

    // A server declared at several addresses is one ICE server at each.
    a.wan.putRendezvousServer(v6Server, '[2001:db8::7]:9516,192.0.2.7:9516');
    await a.wan.webRtcCard(peer);
    expect(engine.stunUrlsAtCreate.last,
        ['stun:[2001:db8::7]:9516', 'stun:192.0.2.7:9516']);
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
      _disconnectCounts.update(_hex(pk), (n) => n + 1, ifAbsent: () => 1);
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
  final Map<String, int> _disconnectCounts = {};
  final List<(String, String, Underlay)> _messages = [];
  final List<(String, String, Completer<Underlay>)> _messageWaits = [];

  /// The underlay and the application [pk] was first reported connected
  /// with.
  Future<(Underlay, Application?)> connected(Uint8List pk) =>
      _connected.putIfAbsent(_hex(pk), Completer.new).future;

  /// Whether [pk] has been reported connected.
  bool everConnected(Uint8List pk) =>
      _connected[_hex(pk)]?.isCompleted ?? false;

  /// How many disconnections of [pk] have been reported.
  int disconnectCount(Uint8List pk) => _disconnectCounts[_hex(pk)] ?? 0;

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

/// A webrtc_dart engine whose peers can hold back the channels the other
/// side opens, so that a connection is answered and not yet open until the
/// test releases them, and whose next gather can be made to fail.
class _HeldEngine implements WebRtcEngine {
  final WebRtcDartEngine _inner = WebRtcDartEngine();

  /// Every peer made, in order.
  final List<_HeldPeer> peers = [];

  /// Whether the peers made from now on hold the channels the other side
  /// opens until [_HeldPeer.release].
  bool holdChannels = false;

  /// Whether the next peer made fails its gather.
  bool failNextGather = false;

  @override
  Future<WebRtcPeer> createPeer({required List<String> stunUrls}) async {
    final peer = _HeldPeer(await _inner.createPeer(stunUrls: stunUrls),
        holding: holdChannels, failGather: failNextGather);
    failNextGather = false;
    peers.add(peer);
    return peer;
  }
}

class _HeldPeer implements WebRtcPeer {
  _HeldPeer(this._inner, {required bool holding, required this.failGather})
      : _holding = holding {
    _inner.incomingChannels.listen((channel) {
      if (_holding) {
        _held.add(channel);
      } else {
        _incoming.add(channel);
      }
    });
  }

  final WebRtcPeer _inner;
  final bool failGather;
  bool _holding;
  final List<WebRtcChannel> _held = [];
  final StreamController<WebRtcChannel> _incoming = StreamController();

  /// Completes when the carrier closes this peer.
  final Completer<void> closed = Completer();

  /// Hands over the channels held so far, and every later one as it comes.
  void release() {
    _holding = false;
    for (final channel in _held) {
      _incoming.add(channel);
    }
    _held.clear();
  }

  @override
  WebRtcChannel openChannel(String label) => _inner.openChannel(label);

  @override
  Stream<WebRtcChannel> get incomingChannels => _incoming.stream;

  @override
  Future<String> createOfferAndGather({required Duration limit}) async {
    if (failGather) throw StateError('the gather failed');
    return _inner.createOfferAndGather(limit: limit);
  }

  @override
  Future<void> applyAnswer(String sdp) => _inner.applyAnswer(sdp);

  @override
  Future<WebRtcSelectedPair?> selectedPair() => _inner.selectedPair();

  @override
  Stream<WebRtcPeerState> get states => _inner.states;

  @override
  Future<void> close() {
    if (!closed.isCompleted) closed.complete();
    return _inner.close();
  }
}


/// A memory queue store that reports when a message it held is taken off
/// it: [settled] completes at the first save without the message after one
/// with it.
class _WatchedQueueStore extends MemoryOutboundQueueStore {
  final Set<String> _held = {};
  final Map<String, Completer<void>> _settled = {};

  /// Completes once [messageId], having been queued, is taken off the queue.
  Future<void> settled(String messageId) =>
      _settled.putIfAbsent(messageId, Completer.new).future;

  @override
  Future<void> save(String ownerHex, List<OutboundQueueEntry> entries) async {
    await super.save(ownerHex, entries);
    final now = {for (final e in entries) e.messageId};
    for (final id in _held.difference(now)) {
      final done = _settled.putIfAbsent(id, Completer.new);
      if (!done.isCompleted) done.complete();
    }
    _held
      ..clear()
      ..addAll(now);
  }
}

/// A webrtc_dart engine whose peers report the selected pair a browser's
/// engine does for two browsers on one network: host candidates on both
/// sides, the other's address hidden behind a `.local` name.
class _LanPairEngine implements WebRtcEngine {
  final WebRtcDartEngine _inner = WebRtcDartEngine();

  @override
  Future<WebRtcPeer> createPeer({required List<String> stunUrls}) async =>
      _LanPairPeer(await _inner.createPeer(stunUrls: stunUrls));
}

class _LanPairPeer implements WebRtcPeer {
  _LanPairPeer(this._inner);
  final WebRtcPeer _inner;

  @override
  WebRtcChannel openChannel(String label) => _inner.openChannel(label);

  @override
  Stream<WebRtcChannel> get incomingChannels => _inner.incomingChannels;

  @override
  Future<String> createOfferAndGather({required Duration limit}) =>
      _inner.createOfferAndGather(limit: limit);

  @override
  Future<void> applyAnswer(String sdp) => _inner.applyAnswer(sdp);

  @override
  Future<WebRtcSelectedPair?> selectedPair() async => const WebRtcSelectedPair(
      localType: 'host', remoteType: 'host', remoteAddress: 'peer.local');

  @override
  Stream<WebRtcPeerState> get states => _inner.states;

  @override
  Future<void> close() => _inner.close();
}
