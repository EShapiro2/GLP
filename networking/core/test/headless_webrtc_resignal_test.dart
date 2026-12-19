import 'dart:async';
import 'dart:convert';
import 'dart:io';
import 'dart:typed_data';

import 'package:cryptography/cryptography.dart';
import 'package:sodium/sodium_sumo.dart';
import 'package:test/test.dart';

import 'package:grassroots_networking_core/grassroots_networking_core.dart';
import 'package:grassroots_networking_core/src/signaling/signaling_codec.dart';

import 'support/fake_webrtc_engine.dart';

/// The layer re-signals a browser's lost WebRTC path itself, through the
/// rendezvous server's layer, with no GLP program, and only where one of the
/// two is a browser (GNA Section 4.2, "Re-signalling a browser's path";
/// Implementation Notes, "The re-signal"; decision 51, Dan, 2026-12-18: "I am
/// claiming this should be unique to browsers, as the connection with others
/// happens at that level. Non browser wards would be a different story").
///
/// Three kinds of layer in this process: a rendezvous server, its layer
/// marked so and listening for browsers on a WebSocket beside its UDP port; a
/// browser, a headless layer whose WAN rides a WebSocket to the server, the
/// browser profile's carrier; and a phone, a headless layer over UDP.  Each
/// endpoint runs a [FakeWebRtcEngine], linked to its peer's, so that a
/// connection opens once each side has completed it from the other's card.
/// A first connection is made as GLP makes it, by `webRtcCard` and
/// `punchWebRtc`; after it is lost, no test calls either again.
///
/// Every wait is on the event it tests, a layer's report or a heartbeat
/// tick, with no clock (networking/CLAUDE.md, rule 4).  Needs a native
/// libsodium, as `headless_api_test.dart` does; self-skips when absent.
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

  /// A heartbeat short enough that a test sees several ticks, long enough
  /// that a session over loopback is not torn down by silence.
  const tick = Duration(milliseconds: 300);

  Future<GrassrootsIdentity> identityFromSeed(int fill) async =>
      GrassrootsIdentity.create(
        keyPair: await Ed25519()
            .newKeyPairFromSeed(Uint8List.fromList(List.filled(32, fill))),
      );

  /// The identities of [fillA] and [fillB], the one with the smaller key
  /// first.
  Future<(GrassrootsIdentity, GrassrootsIdentity)> ordered(
      int fillA, int fillB) async {
    final a = await identityFromSeed(fillA);
    final b = await identityFromSeed(fillB);
    return _hex(a.publicKey).compareTo(_hex(b.publicKey)) < 0 ? (a, b) : (b, a);
  }

  Future<int> freeUdpPort() async {
    final socket =
        await RawDatagramSocket.bind(InternetAddress.loopbackIPv4, 0);
    final port = socket.port;
    socket.close();
    return port;
  }

  /// A rendezvous server listening for WebSockets beside its UDP port,
  /// started.
  Future<(HeadlessGrassrootsNetwork, _Events)> rendezvousServer(
      int fill) async {
    final port = await freeUdpPort();
    final server = HeadlessGrassrootsNetwork(
      identity: await identityFromSeed(fill),
      serverAddress:
          ServerAddress(listenPort: port, publicAddress: '127.0.0.1:$port'),
      rendezvousServer: true,
      webSocketPort: 0,
      sodium: sodium!,
      outboundQueueStore: MemoryOutboundQueueStore(),
      heartbeatInterval: tick,
    );
    addTearDown(server.dispose);
    final events = _Events(server);
    expect(await server.start(), isTrue);
    return (server, events);
  }

  /// A browser of [identity]: its WAN over a WebSocket to [server], declared,
  /// its WebRTC on [engine], its known peers in [knownPeers].
  Future<(HeadlessGrassrootsNetwork, _Events)> browser(
    GrassrootsIdentity identity,
    HeadlessGrassrootsNetwork server,
    FakeWebRtcEngine engine, {
    HeadlessKnownPeersStore? knownPeers,
  }) async {
    final layer = HeadlessGrassrootsNetwork(
      identity: identity,
      wanCarrier: WanCarrier.websocket,
      rendezvousUrl: (_) =>
          Uri.parse('ws://127.0.0.1:${server.webSocketBoundPort}/rv'),
      sodium: sodium!,
      outboundQueueStore: MemoryOutboundQueueStore(),
      knownPeersStore: knownPeers,
      webRtcEngine: engine,
      heartbeatInterval: tick,
    );
    addTearDown(layer.dispose);
    final events = _Events(layer);
    expect(await layer.start(), isTrue);
    layer.wan.putRendezvousServer(
        server.getIdentity(), '127.0.0.1:${server.boundPort}');
    return (layer, events);
  }

  /// A phone of [identity]: its WAN over UDP, [server] declared, its WebRTC
  /// on [engine].
  Future<(HeadlessGrassrootsNetwork, _Events)> phone(
    GrassrootsIdentity identity,
    HeadlessGrassrootsNetwork server,
    FakeWebRtcEngine engine,
  ) async {
    final layer = HeadlessGrassrootsNetwork(
      identity: identity,
      sodium: sodium!,
      outboundQueueStore: MemoryOutboundQueueStore(),
      webRtcEngine: engine,
      heartbeatInterval: tick,
    );
    addTearDown(layer.dispose);
    final events = _Events(layer);
    expect(await layer.start(), isTrue);
    layer.wan.putRendezvousServer(
        server.getIdentity(), '127.0.0.1:${server.boundPort}');
    return (layer, events);
  }

  /// Connects [a] and [b], each a known peer of the other, by swapped cards,
  /// as GLP does; completes once each reports the other connected.
  Future<void> connectByCards(HeadlessGrassrootsNetwork a, _Events aEvents,
      HeadlessGrassrootsNetwork b, _Events bEvents) async {
    a.putKnownPeer(b.getIdentity());
    b.putKnownPeer(a.getIdentity());
    final aConnects = aEvents.nextConnect(b.getIdentity());
    final bConnects = bEvents.nextConnect(a.getIdentity());
    final cardA = await a.wan.webRtcCard(b.getIdentity());
    final cardB = await b.wan.webRtcCard(a.getIdentity());
    await a.wan.punchWebRtc(b.getIdentity(), cardB);
    await b.wan.punchWebRtc(a.getIdentity(), cardA);
    await aConnects;
    await bConnects;
  }

  /// Completes once [events]' layer reports [server] connected.
  Future<void> onServer(_Events events, HeadlessGrassrootsNetwork server) =>
      events.connected(server.getIdentity());

  test(
      "a phone's restart: the browser rings it through the server, the two "
      'swap fresh cards and the session reopens, with no GLP call', () async {
    if (skipped()) return;
    final (server, _) = await rendezvousServer(0x61);
    // The browser holds the larger key: it rings all the same.
    final (phoneId, browserId) = await ordered(0x62, 0x63);
    final browserEngine = FakeWebRtcEngine();
    final phoneEngine = FakeWebRtcEngine()..link(browserEngine);
    final (w, wEvents) = await browser(browserId, server, browserEngine);
    final (p, pEvents) = await phone(phoneId, server, phoneEngine);
    await onServer(wEvents, server);
    await onServer(pEvents, server);
    await connectByCards(w, wEvents, p, pEvents);

    // The phone stops, as an app is closed: the browser's connection to it
    // ends.
    final lost = wEvents.nextDisconnect(p.getIdentity());
    await p.dispose();
    await lost;

    // The phone starts again under the same key; GLP declares its peers
    // again, and calls nothing more.
    final restartedEngine = FakeWebRtcEngine()..link(browserEngine);
    final (p2, p2Events) = await phone(phoneId, server, restartedEngine);
    p2.putKnownPeer(w.getIdentity());
    final wSees = wEvents.nextConnect(p2.getIdentity());
    final pSees = p2Events.nextConnect(w.getIdentity());

    expect(await wSees, Underlay.wan);
    expect(await pSees, Underlay.wan);
    expect(wEvents.resignal, contains('ring-sent ${_hex(p2.getIdentity())}'));
    expect(p2Events.resignal,
        contains('ring-answered ${_hex(w.getIdentity())}'));
    expect(p2Events.resignal.where((e) => e.startsWith('ring-sent')), isEmpty,
        reason: 'a phone never rings');

    // A message crosses the reopened session.
    final payload = Uint8List.fromList([7, 7, 7]);
    final arrived = p2Events.received(w.getIdentity(), payload);
    expect(await w.send(p2.getIdentity(), payload), isNotNull);
    await arrived;
  }, timeout: Timeout.none);

  test(
      "a browser's reload: it remembers the WebRTC peer in its store and "
      'rings it, and the session reopens', () async {
    if (skipped()) return;
    final (server, _) = await rendezvousServer(0x64);
    final (browserId, phoneId) = await ordered(0x65, 0x66);
    final store = MemoryKnownPeersStore();
    final browserEngine = FakeWebRtcEngine();
    final phoneEngine = FakeWebRtcEngine()..link(browserEngine);
    final (w, wEvents) =
        await browser(browserId, server, browserEngine, knownPeers: store);
    final (p, pEvents) = await phone(phoneId, server, phoneEngine);
    await onServer(wEvents, server);
    await onServer(pEvents, server);
    await connectByCards(w, wEvents, p, pEvents);
    expect(store.load()[_hex(p.getIdentity())],
        const KnownPeerRecord(address: null, webRtc: true));

    final lost = pEvents.nextDisconnect(w.getIdentity());
    await w.dispose();
    await lost;

    // The page reloads: the same key, the same store, and no declaration
    // from GLP.
    final reloadedEngine = FakeWebRtcEngine()..link(phoneEngine);
    final pSees = pEvents.nextConnect(w.getIdentity());
    final (w2, w2Events) =
        await browser(browserId, server, reloadedEngine, knownPeers: store);
    expect(await w2Events.connected(p.getIdentity()), (Underlay.wan, null));
    expect(await pSees, Underlay.wan);
    expect(w2.isPeerReachable(p.getIdentity()), isTrue);
  }, timeout: Timeout.none);

  test(
      'two phones whose WebRTC session was lost get no re-signal: neither '
      'rings, and the server passes nothing', () async {
    if (skipped()) return;
    final (server, serverEvents) = await rendezvousServer(0x67);
    final (aId, bId) = await ordered(0x68, 0x69);
    final aEngine = FakeWebRtcEngine();
    final bEngine = FakeWebRtcEngine()..link(aEngine);
    final (a, aEvents) = await phone(aId, server, aEngine);
    final (b, bEvents) = await phone(bId, server, bEngine);
    await onServer(aEvents, server);
    await onServer(bEvents, server);
    await connectByCards(a, aEvents, b, bEvents);

    final lost = aEvents.nextDisconnect(b.getIdentity());
    await b.dispose();
    await lost;
    final restartedEngine = FakeWebRtcEngine()..link(aEngine);
    final (b2, b2Events) = await phone(bId, server, restartedEngine);
    b2.putKnownPeer(a.getIdentity());
    await onServer(b2Events, server);

    // Three ticks of each phone, both on the server, with no connection
    // between them: a browser would have rung at each.
    await aEvents.ticks(3);
    await b2Events.ticks(3);

    expect(aEvents.resignal, isEmpty);
    expect(b2Events.resignal, isEmpty);
    expect(serverEvents.resignal, isEmpty);
    expect(a.isPeerReachable(b2.getIdentity()), isFalse);
    expect(restartedEngine.peers, isEmpty, reason: 'no card was made');
  }, timeout: Timeout.none);

  test(
      'the server refuses a ring from a client that is not a browser, and '
      'passes it to nobody', () async {
    if (skipped()) return;
    final (server, serverEvents) = await rendezvousServer(0x6a);
    final (aId, bId) = await ordered(0x6b, 0x6c);
    final bEngine = FakeWebRtcEngine();
    final (a, aEvents) = await phone(aId, server, FakeWebRtcEngine());
    final (b, bEvents) = await phone(bId, server, bEngine);
    await onServer(aEvents, server);
    await onServer(bEvents, server);
    a.putKnownPeer(b.getIdentity());
    b.putKnownPeer(a.getIdentity());

    final refused = aEvents.nextResignal('refused ${_hex(b.getIdentity())}');
    expect(
        await a.debugSendSignaling(
            server.getIdentity(),
            const SignalingCodec()
                .encode(WebRtcRingMessage(b.getIdentity()))),
        isTrue);
    await refused;

    expect(serverEvents.resignal,
        ['refused ${_hex(a.getIdentity())}'],
        reason: 'the server answered the ringer and passed nothing on');
    expect(bEvents.resignal, isEmpty);
    expect(bEngine.peers, isEmpty, reason: 'no card was made');
  }, timeout: Timeout.none);

  test(
      'the server refuses a card between two clients neither of which is a '
      'browser', () async {
    if (skipped()) return;
    final (server, serverEvents) = await rendezvousServer(0x6d);
    final (aId, bId) = await ordered(0x6e, 0x6f);
    final (a, aEvents) = await phone(aId, server, FakeWebRtcEngine());
    final (b, bEvents) = await phone(bId, server, FakeWebRtcEngine());
    await onServer(aEvents, server);
    await onServer(bEvents, server);

    final refused = aEvents.nextResignal('refused ${_hex(b.getIdentity())}');
    final card = WebRtcCardMessage.cut(b.getIdentity(), 'x' * 10).single;
    expect(
        await a.debugSendSignaling(
            server.getIdentity(), const SignalingCodec().encode(card)),
        isTrue);
    await refused;
    expect(serverEvents.resignal, ['refused ${_hex(a.getIdentity())}']);
    expect(bEvents.resignal, isEmpty);
  }, timeout: Timeout.none);

  test(
      'a ring toward a peer the server has no session with is answered '
      'absent, and rung again at the very next tick: no backoff', () async {
    if (skipped()) return;
    final (server, _) = await rendezvousServer(0x70);
    final (browserId, phoneId) = await ordered(0x71, 0x72);
    final browserEngine = FakeWebRtcEngine();
    final (w, wEvents) = await browser(browserId, server, browserEngine);
    final (p, pEvents) =
        await phone(phoneId, server, FakeWebRtcEngine()..link(browserEngine));
    await onServer(wEvents, server);
    await onServer(pEvents, server);
    await connectByCards(w, wEvents, p, pEvents);

    final lost = wEvents.nextDisconnect(p.getIdentity());
    await p.dispose();
    await lost;

    final peer = _hex(p.getIdentity());
    await wEvents.nextResignal('absent $peer');
    // From the first absent on, every tick rings once more.
    final from = wEvents.log.length;
    await wEvents.ticks(3);
    final after = wEvents.log.sublist(from);
    final ticks = [
      for (var i = 0; i < after.length; i++)
        if (after[i] == 'tick') i
    ];
    for (var k = 1; k < ticks.length; k++) {
      expect(after.sublist(ticks[k - 1], ticks[k]),
          contains('ring-sent $peer'),
          reason: 'tick $k rang: $after');
    }
  }, timeout: Timeout.none);

  test(
      'between two browsers the smaller key rings: the larger is refused, '
      'and the session reopens', () async {
    if (skipped()) return;
    final (server, serverEvents) = await rendezvousServer(0x73);
    final (smallId, largeId) = await ordered(0x74, 0x75);
    final smallEngine = FakeWebRtcEngine();
    final largeEngine = FakeWebRtcEngine()..link(smallEngine);
    final largeStore = MemoryKnownPeersStore();
    final (s, sEvents) = await browser(smallId, server, smallEngine);
    final (l, lEvents) =
        await browser(largeId, server, largeEngine, knownPeers: largeStore);
    await onServer(sEvents, server);
    await onServer(lEvents, server);
    await connectByCards(s, sEvents, l, lEvents);

    final lost = sEvents.nextDisconnect(l.getIdentity());
    await l.dispose();
    await lost;

    final reloadedEngine = FakeWebRtcEngine()..link(smallEngine);
    final sSees = sEvents.nextConnect(l.getIdentity());
    final (l2, l2Events) =
        await browser(largeId, server, reloadedEngine, knownPeers: largeStore);
    expect(await l2Events.connected(s.getIdentity()), (Underlay.wan, null));
    await sSees;
    expect(sEvents.resignal, contains('ring-sent ${_hex(l2.getIdentity())}'));
    expect(l2Events.resignal,
        contains('ring-answered ${_hex(s.getIdentity())}'));

    // The larger rings too, at a tick of its own before the smaller's ring
    // reaches it, or not at all where the smaller's comes first; whichever
    // it was, the server passed no ring of the larger's on.  A ring of the
    // larger's sent now, both on the server, is refused all the same.
    final refused = l2Events.nextResignal('refused ${_hex(s.getIdentity())}');
    expect(
        await l2.debugSendSignaling(server.getIdentity(),
            const SignalingCodec().encode(WebRtcRingMessage(s.getIdentity()))),
        isTrue);
    await refused;
    expect(serverEvents.resignal,
        isNot(contains('ring-relayed ${_hex(s.getIdentity())}')),
        reason: 'no ring of the larger reached the smaller');
    expect(sEvents.resignal.where((e) => e.startsWith('ring-answered')),
        isEmpty);
  }, timeout: Timeout.none);

  group('the known-peer store (Implementation Notes, "The re-signal")', () {
    test('keeps the address and the mark per key, and a file round-trips',
        () async {
      final dir = await Directory.systemTemp.createTemp('known-peers');
      addTearDown(() => dir.delete(recursive: true));
      final path = '${dir.path}/peers.json';
      final records = {
        'aa' * 32: const KnownPeerRecord(
            address: '203.0.113.9:9600', webRtc: false),
        'bb' * 32: const KnownPeerRecord(address: null, webRtc: true),
      };
      FileKnownPeersStore(path).save(records);
      expect(FileKnownPeersStore(path).load(), records);
      expect(jsonDecode(File(path).readAsStringSync()), {
        'aa' * 32: {'address': '203.0.113.9:9600', 'webrtc': false},
        'bb' * 32: {'address': null, 'webrtc': true},
      });
    });

    test('refuses the earlier form, a key to its address, loudly', () async {
      final dir = await Directory.systemTemp.createTemp('known-peers');
      addTearDown(() => dir.delete(recursive: true));
      final path = '${dir.path}/peers.json';
      File(path).writeAsStringSync(jsonEncode({'aa' * 32: '203.0.113.9:9600'}));
      expect(() => FileKnownPeersStore(path).load(), throwsFormatException);
    });

    test('a layer whose store holds the earlier form does not start', () async {
      if (skipped()) return;
      final dir = await Directory.systemTemp.createTemp('known-peers');
      addTearDown(() => dir.delete(recursive: true));
      final path = '${dir.path}/peers.json';
      File(path).writeAsStringSync(jsonEncode({'aa' * 32: null}));
      final identity = await GrassrootsIdentity.generate();
      expect(
        () => HeadlessGrassrootsNetwork(
          identity: identity,
          sodium: sodium!,
          outboundQueueStore: MemoryOutboundQueueStore(),
          knownPeersStore: FileKnownPeersStore(path),
        ),
        throwsFormatException,
      );
    });

    test(
        'a peer is marked once a session with it authenticates over WebRTC, '
        'and its record goes with removeKnownPeer', () async {
      if (skipped()) return;
      final (server, _) = await rendezvousServer(0x76);
      final (browserId, phoneId) = await ordered(0x77, 0x78);
      final store = _WatchedStore();
      final browserEngine = FakeWebRtcEngine();
      final (w, wEvents) =
          await browser(browserId, server, browserEngine, knownPeers: store);
      final (p, pEvents) =
          await phone(phoneId, server, FakeWebRtcEngine()..link(browserEngine));
      await onServer(wEvents, server);
      await onServer(pEvents, server);
      final stranger = _hex((await identityFromSeed(0x79)).publicKey);
      final strangerSaved = store.savedWhere((known) => known[stranger] != null);
      w.putKnownPeer(_bytes(stranger));
      expect((await strangerSaved)[stranger],
          const KnownPeerRecord(address: null, webRtc: false));

      await connectByCards(w, wEvents, p, pEvents);
      expect(store.load()[_hex(p.getIdentity())],
          const KnownPeerRecord(address: null, webRtc: true));
      expect(store.load()[_hex(server.getIdentity())]?.webRtc, isNot(true),
          reason: 'the server is reached over the WebSocket, not WebRTC');

      final removed = store.savedWhere(
          (known) => !known.containsKey(_hex(p.getIdentity())));
      w.removeKnownPeer(p.getIdentity());
      expect((await removed)[stranger],
          const KnownPeerRecord(address: null, webRtc: false),
          reason: 'only the removed key went');
    }, timeout: Timeout.none);
  });

  // The final review, M1 (2026-12-19): a browser's WebRTC data channel is
  // unreliable (`ordered: false, maxRetransmits: 0`,
  // browser_webrtc_engine.dart), and "over a lossy carrier each handshake
  // message is retransmitted on a timer until the next one arrives" (GNA
  // §2.6).  A browser, whose WAN is a WebSocket and which runs no UDP, holds
  // the smaller key and so starts the Noise IK handshake over the WebRTC
  // path; its first message 1 there is lost.  It sends the same message 1
  // again, and the session opens.  Before the fix it sent none: the layer
  // retransmitted message 1 only where it ran UDP, and the session opened, if
  // at all, from a new handshake after the handshake's timeout.
  test(
      "a browser's lost Noise message 1 over its WebRTC path is sent again, "
      'and the session opens', () async {
    if (skipped()) return;
    final (server, _) = await rendezvousServer(0x71);
    final (browserId, phoneId) = await ordered(0x72, 0x73);
    final browserEngine = FakeWebRtcEngine();
    final phoneEngine = FakeWebRtcEngine()..link(browserEngine);
    final (w, wEvents) = await browser(browserId, server, browserEngine);
    final (p, pEvents) = await phone(phoneId, server, phoneEngine);
    await onServer(wEvents, server);
    await onServer(pEvents, server);

    // The browser's first Noise handshake packet on its WebRTC channel is
    // lost, and nothing else.
    var lostOne = false;
    browserEngine.lose = (data) {
      if (lostOne || data.isEmpty) return false;
      if (data[0] != PacketType.noiseHandshake.value) return false;
      lostOne = true;
      return true;
    };
    await connectByCards(w, wEvents, p, pEvents);

    final lost = browserEngine.lost.single;
    final channel = browserEngine.peers.single.ownChannels.single;
    final again = channel.sent.where((d) => _hex(d) == _hex(lost)).length;
    expect(again, greaterThan(1),
        reason: 'the lost message 1 is sent again as it was');
  }, timeout: Timeout.none);
}

/// A layer's reports: its connections, its re-signal events
/// (`debugOnResignal`) and its heartbeat ticks (`debugOnHeartbeat`), in one
/// log in the order they came.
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
      final key = '${_hex(sender)} ${_hex(payload)}';
      _messages.add(key);
      _messageWaits.remove(key)?.complete();
    };
    layer.debugOnResignal = (event, key) {
      final line = '$event ${_hex(key)}';
      resignal.add(line);
      log.add(line);
      for (final done in _resignalWaits.remove(line) ?? const []) {
        done.complete();
      }
    };
    layer.debugOnHeartbeat = () {
      log.add('tick');
      final waits = List.of(_tickWaits);
      _tickWaits.clear();
      for (final wait in waits) {
        if (wait.$1 <= 1) {
          wait.$2.complete();
        } else {
          _tickWaits.add((wait.$1 - 1, wait.$2));
        }
      }
    };
  }

  /// The re-signal events, each `<event> <key hex>`, in order.
  final List<String> resignal = [];

  /// The re-signal events and the ticks (`tick`), in order.
  final List<String> log = [];

  final Map<String, Completer<(Underlay, Application?)>> _connected = {};
  final Map<String, List<Completer<Underlay>>> _connects = {};
  final Map<String, List<Completer<Underlay>>> _disconnects = {};
  final Set<String> _messages = {};
  final Map<String, Completer<void>> _messageWaits = {};
  final Map<String, List<Completer<void>>> _resignalWaits = {};
  final List<(int, Completer<void>)> _tickWaits = [];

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

  /// Completes once [payload] from [sender] has arrived.
  Future<void> received(Uint8List sender, Uint8List payload) {
    final key = '${_hex(sender)} ${_hex(payload)}';
    if (_messages.contains(key)) return Future.value();
    return _messageWaits.putIfAbsent(key, Completer.new).future;
  }

  /// Completes at the first re-signal event [line] reported after this call.
  Future<void> nextResignal(String line) {
    final done = Completer<void>();
    _resignalWaits.putIfAbsent(line, () => []).add(done);
    return done.future;
  }

  /// Completes once [n] more heartbeat ticks have run.
  Future<void> ticks(int n) {
    final done = Completer<void>();
    _tickWaits.add((n, done));
    return done.future;
  }
}

/// A store in memory that reports each save, so that a test waits on the
/// save it tests: the layer saves the known set when its state changes,
/// after the call that changed it returns.
class _WatchedStore extends MemoryKnownPeersStore {
  final List<(bool Function(Map<String, KnownPeerRecord>),
      Completer<Map<String, KnownPeerRecord>>)> _waits = [];

  /// Completes with the first set saved after this call that [test] holds
  /// of.
  Future<Map<String, KnownPeerRecord>> savedWhere(
      bool Function(Map<String, KnownPeerRecord>) test) {
    final done = Completer<Map<String, KnownPeerRecord>>();
    _waits.add((test, done));
    return done.future;
  }

  @override
  void save(Map<String, KnownPeerRecord> known) {
    super.save(known);
    for (final wait in List.of(_waits)) {
      if (wait.$1(known)) {
        _waits.remove(wait);
        wait.$2.complete(Map.of(known));
      }
    }
  }
}

Uint8List _bytes(String hex) => Uint8List.fromList([
      for (var i = 0; i < hex.length; i += 2)
        int.parse(hex.substring(i, i + 2), radix: 16)
    ]);

String _hex(Uint8List bytes) =>
    bytes.map((b) => b.toRadixString(16).padLeft(2, '0')).join();
