import 'dart:async';
import 'dart:io' show InternetAddress, RawDatagramSocket;

import 'package:cryptography/cryptography.dart';
import 'package:flutter/services.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:redux/redux.dart';
import 'package:shared_preferences/shared_preferences.dart';
import 'package:sodium_libs/sodium_libs_sumo.dart';

import 'package:grassroots_networking/src/grassroots_network.dart';
import 'package:grassroots_networking_core/src/headless/headless_grassroots_network.dart';
import 'package:grassroots_networking_core/src/headless/known_peers_persistence.dart';
import 'package:grassroots_networking_core/src/models/identity.dart';
import 'package:grassroots_networking_core/src/models/underlay.dart';
import 'package:grassroots_networking_core/src/protocol/outbound_queue_store.dart';
import 'package:grassroots_networking_core/src/session/application.dart';
import 'package:grassroots_networking_core/src/store/store.dart';

import '../../core/test/support/fake_webrtc_engine.dart';
import '../helpers/event_waits.dart';
import '../helpers/sodium_test_bootstrap.dart';

/// A phone answers a browser's ring (GNA Section 4.2, "Re-signalling a
/// browser's path"; Implementation Notes, "The re-signal"; decision 51): a
/// browser whose WebRTC path to the phone was lost rings it through their
/// rendezvous server, the phone's layer makes its card and sends it back
/// through the server, the browser makes its own and sends it, and the phone
/// completes the connection, with no GLP call on either side.  A phone never
/// rings.
///
/// In this process: a headless rendezvous server listening for browsers on a
/// WebSocket beside its UDP port; a browser, a headless layer whose WAN rides
/// that WebSocket, its known peers in a store that outlives it; and the phone,
/// the Flutter profile over UDP.  Each endpoint's WebRTC is a
/// [FakeWebRtcEngine] linked to the other's.
///
/// Every wait is on the event it tests, with no clock (networking/CLAUDE.md,
/// rule 4).
void main() {
  TestWidgetsFlutterBinding.ensureInitialized();

  late SodiumSumo sodium;
  setUpAll(() async {
    sodium = await initTestSodium();
  });

  setUp(() {
    SharedPreferences.setMockInitialValues({});
    final messenger =
        TestDefaultBinaryMessengerBinding.instance.defaultBinaryMessenger;
    messenger.setMockMethodCallHandler(
      const MethodChannel('dev.fluttercommunity.plus/connectivity'),
      (call) async => ['wifi'],
    );
    messenger.setMockStreamHandler(
      const EventChannel('dev.fluttercommunity.plus/connectivity_status'),
      MockStreamHandler.inline(onListen: (arguments, events) {}),
    );
  });

  /// A heartbeat short enough for a test to see several ticks.
  const tick = Duration(milliseconds: 300);

  Future<GrassrootsIdentity> identityFromSeed(int fill) async =>
      GrassrootsIdentity.create(
        keyPair: await Ed25519()
            .newKeyPairFromSeed(Uint8List.fromList(List.filled(32, fill))),
      );

  Future<int> freeUdpPort() async {
    final probe = await RawDatagramSocket.bind(InternetAddress.loopbackIPv4, 0);
    final port = probe.port;
    probe.close();
    return port;
  }

  test(
      "a browser's reload: the browser rings the phone, the phone answers "
      'with its card, and the session reopens', () async {
    final port = await freeUdpPort();
    final server = HeadlessGrassrootsNetwork(
      identity: await identityFromSeed(0x81),
      serverAddress:
          ServerAddress(listenPort: port, publicAddress: '127.0.0.1:$port'),
      rendezvousServer: true,
      webSocketPort: 0,
      sodium: sodium,
      outboundQueueStore: MemoryOutboundQueueStore(),
      heartbeatInterval: tick,
    );
    addTearDown(server.dispose);
    expect(await server.start(), isTrue);
    final serverAddress = '127.0.0.1:${server.boundPort}';

    final browserId = await identityFromSeed(0x82);
    final store = MemoryKnownPeersStore();
    final browserEngine = FakeWebRtcEngine();
    Future<(HeadlessGrassrootsNetwork, _Events)> startBrowser(
        FakeWebRtcEngine engine) async {
      final layer = HeadlessGrassrootsNetwork(
        identity: browserId,
        wanCarrier: WanCarrier.websocket,
        rendezvousUrl: (_) =>
            Uri.parse('ws://127.0.0.1:${server.webSocketBoundPort}/rv'),
        sodium: sodium,
        outboundQueueStore: MemoryOutboundQueueStore(),
        knownPeersStore: store,
        webRtcEngine: engine,
        heartbeatInterval: tick,
      );
      addTearDown(layer.dispose);
      final events = _Events()..watchHeadless(layer);
      expect(await layer.start(), isTrue);
      layer.wan.putRendezvousServer(server.getIdentity(), serverAddress);
      return (layer, events);
    }

    final (w, wEvents) = await startBrowser(browserEngine);

    final phoneEngine = FakeWebRtcEngine()..link(browserEngine);
    final phone = GrassrootsNetwork(
      identity: await identityFromSeed(0x83),
      underlays: const {Underlay.wan},
      store: Store<AppState>(appReducer, initialState: const AppState()),
      sodium: sodium,
      localHostAddressReader: LoopbackHostReader().call,
      webRtcEngine: phoneEngine,
      config: const GrassrootsNetworkConfig(announceInterval: tick),
    );
    addTearDown(phone.dispose);
    final pEvents = _Events()..watchPhone(phone);
    expect(await phone.initialize(), isTrue);
    await phone.start();
    phone.wan!.putRendezvousServer(server.getIdentity(), serverAddress);
    await stateWhere(
        phone.store, (_) => phone.isPeerReachable(server.getIdentity()));
    await wEvents.connected(server.getIdentity());

    // The first connection, as GLP makes it.
    phone.putKnownPeer(w.getIdentity());
    w.putKnownPeer(phone.getIdentity());
    final firstAtPhone = pEvents.nextConnect(w.getIdentity());
    final firstAtBrowser = wEvents.nextConnect(phone.getIdentity());
    final cardP = await phone.wan!.webRtcCard(w.getIdentity());
    final cardW = await w.wan.webRtcCard(phone.getIdentity());
    await phone.wan!.punchWebRtc(w.getIdentity(), cardW);
    await w.wan.punchWebRtc(phone.getIdentity(), cardP);
    await firstAtPhone;
    await firstAtBrowser;

    // The page reloads.
    final lost = pEvents.nextDisconnect(w.getIdentity());
    await w.dispose();
    await lost;
    final again = pEvents.nextConnect(w.getIdentity());
    final (w2, w2Events) =
        await startBrowser(FakeWebRtcEngine()..link(phoneEngine));

    expect(await w2Events.connected(phone.getIdentity()), Underlay.wan);
    expect(await again, Underlay.wan);
    expect(pEvents.resignal, contains('ring-answered ${_hex(w2.getIdentity())}'));
    expect(pEvents.resignal, contains('card-completed ${_hex(w2.getIdentity())}'));
    expect(pEvents.resignal.where((e) => e.startsWith('ring-sent')), isEmpty,
        reason: 'a phone never rings');
  }, timeout: Timeout.none);
}

class _Events {
  final Map<String, Completer<Underlay>> _connected = {};
  final Map<String, List<Completer<Underlay>>> _connects = {};
  final Map<String, List<Completer<Underlay>>> _disconnects = {};

  /// The re-signal events, each `<event> <key hex>`, in order.
  final List<String> resignal = [];

  void _onConnected(Uint8List pk, Underlay underlay) {
    final first = _connected.putIfAbsent(_hex(pk), Completer.new);
    if (!first.isCompleted) first.complete(underlay);
    for (final next in _connects.remove(_hex(pk)) ?? const []) {
      next.complete(underlay);
    }
  }

  void _onDisconnected(Uint8List pk, Underlay underlay) {
    for (final done in _disconnects.remove(_hex(pk)) ?? const []) {
      done.complete(underlay);
    }
  }

  void watchHeadless(HeadlessGrassrootsNetwork layer) {
    layer.onPeerConnected =
        (pk, underlay, Application? application) => _onConnected(pk, underlay);
    layer.onPeerDisconnected = _onDisconnected;
    layer.debugOnResignal = (event, key) => resignal.add('$event ${_hex(key)}');
  }

  void watchPhone(GrassrootsNetwork layer) {
    layer.onPeerConnected =
        (pk, underlay, Application? application) => _onConnected(pk, underlay);
    layer.onPeerDisconnected = _onDisconnected;
    layer.debugOnResignal = (event, key) => resignal.add('$event ${_hex(key)}');
  }

  Future<Underlay> connected(Uint8List pk) =>
      _connected.putIfAbsent(_hex(pk), Completer.new).future;

  Future<Underlay> nextConnect(Uint8List pk) {
    final done = Completer<Underlay>();
    _connects.putIfAbsent(_hex(pk), () => []).add(done);
    return done.future;
  }

  Future<Underlay> nextDisconnect(Uint8List pk) {
    final done = Completer<Underlay>();
    _disconnects.putIfAbsent(_hex(pk), () => []).add(done);
    return done.future;
  }
}

String _hex(Uint8List bytes) =>
    bytes.map((b) => b.toRadixString(16).padLeft(2, '0')).join();
