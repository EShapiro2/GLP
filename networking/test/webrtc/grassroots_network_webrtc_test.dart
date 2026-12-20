import 'dart:async';
import 'dart:io' show InternetAddress;

import 'package:cryptography/cryptography.dart';
import 'package:flutter/services.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:redux/redux.dart';
import 'package:shared_preferences/shared_preferences.dart';
import 'package:sodium_libs/sodium_libs_sumo.dart';

import 'package:grassroots_networking/src/grassroots_network.dart';
import 'package:grassroots_networking/src/transport/flutter_webrtc_engine.dart';
import 'package:grassroots_networking_core/grassroots_networking_core.dart'
    show WebRtcEngine, WebRtcSelectedPair;
import 'package:grassroots_networking_core/src/models/identity.dart';
import 'package:grassroots_networking_core/src/models/underlay.dart';
import 'package:grassroots_networking_core/src/session/application.dart';
import 'package:grassroots_networking_core/src/store/store.dart';
import 'package:grassroots_networking_core/src/transport/local_network.dart';

import '../../core/test/support/fake_webrtc_engine.dart';
import '../helpers/event_waits.dart';
import '../helpers/sodium_test_bootstrap.dart';

/// A phone's layer connects to a peer over a WebRTC data channel from a
/// swapped pair of cards (GNA §4.3, `wan.webRtcCard(pk)` and
/// `wan.punchWebRtc(pk, card)`), over a linked pair of fake engines: the
/// session is the LAN's or the WAN's by the selected ICE pair, two `host`
/// candidates, the remote one at an address on the local network, with the
/// LAN running, being the LAN's.  Inside the channel, the
/// same packets as over UDP: the Noise IK handshake, started by the side
/// whose key is the smaller, the attestation exchange, then the messages.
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

  Future<GrassrootsIdentity> identityFromSeed(int fill) async =>
      GrassrootsIdentity.create(
        keyPair: await Ed25519()
            .newKeyPairFromSeed(Uint8List.fromList(List.filled(32, fill))),
      );

  /// IPv4 loopback is the local network, so a UDP path at 127.0.0.1 is the
  /// LAN's.
  final ipv4LoopbackIsLocal =
      localNetworkFromPrefixes([localPrefixOf(InternetAddress('127.0.0.1'))]);

  final hostReaders = Expando<LoopbackHostReader>();

  /// A layer running [underlays], by default the LAN and the WAN, on
  /// [engine], initialized and started.
  Future<(GrassrootsNetwork, _Events)> layer(
      GrassrootsIdentity id, WebRtcEngine? engine,
      {Set<Underlay> underlays = const {Underlay.lan, Underlay.wan}}) async {
    final store = Store<AppState>(appReducer, initialState: const AppState());
    final hosts = LoopbackHostReader();
    final network = GrassrootsNetwork(
      identity: id,
      underlays: underlays,
      store: store,
      sodium: sodium,
      localHostAddressReader: hosts.call,
      localNetworkReader: () async => ipv4LoopbackIsLocal,
      webRtcEngine: engine,
      config: const GrassrootsNetworkConfig(
        // No tick re-reads the local network or sweeps within a test.
        announceInterval: Duration(minutes: 30),
      ),
    );
    hostReaders[network] = hosts;
    addTearDown(network.dispose);
    final events = _Events(network);
    expect(await network.initialize(), isTrue);
    // The local network is injected, not read from the machine: a host with
    // only loopback and link-local addresses has no fingerprint (Dan,
    // 2026-12-20), and a wait on one would never end there.  Until
    // 2026-12-20 the machine's own read was waited on by its fingerprint.
    await network.debugLocalNetworkRead;
    store.dispatch(LocalNetworkChangedAction(ipv4LoopbackIsLocal));
    return (network, events);
  }

  /// Two layers on linked fake engines whose selected pair is
  /// [localType]/[remoteType], the remote candidate at [remoteAddress], each
  /// a known peer of the other, connected by swapped cards; `small` holds the
  /// smaller key.  Each runs [underlays].
  Future<
      ({
        GrassrootsNetwork small,
        _Events smallEvents,
        FakeWebRtcEngine smallEngine,
        GrassrootsNetwork large,
        GrassrootsIdentity largeId,
        _Events largeEvents,
        FakeWebRtcEngine largeEngine,
      })> connectedPair(int seedA, int seedB,
      {required String localType,
      required String remoteType,
      String? remoteAddress,
      Set<Underlay> underlays = const {Underlay.lan, Underlay.wan}}) async {
    final ids = [await identityFromSeed(seedA), await identityFromSeed(seedB)]
      ..sort((x, y) => _hex(x.publicKey).compareTo(_hex(y.publicKey)));
    final pair = WebRtcSelectedPair(
        localType: localType,
        remoteType: remoteType,
        remoteAddress: remoteAddress);
    final smallEngine = FakeWebRtcEngine()..pair = pair;
    final largeEngine = FakeWebRtcEngine()..pair = pair;
    smallEngine.link(largeEngine);
    final (small, smallEvents) =
        await layer(ids.first, smallEngine, underlays: underlays);
    final (large, largeEvents) =
        await layer(ids.last, largeEngine, underlays: underlays);
    small.putKnownPeer(large.getIdentity());
    large.putKnownPeer(small.getIdentity());

    final smallCard = await small.wan!.webRtcCard(large.getIdentity());
    final largeCard = await large.wan!.webRtcCard(small.getIdentity());
    await small.wan!.punchWebRtc(large.getIdentity(), largeCard);
    await large.wan!.punchWebRtc(small.getIdentity(), smallCard);
    return (
      small: small,
      smallEvents: smallEvents,
      smallEngine: smallEngine,
      large: large,
      largeId: ids.last,
      largeEvents: largeEvents,
      largeEngine: largeEngine,
    );
  }

  test(
      'two phones connect by cards over WebRTC and report the peer on the '
      'WAN', () async {
    final p = await connectedPair(0xa1, 0xa2,
        localType: 'srflx', remoteType: 'srflx');

    expect(await p.smallEvents.connected(p.large.getIdentity()), Underlay.wan);
    expect(await p.largeEvents.connected(p.small.getIdentity()), Underlay.wan);
    expect(p.small.peerUnderlays(p.large.getIdentity()), [Underlay.wan]);
    expect(p.large.peerUnderlays(p.small.getIdentity()), [Underlay.wan]);
  }, timeout: Timeout.none);

  test(
      'a host/host pair whose remote address is on the local network, with '
      'the LAN running, is a LAN session', () async {
    final p = await connectedPair(0xa3, 0xa4,
        localType: 'host', remoteType: 'host', remoteAddress: '127.0.0.1');

    expect(await p.smallEvents.connected(p.large.getIdentity()), Underlay.lan);
    expect(await p.largeEvents.connected(p.small.getIdentity()), Underlay.lan);
    expect(p.small.peerUnderlays(p.large.getIdentity()), [Underlay.lan]);
    expect(p.large.peerUnderlays(p.small.getIdentity()), [Underlay.lan]);
  }, timeout: Timeout.none);

  // The remote's candidate type is its own say, from its card: a host
  // candidate is the LAN's only at a local address.
  for (final (seeds, address, why) in [
    ((0xc1, 0xc2), '198.51.100.7', 'a global IPv4 address'),
    ((0xc3, 0xc4), '2001:db8::5', 'a global IPv6 address'),
  ]) {
    test('a host/host pair with $why is a WAN session, the LAN running',
        () async {
      final p = await connectedPair(seeds.$1, seeds.$2,
          localType: 'host', remoteType: 'host', remoteAddress: address);

      expect(
          await p.smallEvents.connected(p.large.getIdentity()), Underlay.wan);
      expect(
          await p.largeEvents.connected(p.small.getIdentity()), Underlay.wan);
      expect(p.small.peerUnderlays(p.large.getIdentity()), [Underlay.wan]);
    }, timeout: Timeout.none);
  }

  // GNA, Section "Browsers" (60ca75f, Dan, 2026-12-04: "make sure there is
  // a webrtc local path"): a `.local` name, and a host address withheld for
  // one, are local, multicast DNS resolving only on the local network, and
  // so is a peer-reflexive candidate at a local address, as ICE learns a
  // browser's hidden host address.  Until then the first two were the
  // WAN's: "a host/host pair with no address reported" and "with a name ...
  // is a WAN session, the LAN running".
  for (final (seeds, remoteType, address, why) in [
    ((0xc5, 0xc6), 'host', null, 'a host pair with no address reported'),
    (
      (0xc7, 0xc8),
      'host',
      'e3b5c2a1-0000-4000-8000-000000000000.local',
      'a host pair with a .local name'
    ),
    ((0xd1, 0xd2), 'prflx', '127.0.0.1', 'a peer-reflexive local address'),
  ]) {
    test('$why is a LAN session, the LAN running', () async {
      final p = await connectedPair(seeds.$1, seeds.$2,
          localType: 'host', remoteType: remoteType, remoteAddress: address);

      expect(
          await p.smallEvents.connected(p.large.getIdentity()), Underlay.lan);
      expect(
          await p.largeEvents.connected(p.small.getIdentity()), Underlay.lan);
      expect(p.small.peerUnderlays(p.large.getIdentity()), [Underlay.lan]);
    }, timeout: Timeout.none);
  }

  test('a host pair with a .local name is a WAN session where the LAN does '
      'not run', () async {
    final p = await connectedPair(0xd3, 0xd4,
        localType: 'host',
        remoteType: 'host',
        remoteAddress: 'e3b5c2a1-0000-4000-8000-000000000000.local',
        underlays: const {Underlay.wan});

    expect(await p.smallEvents.connected(p.large.getIdentity()), Underlay.wan);
    expect(p.small.peerUnderlays(p.large.getIdentity()), [Underlay.wan]);
  }, timeout: Timeout.none);

  test(
      'a host/host pair on the local network is a WAN session where the LAN '
      'does not run', () async {
    final p = await connectedPair(0xc9, 0xca,
        localType: 'host',
        remoteType: 'host',
        remoteAddress: '127.0.0.1',
        underlays: const {Underlay.wan});

    expect(await p.smallEvents.connected(p.large.getIdentity()), Underlay.wan);
    expect(await p.largeEvents.connected(p.small.getIdentity()), Underlay.wan);
    expect(p.small.peerUnderlays(p.large.getIdentity()), [Underlay.wan]);
  }, timeout: Timeout.none);

  // A handshake of a key other than the card's, on the card's WebRTC path:
  // l's card is made toward k and completed with m's card, so l's path to k
  // carries m.  l holds the largest key and waits; m, whose key is smaller,
  // starts the handshake.  Over the WAN with m known to l, and over the LAN
  // under Open trust with m a stranger to l, which on a LAN path of UDP
  // would be answered.
  for (final (seeds, pairOf, lanOpen, underlay) in [
    (
      (0xcb, 0xcc, 0xcd),
      const WebRtcSelectedPair(
          localType: 'srflx', remoteType: 'srflx', remoteAddress: null),
      false,
      Underlay.wan,
    ),
    (
      (0xce, 0xcf, 0xd0),
      const WebRtcSelectedPair(
          localType: 'host', remoteType: 'host', remoteAddress: '127.0.0.1'),
      true,
      Underlay.lan,
    ),
  ]) {
    test(
        'over the ${underlay.name}, a handshake of a key other than the '
        "card's on the card's WebRTC path is refused and the path closed: no "
        'session and no connection for that key', () async {
      final ids = [
        for (final seed in [seeds.$1, seeds.$2, seeds.$3])
          await identityFromSeed(seed),
      ]..sort((x, y) => _hex(x.publicKey).compareTo(_hex(y.publicKey)));
      final [kId, mId, lId] = ids;
      final k = kId.publicKey;
      final lEngine = FakeWebRtcEngine()..pair = pairOf;
      final mEngine = FakeWebRtcEngine()
        ..pair = pairOf
        ..link(lEngine);
      final (l, lEvents) = await layer(lId, lEngine);
      final (m, _) = await layer(mId, mEngine);
      l.putKnownPeer(k);
      if (!lanOpen) l.putKnownPeer(m.getIdentity());
      if (lanOpen) await l.lan!.setTrustLevel(ColdCallTrustLevel.open);
      m.putKnownPeer(l.getIdentity());

      final lCard = await l.wan!.webRtcCard(k);
      final mCard = await m.wan!.webRtcCard(l.getIdentity());
      final refused = lEngine.peers.single.whenClosed.then((_) => 'refused');
      final mSession = stateWhere(
              l.store,
              (s) =>
                  s.peers
                      .getPeerByPubkey(m.getIdentity())
                      ?.isAuthenticatedOn(underlay) ??
                  false)
          .then((_) => "m's session on k's path");
      await l.wan!.punchWebRtc(k, mCard);
      await m.wan!.punchWebRtc(l.getIdentity(), lCard);

      expect(await Future.any([refused, mSession]), 'refused');
      expect(lEvents.everConnected(m.getIdentity()), isFalse);
      expect(l.isPeerReachable(m.getIdentity()), isFalse);
      expect(
          l.store.state.peers
              .getPeerByPubkey(m.getIdentity())
              ?.isAuthenticatedOn(underlay),
          isNot(true));
      // k is known still, and was never reported connected.
      expect(l.store.state.knownPeers.known.containsKey(_hex(k)), isTrue);
      expect(lEvents.everConnected(k), isFalse);
      expect(l.isPeerReachable(k), isFalse);
    }, timeout: Timeout.none);
  }

  test(
      "a phone's layer runs flutter_webrtc by default, and starts without "
      'touching it', () async {
    final store = Store<AppState>(appReducer, initialState: const AppState());
    final network = GrassrootsNetwork(
      identity: await identityFromSeed(0xd9),
      underlays: const {Underlay.lan, Underlay.wan},
      store: store,
      sodium: sodium,
      localHostAddressReader: LoopbackHostReader().call,
      config: const GrassrootsNetworkConfig(
          announceInterval: Duration(minutes: 30)),
    );
    addTearDown(network.dispose);

    expect(network.webRtcEngine, isA<FlutterWebRtcEngine>());
    expect(await network.initialize(), isTrue);
  }, timeout: Timeout.none);

  test(
      'a peer removed while its card is made: webRtcCard is a StateError, '
      'and the connection made for it is closed', () async {
    final engine = FakeWebRtcEngine();
    final (a, _) = await layer(await identityFromSeed(0xd4), engine);
    final peer = (await identityFromSeed(0xd5)).publicKey;
    a.putKnownPeer(peer);
    final entered = Completer<void>();
    final gate = Completer<void>();
    engine.createGate = () {
      entered.complete();
      return gate.future;
    };

    final card = a.wan!.webRtcCard(peer);
    await entered.future;
    a.removeKnownPeer(peer);
    gate.complete();

    await expectLater(card, throwsA(isA<StateError>()));
    await engine.peers.single.whenClosed;
    expect(engine.peers.single.isClosed, isTrue);
    await expectLater(
        a.wan!.punchWebRtc(peer, 'not used'), throwsA(isA<StateError>()));
  }, timeout: Timeout.none);

  test('a message each way is delivered once, over the WebRTC path',
      () async {
    final p = await connectedPair(0xa5, 0xa6,
        localType: 'srflx', remoteType: 'srflx');
    final small = p.small;
    final large = p.large;
    await p.smallEvents.connected(large.getIdentity());
    await p.largeEvents.connected(small.getIdentity());
    final smallChannel = p.smallEngine.peers.single.ownChannels.single;
    final largeChannel = p.largeEngine.peers.single.ownChannels.single;
    final smallSentBefore = smallChannel.sent.length;
    final largeSentBefore = largeChannel.sent.length;

    final toLarge = Uint8List.fromList([1, 2, 3]);
    final toSmall = Uint8List.fromList([4, 5, 6]);
    final atLarge = p.largeEvents.received(small.getIdentity(), toLarge);
    final atSmall = p.smallEvents.received(large.getIdentity(), toSmall);
    expect(await small.send(large.getIdentity(), toLarge), isNotNull);
    expect(await large.send(small.getIdentity(), toSmall), isNotNull);
    expect(await atLarge, Underlay.wan);
    expect(await atSmall, Underlay.wan);
    // Each side's packets went on its own data channel: no UDP path to the
    // peer stands, its address never having been given.
    expect(smallChannel.sent.length, greaterThan(smallSentBefore));
    expect(largeChannel.sent.length, greaterThan(largeSentBefore));

    // A second message each way, sent after the first was delivered: once it
    // has arrived, the first has been delivered exactly once.
    final againToLarge = Uint8List.fromList([7]);
    final againToSmall = Uint8List.fromList([8]);
    final againAtLarge =
        p.largeEvents.received(small.getIdentity(), againToLarge);
    final againAtSmall =
        p.smallEvents.received(large.getIdentity(), againToSmall);
    await small.send(large.getIdentity(), againToLarge);
    await large.send(small.getIdentity(), againToSmall);
    await againAtLarge;
    await againAtSmall;
    expect(p.largeEvents.count(small.getIdentity(), toLarge), 1);
    expect(p.smallEvents.count(large.getIdentity(), toSmall), 1);
  }, timeout: Timeout.none);

  test(
      "the channel's close reports the peer disconnected on that underlay "
      'only, a UDP session to the same peer on the other underlay standing',
      () async {
    final p = await connectedPair(0xa7, 0xa8,
        localType: 'srflx', remoteType: 'srflx');
    final small = p.small;
    final large = p.large;
    await p.smallEvents.connected(large.getIdentity());
    await p.largeEvents.connected(small.getIdentity());

    // A UDP session on the LAN beside the WebRTC one on the WAN: the larger
    // key's instance resolves at its IPv4 loopback address, which is local,
    // and the deterministic initiator dials it.
    await hostReaders[large]!.read;
    final largeLan = large.debugLocalCandidates().single;
    small.debugResolveLanInstance(p.largeId.lanToken, largeLan);
    await stateWhere(small.store,
        (_) => small.peerUnderlays(large.getIdentity()).contains(Underlay.lan));
    await stateWhere(large.store,
        (_) => large.peerUnderlays(small.getIdentity()).contains(Underlay.lan));
    expect(small.debugUdpPeerIdForAddress(largeLan),
        'lan/${_hex(large.getIdentity())}');

    // The larger key's channel closes.
    final gone = p.smallEvents.nextDisconnect(large.getIdentity());
    p.largeEngine.peers.single.ownChannels.single.close();

    expect(await gone, Underlay.wan);
    expect(small.peerUnderlays(large.getIdentity()), [Underlay.lan]);
    expect(small.isPeerReachable(large.getIdentity()), isTrue);
    expect(p.smallEvents.disconnects(large.getIdentity()), [Underlay.wan]);
    expect(small.debugUdpPeerIdForAddress(largeLan),
        'lan/${_hex(large.getIdentity())}');

    // A send rides the LAN session that stands.
    final again = Uint8List.fromList([9]);
    final arrived = p.largeEvents.received(small.getIdentity(), again);
    await small.send(large.getIdentity(), again);
    expect(await arrived, Underlay.lan);
  }, timeout: Timeout.none);

  test('removeKnownPeer closes the WebRTC path, and a pending card',
      () async {
    final p = await connectedPair(0xa9, 0xaa,
        localType: 'srflx', remoteType: 'srflx');
    final small = p.small;
    final large = p.large;
    await p.smallEvents.connected(large.getIdentity());
    await p.largeEvents.connected(small.getIdentity());

    final smallGone = p.smallEvents.nextDisconnect(large.getIdentity());
    final largeGone = p.largeEvents.nextDisconnect(small.getIdentity());
    small.removeKnownPeer(large.getIdentity());

    // Reported on this side at once, and on the other from the channel's
    // close.
    expect(await smallGone, Underlay.wan);
    expect(await largeGone, Underlay.wan);
    expect(p.smallEngine.peers.single.isClosed, isTrue);
    expect(small.isPeerReachable(large.getIdentity()), isFalse);

    // A card made to a known peer and not yet answered goes with the key.
    small.putKnownPeer(large.getIdentity());
    await small.wan!.webRtcCard(large.getIdentity());
    final pending = p.smallEngine.peers.last;
    expect(pending.isClosed, isFalse);
    small.removeKnownPeer(large.getIdentity());
    expect(pending.isClosed, isTrue);
    await expectLater(
        small.wan!.punchWebRtc(large.getIdentity(), 'not used'),
        throwsA(isA<StateError>()));
  }, timeout: Timeout.none);

  test(
      'stop() reports a peer reachable over WebRTC alone disconnected, and '
      'the store shows its session ended', () async {
    final p = await connectedPair(0xb1, 0xb2,
        localType: 'srflx', remoteType: 'srflx');
    final small = p.small;
    final large = p.large;
    await p.smallEvents.connected(large.getIdentity());
    await p.largeEvents.connected(small.getIdentity());

    final gone = p.smallEvents.nextDisconnect(large.getIdentity());
    await small.stop();

    expect(await gone, Underlay.wan);
    expect(
        small.store.state.peers
            .getPeerByPubkey(large.getIdentity())
            ?.isAuthenticatedOn(Underlay.wan),
        isFalse);
    expect(small.isPeerReachable(large.getIdentity()), isFalse);
    expect(p.smallEngine.peers.single.isClosed, isTrue);
  }, timeout: Timeout.none);

  test(
      'webRtcCard and punchWebRtc throw StateError for a key not known, and '
      'on a layer with no WebRTC engine', () async {
    final stranger = (await identityFromSeed(0xab)).publicKey;
    final engine = FakeWebRtcEngine();
    final (withEngine, _) = await layer(await identityFromSeed(0xac), engine);
    await expectLater(withEngine.wan!.webRtcCard(stranger),
        throwsA(isA<StateError>()));
    await expectLater(withEngine.wan!.punchWebRtc(stranger, 'not used'),
        throwsA(isA<StateError>()));
    expect(engine.peers, isEmpty);

    final (without, _) = await layer(await identityFromSeed(0xad), null);
    without.putKnownPeer(stranger);
    await expectLater(
        without.wan!.webRtcCard(stranger), throwsA(isA<StateError>()));
    await expectLater(without.wan!.punchWebRtc(stranger, 'not used'),
        throwsA(isA<StateError>()));
  }, timeout: Timeout.none);

  test(
      'a second card to a peer with a WebRTC path reports the old path '
      'closed, and the new cards connect again', () async {
    final p = await connectedPair(0xae, 0xaf,
        localType: 'srflx', remoteType: 'srflx');
    final small = p.small;
    final large = p.large;
    await p.smallEvents.connected(large.getIdentity());
    await p.largeEvents.connected(small.getIdentity());

    final smallGone = p.smallEvents.nextDisconnect(large.getIdentity());
    final largeGone = p.largeEvents.nextDisconnect(small.getIdentity());
    final smallAgain = p.smallEvents.nextConnect(large.getIdentity());
    final largeAgain = p.largeEvents.nextConnect(small.getIdentity());
    final smallCard = await small.wan!.webRtcCard(large.getIdentity());
    expect(await smallGone, Underlay.wan);
    expect(await largeGone, Underlay.wan);

    final largeCard = await large.wan!.webRtcCard(small.getIdentity());
    await small.wan!.punchWebRtc(large.getIdentity(), largeCard);
    await large.wan!.punchWebRtc(small.getIdentity(), smallCard);
    expect(await smallAgain, Underlay.wan);
    expect(await largeAgain, Underlay.wan);
  }, timeout: Timeout.none);
}

/// What a layer reports of its peers, each awaited as the event it is.
class _Events {
  _Events(GrassrootsNetwork layer) {
    layer.onPeerConnected = (pk, underlay, Application? application) {
      _connected.putIfAbsent(_hex(pk), Completer.new);
      final first = _connected[_hex(pk)]!;
      if (!first.isCompleted) first.complete(underlay);
      for (final next in _connects.remove(_hex(pk)) ?? const []) {
        next.complete(underlay);
      }
    };
    layer.onPeerDisconnected = (pk, underlay) {
      _disconnectLog.putIfAbsent(_hex(pk), () => []).add(underlay);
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

  final Map<String, Completer<Underlay>> _connected = {};
  final Map<String, List<Completer<Underlay>>> _connects = {};
  final Map<String, List<Completer<Underlay>>> _disconnects = {};
  final Map<String, List<Underlay>> _disconnectLog = {};
  final List<(String, String, Underlay)> _messages = [];
  final List<(String, String, Completer<Underlay>)> _messageWaits = [];

  /// The underlay [pk] was first reported connected over.
  Future<Underlay> connected(Uint8List pk) =>
      _connected.putIfAbsent(_hex(pk), Completer.new).future;

  /// Whether [pk] has been reported connected.
  bool everConnected(Uint8List pk) =>
      _connected[_hex(pk)]?.isCompleted ?? false;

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

  /// Every disconnection of [pk] reported so far, by underlay, in order.
  List<Underlay> disconnects(Uint8List pk) =>
      List.of(_disconnectLog[_hex(pk)] ?? const []);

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
