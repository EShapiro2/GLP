import 'dart:async';
import 'dart:io';
import 'dart:typed_data';

import 'package:cryptography/cryptography.dart';
import 'package:sodium/sodium_sumo.dart';
import 'package:test/test.dart';

import 'package:grassroots_networking_core/grassroots_networking_core.dart';

/// The headless layer holds its sessions over WebSockets beside UDP (WebRTC
/// transport design, Section 3): a rendezvous server given a WebSocket port
/// accepts a browser's session there beside its UDP ones, and an agent whose
/// WAN carrier is the WebSocket holds its session with each declared
/// rendezvous server over a WebSocket to the URL derived from the server's
/// declared address, binding no UDP socket.  Inside, the same packets as over
/// UDP: the Noise IK handshake to the server's key, then the session.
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

  /// A UDP port nothing listens on.
  Future<int> freeUdpPort() async {
    final socket =
        await RawDatagramSocket.bind(InternetAddress.loopbackIPv4, 0);
    final port = socket.port;
    socket.close();
    return port;
  }

  /// A rendezvous server listening for WebSockets on an ephemeral port beside
  /// its UDP port, started; with [heartbeatInterval] in place of the default.
  Future<(HeadlessGrassrootsNetwork, _Events)> rendezvousServer(int fill,
      {Duration heartbeatInterval =
          HeadlessGrassrootsNetwork.defaultHeartbeatInterval}) async {
    final port = await freeUdpPort();
    final server = HeadlessGrassrootsNetwork(
      identity: await identityFromSeed(fill),
      serverAddress:
          ServerAddress(listenPort: port, publicAddress: '127.0.0.1:$port'),
      rendezvousServer: true,
      webSocketPort: 0,
      sodium: sodium!,
      outboundQueueStore: MemoryOutboundQueueStore(),
      heartbeatInterval: heartbeatInterval,
    );
    addTearDown(server.dispose);
    final events = _Events(server);
    expect(await server.start(), isTrue);
    expect(server.webSocketBoundPort, isNotNull);
    return (server, events);
  }

  /// An agent whose WAN carrier is the WebSocket, dialing [server] at its
  /// loopback WebSocket port, started, with [server] declared.
  Future<(HeadlessGrassrootsNetwork, _Events)> webSocketClient(
      int fill, HeadlessGrassrootsNetwork server) async {
    final client = HeadlessGrassrootsNetwork(
      identity: await identityFromSeed(fill),
      wanCarrier: WanCarrier.websocket,
      rendezvousUrl: (_) =>
          Uri.parse('ws://127.0.0.1:${server.webSocketBoundPort}/rv'),
      sodium: sodium!,
      outboundQueueStore: MemoryOutboundQueueStore(),
    );
    addTearDown(client.dispose);
    final events = _Events(client);
    expect(await client.start(), isTrue);
    client.wan.putRendezvousServer(
        server.getIdentity(), '127.0.0.1:${server.boundPort}');
    return (client, events);
  }

  /// An agent over UDP, started, with [server] declared.
  Future<(HeadlessGrassrootsNetwork, _Events)> udpClient(
      int fill, HeadlessGrassrootsNetwork server) async {
    final client = HeadlessGrassrootsNetwork(
      identity: await identityFromSeed(fill),
      sodium: sodium!,
      outboundQueueStore: MemoryOutboundQueueStore(),
    );
    addTearDown(client.dispose);
    final events = _Events(client);
    expect(await client.start(), isTrue);
    client.wan.putRendezvousServer(
        server.getIdentity(), '127.0.0.1:${server.boundPort}');
    return (client, events);
  }

  test('a WebSocket client and the server each report the other connected',
      () async {
    if (skipped()) return;
    final (server, serverEvents) = await rendezvousServer(0xc1);
    final (client, clientEvents) = await webSocketClient(0xc2, server);

    expect(await clientEvents.connected(server.getIdentity()), Underlay.wan);
    expect(await serverEvents.connected(client.getIdentity()), Underlay.wan);
    expect(client.isPeerReachable(server.getIdentity()), isTrue);
    expect(server.isPeerReachable(client.getIdentity()), isTrue);
    expect(client.boundPort, isNull,
        reason: 'a WebSocket client binds no UDP socket');
  }, timeout: Timeout.none);

  test('a message crosses both ways', () async {
    if (skipped()) return;
    final (server, serverEvents) = await rendezvousServer(0xc3);
    final (client, clientEvents) = await webSocketClient(0xc4, server);
    await clientEvents.connected(server.getIdentity());
    await serverEvents.connected(client.getIdentity());

    final up = Uint8List.fromList([1, 2, 3]);
    final down = Uint8List.fromList([4, 5, 6]);
    final upArrived = serverEvents.received(client.getIdentity(), up);
    final downArrived = clientEvents.received(server.getIdentity(), down);
    expect(await client.send(server.getIdentity(), up), isNotNull);
    expect(await server.send(client.getIdentity(), down), isNotNull);

    expect(await upArrived, Underlay.wan);
    expect(await downArrived, Underlay.wan);
  }, timeout: Timeout.none);

  test('observedPeerAddress is webrtc for a peer whose session is on the '
      "server's WebSocket", () async {
    if (skipped()) return;
    final (server, serverEvents) = await rendezvousServer(0xc5);
    final (client, _) = await webSocketClient(0xc6, server);
    await serverEvents.connected(client.getIdentity());

    expect(server.isPeerReachable(client.getIdentity()), isTrue);
    expect(server.wan.observedPeerAddress(client.getIdentity()),
        ObservedAddress.webrtc);
  }, timeout: Timeout.none);

  for (final (carrier, serverFill, clientFill, connect) in [
    ('a WebSocket', 0xd5, 0xd6, webSocketClient),
    ('a UDP', 0xd7, 0xd8, udpClient),
  ]) {
    test(
        "$carrier client's first session is authenticated and attested in "
        "both stores", () async {
      if (skipped()) return;
      final (server, serverEvents) = await rendezvousServer(serverFill);
      final (client, clientEvents) = await connect(clientFill, server);
      await clientEvents.connected(server.getIdentity());
      await serverEvents.connected(client.getIdentity());

      // Neither key was in the other's store before the handshake: the
      // client declared the server as a rendezvous server, and the server
      // answers any key.  Each side's store: whether the peer's WAN session
      // is authenticated, whether it is attested, and whether the peer is
      // reachable.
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
        'at the server': facts(server, client.getIdentity()),
        'at the client': facts(client, server.getIdentity()),
      }, {
        'at the server': live,
        'at the client': live,
      });
    }, timeout: Timeout.none);
  }

  /// A heartbeat so long that the silence sweep (two intervals) cannot run
  /// within a test: what reports a peer gone is then its close.
  const noSweep = Duration(hours: 1);

  test("the client's close is reported by the server", () async {
    if (skipped()) return;
    final (server, serverEvents) =
        await rendezvousServer(0xc7, heartbeatInterval: noSweep);
    final (client, _) = await webSocketClient(0xc8, server);
    await serverEvents.connected(client.getIdentity());

    final gone = serverEvents.nextDisconnect(client.getIdentity());
    await client.dispose();

    expect(await gone, Underlay.wan);
    expect(server.isPeerReachable(client.getIdentity()), isFalse);
  }, timeout: Timeout.none);

  test("the client's close clears its session from the server's store",
      () async {
    if (skipped()) return;
    final (server, serverEvents) =
        await rendezvousServer(0xd1, heartbeatInterval: noSweep);
    final (client, _) = await webSocketClient(0xd2, server);
    bool? authenticated() => server.store.state.peers
        .getPeerByPubkey(client.getIdentity())
        ?.wanAuthenticated;
    await serverEvents.connected(client.getIdentity());
    expect(authenticated(), isTrue);

    final gone = serverEvents.nextDisconnect(client.getIdentity());
    await client.dispose();

    expect(await gone, Underlay.wan);
    expect(authenticated(), isFalse);
  }, timeout: Timeout.none);

  for (final (kind, error) in [
    ('ArgumentError', ArgumentError('no URL for this address')),
    ('FormatException', const FormatException('not a URL')),
  ]) {
    test('a rendezvous URL that throws $kind is a failed dial', () async {
      if (skipped()) return;
      final serverKey = (await identityFromSeed(0xd3)).publicKey;
      final client = HeadlessGrassrootsNetwork(
        identity: await identityFromSeed(0xd4),
        wanCarrier: WanCarrier.websocket,
        rendezvousUrl: (_) => throw error,
        sodium: sodium!,
        outboundQueueStore: MemoryOutboundQueueStore(),
      );
      addTearDown(client.dispose);
      final failed = Completer<void>();
      final print = debugPrint;
      addTearDown(() => debugPrint = print);
      debugPrint = (message, {wrapWidth}) {
        if (message != null &&
            message.startsWith('[headless][rendezvous] could not dial') &&
            !failed.isCompleted) {
          failed.complete();
        }
        print(message, wrapWidth: wrapWidth);
      };
      expect(await client.start(), isTrue);

      client.wan.putRendezvousServer(serverKey, '127.0.0.1:9516');
      await failed.future;
      expect(client.isPeerReachable(serverKey), isFalse);
    }, timeout: Timeout.none);
  }

  test("the server's end of a WebSocket client's session closes its connection",
      () async {
    if (skipped()) return;
    final (server, serverEvents) = await rendezvousServer(0xce);
    final (client, clientEvents) = await webSocketClient(0xcf, server);
    await clientEvents.connected(server.getIdentity());
    await serverEvents.connected(client.getIdentity());

    // The server ends the session (removeKnownPeer ends it for any key); the
    // client learns it from its connection's close, not from silence.
    final gone = clientEvents.nextDisconnect(server.getIdentity());
    final serverGone = serverEvents.nextDisconnect(client.getIdentity());
    server.removeKnownPeer(client.getIdentity());

    expect(await serverGone, Underlay.wan);
    expect(await gone, Underlay.wan);
    expect(server.isPeerReachable(client.getIdentity()), isFalse);
  }, timeout: Timeout.none);

  test(
      'a UDP client and a WebSocket client hold sessions with one server at '
      'once', () async {
    if (skipped()) return;
    final (server, serverEvents) = await rendezvousServer(0xc9);
    final (overWs, wsEvents) = await webSocketClient(0xca, server);
    final (overUdp, udpEvents) = await udpClient(0xcb, server);
    await serverEvents.connected(overWs.getIdentity());
    await serverEvents.connected(overUdp.getIdentity());
    await wsEvents.connected(server.getIdentity());
    await udpEvents.connected(server.getIdentity());

    // Each exchanges a message with the server.
    final fromWs = Uint8List.fromList([0x57, 0x53]);
    final fromUdp = Uint8List.fromList([0x55, 0x44, 0x50]);
    final toWs = Uint8List.fromList([0x10]);
    final toUdp = Uint8List.fromList([0x20]);
    final arrivals = [
      serverEvents.received(overWs.getIdentity(), fromWs),
      serverEvents.received(overUdp.getIdentity(), fromUdp),
      wsEvents.received(server.getIdentity(), toWs),
      udpEvents.received(server.getIdentity(), toUdp),
    ];
    await overWs.send(server.getIdentity(), fromWs);
    await overUdp.send(server.getIdentity(), fromUdp);
    await server.send(overWs.getIdentity(), toWs);
    await server.send(overUdp.getIdentity(), toUdp);
    expect(await Future.wait(arrivals), everyElement(Underlay.wan));

    // Disposing the WebSocket client leaves the UDP client connected.
    final wsGone = serverEvents.nextDisconnect(overWs.getIdentity());
    await overWs.dispose();
    await wsGone;
    expect(server.isPeerReachable(overUdp.getIdentity()), isTrue);
    expect(overUdp.isPeerReachable(server.getIdentity()), isTrue);
    final again = Uint8List.fromList([0x21]);
    final againArrived = udpEvents.received(server.getIdentity(), again);
    await server.send(overUdp.getIdentity(), again);
    expect(await againArrived, Underlay.wan);
  }, timeout: Timeout.none);

  // A browser refuses the WebSocket at an address the server's certificate
  // does not name, and gets no answer at one its network does not carry.
  for (final (what, silent) in [
    ('refuses the connection', false),
    ('takes the connection and never answers', true),
  ]) {
    test('where the first address $what, the WebSocket is opened at the next',
        () async {
      if (skipped()) return;
      final (server, _) = await rendezvousServer(silent ? 0xe1 : 0xe3);
      final listener = await ServerSocket.bind(InternetAddress.loopbackIPv4, 0);
      final taken = <Socket>[];
      final reached = Completer<void>();
      listener.listen((socket) {
        taken.add(socket);
        socket.listen((_) {}, onError: (_) {});
        if (!reached.isCompleted) reached.complete();
      });
      addTearDown(() {
        for (final socket in taken) {
          socket.destroy();
        }
      });
      final firstPort = listener.port;
      if (silent) {
        addTearDown(listener.close);
      } else {
        await listener.close();
      }
      final dialed = <String>[];
      final client = HeadlessGrassrootsNetwork(
        identity: await identityFromSeed(silent ? 0xe2 : 0xe4),
        wanCarrier: WanCarrier.websocket,
        rendezvousUrl: (address) {
          dialed.add(address);
          return Uri.parse(address == '[2001:db8::1]:9516'
              ? 'ws://127.0.0.1:$firstPort/rv'
              : 'ws://127.0.0.1:${server.webSocketBoundPort}/rv');
        },
        sodium: sodium!,
        outboundQueueStore: MemoryOutboundQueueStore(),
      );
      addTearDown(client.dispose);
      final events = _Events(client);
      expect(await client.start(), isTrue);

      client.wan.putRendezvousServer(
          server.getIdentity(), '[2001:db8::1]:9516,192.0.2.1:9516');

      expect(await events.connected(server.getIdentity()), Underlay.wan);
      expect(dialed, ['[2001:db8::1]:9516', '192.0.2.1:9516']);
      if (silent) await reached.future;
    }, timeout: Timeout.none);
  }

  test('defaultRendezvousUrl derives wss://<ip>/rv from the declared address',
      () {
    expect(defaultRendezvousUrl('162.35.126.126:9516').toString(),
        'wss://162.35.126.126/rv');
    expect(defaultRendezvousUrl('[2001:db8::1]:9516').toString(),
        'wss://[2001:db8::1]/rv');
  });

  test('webSocketPort on an agent that is not a rendezvous server throws '
      'ArgumentError', () async {
    if (skipped()) return;
    final identity = await identityFromSeed(0xcc);
    expect(
      () => HeadlessGrassrootsNetwork(
        identity: identity,
        webSocketPort: 0,
        sodium: sodium!,
        outboundQueueStore: MemoryOutboundQueueStore(),
      ),
      throwsArgumentError,
    );
  });

  test('the WebSocket carrier on an agent with a server address throws '
      'ArgumentError', () async {
    if (skipped()) return;
    final identity = await identityFromSeed(0xcd);
    expect(
      () => HeadlessGrassrootsNetwork(
        identity: identity,
        serverAddress:
            ServerAddress(listenPort: 9516, publicAddress: '127.0.0.1:9516'),
        wanCarrier: WanCarrier.websocket,
        sodium: sodium!,
        outboundQueueStore: MemoryOutboundQueueStore(),
      ),
      throwsArgumentError,
    );
  });
}

/// What a layer reports, each awaited as the event it is: the first
/// connection of a peer, the next disconnection of a peer, and the arrival of
/// a payload from a peer.
class _Events {
  _Events(HeadlessGrassrootsNetwork layer) {
    layer.onPeerConnected = (pk, underlay, _) {
      final done = _connected.putIfAbsent(_hex(pk), Completer.new);
      if (!done.isCompleted) done.complete(underlay);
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

  final Map<String, Completer<Underlay>> _connected = {};
  final Map<String, List<Completer<Underlay>>> _disconnects = {};
  final List<(String, String, Underlay)> _messages = [];
  final List<(String, String, Completer<Underlay>)> _messageWaits = [];

  /// The underlay [pk] was first reported connected over.
  Future<Underlay> connected(Uint8List pk) =>
      _connected.putIfAbsent(_hex(pk), Completer.new).future;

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
}

String _hex(Uint8List bytes) =>
    bytes.map((b) => b.toRadixString(16).padLeft(2, '0')).join();
