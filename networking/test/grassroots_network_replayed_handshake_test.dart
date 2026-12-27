import 'dart:async';
import 'dart:io';

import 'package:cryptography/cryptography.dart';
import 'package:flutter/foundation.dart';
import 'package:flutter/services.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:redux/redux.dart';
import 'package:shared_preferences/shared_preferences.dart';
import 'package:sodium_libs/sodium_libs_sumo.dart';

import 'package:grassroots_networking/src/grassroots_network.dart';
import 'package:grassroots_networking_core/src/models/identity.dart';
import 'package:grassroots_networking_core/src/models/packet.dart';
import 'package:grassroots_networking_core/src/models/underlay.dart';
import 'package:grassroots_networking_core/src/store/store.dart';
import 'package:grassroots_networking_core/src/transport/address_utils.dart';
import 'package:grassroots_networking_core/src/transport/local_network.dart';

import 'helpers/event_waits.dart';
import 'helpers/sodium_test_bootstrap.dart';

/// "A recorded IK first message can be replayed" (GNA §2.6): whoever recorded
/// one can send it from an address of its own, and where the pair holds no
/// session it makes one on the responder's side, in which no packet of the
/// peer ever comes.  The address it came from is not the peer's, and the
/// peer's recorded WAN address stays (GNA §4.3: "the latest, whether GLP
/// supplied it or the layer observed it, replaces the earlier").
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

  String hex(Uint8List key) =>
      key.map((byte) => byte.toRadixString(16).padLeft(2, '0')).join();

  /// The peer's WAN address as GLP gave it: an address nothing answers at.
  const given = '203.0.113.9:4500';

  LocalNetwork prefixesOf(String address) =>
      localNetworkFromPrefixes([localPrefixOf(InternetAddress(address))]);

  Future<(GrassrootsNetwork, int)> startNode(
      GrassrootsIdentity id, LocalNetwork localNetwork) async {
    final hosts = LoopbackHostReader();
    // Completes on the turn of the event loop after the layer's read of its
    // local network returns, once the layer holds it.
    final localNetworkRead = Completer<void>();
    final layer = GrassrootsNetwork(
      identity: id,
      underlays: const {Underlay.lan, Underlay.wan},
      store: Store<AppState>(appReducer, initialState: const AppState()),
      sodium: sodium,
      localHostAddressReader: hosts.call,
      localNetworkReader: () async {
        Timer.run(() {
          if (!localNetworkRead.isCompleted) localNetworkRead.complete();
        });
        return localNetwork;
      },
      config: const GrassrootsNetworkConfig(
        // No tick inside a test: the test drives the sweeps itself.
        announceInterval: Duration(minutes: 30),
      ),
    );
    addTearDown(layer.dispose);
    expect(await layer.initialize(), isTrue);
    await localNetworkRead.future;
    await hosts.read;
    return (layer, parseAddressString(layer.debugLocalCandidates().first)!.port);
  }

  /// Two layers whose local prefixes are [localNetwork], known to each other,
  /// the peer the deterministic initiator (the smaller key), so that nothing
  /// the receiver initiates stands in the way of the peer's handshake.
  Future<
      ({
        GrassrootsNetwork peer,
        int peerPort,
        GrassrootsNetwork receiver,
        GrassrootsIdentity receiverId,
        int receiverPort,
      })> pair(int seedA, int seedB, LocalNetwork localNetwork) async {
    final ids = [
      for (final seed in [seedA, seedB])
        await GrassrootsIdentity.create(
          keyPair: await Ed25519()
              .newKeyPairFromSeed(Uint8List.fromList(List.filled(32, seed))),
        ),
    ]..sort((x, y) => hex(x.publicKey).compareTo(hex(y.publicKey)));
    final (peer, peerPort) = await startNode(ids.first, localNetwork);
    final (receiver, receiverPort) = await startNode(ids.last, localNetwork);
    peer.putKnownPeer(ids.last.publicKey);
    receiver.wan!.putPeerAddress(ids.first.publicKey, given);
    return (
      peer: peer,
      peerPort: peerPort,
      receiver: receiver,
      receiverId: ids.last,
      receiverPort: receiverPort,
    );
  }

  /// [peer] dials a recorder at [host], which sends the first message it
  /// records to [receiver] from its own address.  Completes once the receiver
  /// holds the session and sends into it, with that address, and with the end
  /// of the peer's own dial, which the recorder never answers.
  Future<(String, Future<void>)> replayFirstMessage(
    InternetAddress host, {
    required GrassrootsNetwork peer,
    required GrassrootsNetwork receiver,
    required int receiverPort,
  }) async {
    final recorder = await RawDatagramSocket.bind(host, 0);
    addTearDown(recorder.close);
    final recorded = Completer<Uint8List>();
    final inSession = Completer<void>();
    recorder.listen((event) {
      if (event != RawSocketEvent.read) return;
      for (var d = recorder.receive(); d != null; d = recorder.receive()) {
        if (d.port != receiverPort) {
          if (!recorded.isCompleted) recorded.complete(d.data);
        } else if (d.data.first != PacketType.noiseHandshake.value &&
            !inSession.isCompleted) {
          inSession.complete();
        }
      }
    });
    peer.wan!.putPeerAddress(
        receiver.getIdentity(), '${host.address}:${recorder.port}');
    final dial = peer.reconnectKnownPeers(reason: 'test');
    recorder.send(await recorded.future, host, receiverPort);
    await inSession.future;
    return ('${host.address}:${recorder.port}', dial);
  }

  /// The WAN address [layer] holds recorded for [pk]: its dial book's and its
  /// peer's, which a dial takes first.
  (String?, String?) recordedFor(GrassrootsNetwork layer, Uint8List pk) => (
        layer.store.state.knownPeers.known[hex(pk)],
        layer.store.state.peers.getPeerByPubkey(pk)?.udpAddress,
      );

  /// Completes once [layer] is handed [payload].
  Future<void> arrival(GrassrootsNetwork layer, List<int> payload) {
    final arrived = Completer<void>();
    layer.onMessageReceived =
        (sender, received, messageId, senderMessageId, underlay) {
      if (listEquals(received, payload) && !arrived.isCompleted) {
        arrived.complete();
      }
    };
    return arrived.future;
  }

  test(
      'a first message replayed from another address leaves the recorded WAN '
      'address, and the peer\'s own session replaces it', () async {
    // Loopback is outside every local prefix: WAN contact.
    final linked = await pair(0xe1, 0xe2, prefixesOf('192.168.7.5'));
    final peerPk = linked.peer.getIdentity();

    final (replayedFrom, dial) = await replayFirstMessage(
        InternetAddress.loopbackIPv4,
        peer: linked.peer,
        receiver: linked.receiver,
        receiverPort: linked.receiverPort);
    expect(linked.receiver.debugUdpPeerIdForAddress(replayedFrom),
        'wan/${hex(peerPk)}',
        reason: 'the replay made a session, on a path to where it came from');
    expect(recordedFor(linked.receiver, peerPk), (given, given));

    // The peer itself, from the address it holds, its path to the recorder
    // dropped.
    await dial;
    linked.peer.removeKnownPeer(linked.receiverId.publicKey);
    final arrived = arrival(linked.receiver, [1]);
    linked.peer.wan!.putPeerAddress(
        linked.receiverId.publicKey, '127.0.0.1:${linked.receiverPort}');
    await linked.peer.reconnectKnownPeers(reason: 'test');
    await linked.peer
        .send(linked.receiverId.publicKey, Uint8List.fromList([1]));
    await arrived;
    final own = '127.0.0.1:${linked.peerPort}';
    expect(recordedFor(linked.receiver, peerPk), (own, own));
  }, timeout: Timeout.none);

  test(
      'nor does a packet of the peer\'s LAN session, after the replay, record '
      'where the replay came from', () async {
    final interfaces =
        await NetworkInterface.list(type: InternetAddressType.IPv4);
    final own = [
      for (final interface in interfaces)
        for (final address in interface.addresses)
          if (!address.isLoopback && !address.isLinkLocal) address,
    ].firstOrNull;
    if (own == null) {
      markTestSkipped('needs an IPv4 address other than loopback');
      return;
    }
    // Loopback alone is local: the machine's own address is WAN contact.
    final linked = await pair(0xe3, 0xe4, prefixesOf('127.0.0.1'));
    final peerPk = linked.peer.getIdentity();
    linked.peer.debugResolveLanInstance(
        linked.receiverId.lanToken, '127.0.0.1:${linked.receiverPort}');
    await stateWhere(linked.receiver.store,
        (_) => linked.receiver.peerUnderlays(peerPk).contains(Underlay.lan));

    final (replayedFrom, _) = await replayFirstMessage(own,
        peer: linked.peer,
        receiver: linked.receiver,
        receiverPort: linked.receiverPort);
    expect(linked.receiver.debugUdpPeerIdForAddress(replayedFrom),
        'wan/${hex(peerPk)}');

    final arrived = arrival(linked.receiver, [2]);
    await linked.peer
        .send(linked.receiverId.publicKey, Uint8List.fromList([2]));
    await arrived;
    expect(linked.receiver.peerUnderlays(peerPk), [Underlay.lan]);
    expect(recordedFor(linked.receiver, peerPk), (given, given));
  }, timeout: Timeout.none);
}
