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
import 'package:grassroots_networking_core/src/models/underlay.dart';
import 'package:grassroots_networking_core/src/paths/path_order.dart';
import 'package:grassroots_networking_core/src/store/store.dart';
import 'package:grassroots_networking_core/src/transport/address_utils.dart';
import 'package:grassroots_networking_core/src/transport/ip_address_io.dart';
import 'package:grassroots_networking_core/src/transport/local_network.dart';

import 'event_waits.dart';
import 'fake_gatt_link.dart';

String hexOf(Uint8List key) =>
    key.map((byte) => byte.toRadixString(16).padLeft(2, '0')).join();

/// The platform channels a [GrassrootsNetwork] asks, answered; for `setUp`.
void mockPlatformChannels() {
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
}

/// The local network of 127.0.0.1 alone: IPv4 loopback is LAN contact, and
/// the machine's own address on its network is WAN contact.
final loopbackIsLan =
    localNetworkFromPrefixes([localPrefixOf(InternetAddress('127.0.0.1'))]);

/// Two full layers on one machine, each running the PAN, the LAN and the WAN,
/// [dialer] the deterministic initiator (the smaller key): the PAN over a
/// [FakeGattLink], the LAN over 127.0.0.1 and the WAN over the machine's own
/// IPv4 address, which [loopbackIsLan] does not hold.
class LinkedPair {
  LinkedPair._({
    required this.dialer,
    required this.callee,
    required this.calleeId,
    required this.gatt,
    required this.wanHost,
  });

  final GrassrootsNetwork dialer;
  final GrassrootsNetwork callee;
  final GrassrootsIdentity calleeId;
  final FakeGattLink gatt;

  /// The machine's own IPv4 address.
  final String wanHost;

  Uint8List get dialerPk => dialer.getIdentity();
  Uint8List get calleePk => callee.getIdentity();

  String lanAddressOf(GrassrootsNetwork layer) =>
      '127.0.0.1:${_portOf(layer)}';
  String wanAddressOf(GrassrootsNetwork layer) => '$wanHost:${_portOf(layer)}';

  /// The layers, known to each other and not yet connected; null, with the
  /// test marked skipped, on a machine with no IPv4 address but loopback.
  static Future<LinkedPair?> start(
    SodiumSumo sodium,
    int seedA,
    int seedB, {
    PathOrder order = const UnderlayOrder(),
    Future<LocalNetwork> Function()? dialerNetwork,
  }) async {
    final interfaces =
        await NetworkInterface.list(type: InternetAddressType.IPv4);
    final own = [
      for (final interface in interfaces)
        for (final address in interface.addresses)
          if (!address.isLoopback && !address.isLinkLocal) address,
    ].firstOrNull;
    if (own == null) {
      markTestSkipped('needs an IPv4 address other than loopback');
      return null;
    }
    final ids = [
      for (final seed in [seedA, seedB])
        await GrassrootsIdentity.create(
          keyPair: await Ed25519()
              .newKeyPairFromSeed(Uint8List.fromList(List.filled(32, seed))),
        ),
    ]..sort((x, y) => hexOf(x.publicKey).compareTo(hexOf(y.publicKey)));
    final gatt = FakeGattLink();
    final dialer = await _startLayer(sodium, ids.first, gatt.a, own,
        order: order, network: dialerNetwork);
    final callee = await _startLayer(sodium, ids.last, gatt.b, own);
    callee.putKnownPeer(ids.first.publicKey);
    dialer.putKnownPeer(ids.last.publicKey);
    return LinkedPair._(
        dialer: dialer,
        callee: callee,
        calleeId: ids.last,
        gatt: gatt,
        wanHost: own.address);
  }

  static Future<GrassrootsNetwork> _startLayer(
    SodiumSumo sodium,
    GrassrootsIdentity identity,
    FakeGattHost gatt,
    InternetAddress own, {
    PathOrder order = const UnderlayOrder(),
    Future<LocalNetwork> Function()? network,
  }) async {
    final hostsRead = Completer<void>();
    final layer = GrassrootsNetwork(
      identity: identity,
      underlays: Underlay.values.toSet(),
      store: Store<AppState>(appReducer, initialState: const AppState()),
      sodium: sodium,
      pathOrder: order,
      localHostAddressReader: () async {
        // Once the layer holds what this returns.
        Timer.run(() {
          if (!hostsRead.isCompleted) hostsRead.complete();
        });
        return [InternetAddress.loopbackIPv4, own];
      },
      localNetworkReader: network ?? () async => loopbackIsLan,
      config: const GrassrootsNetworkConfig(
        // No tick inside a test: the test drives the sweeps itself.
        announceInterval: Duration(minutes: 30),
      ),
    )..debugBluetooth = gatt.bluetooth;
    addTearDown(layer.dispose);
    expect(await layer.initialize(), isTrue);
    await layer.debugLocalNetworkRead;
    await hostsRead.future;
    return layer;
  }

  int _portOf(GrassrootsNetwork layer) => [
        for (final candidate in layer.debugLocalCandidates())
          parseAddressString(candidate)!,
      ]
          .firstWhere((address) =>
              address.ip.type.toInternetAddressType() ==
              InternetAddressType.IPv4)
          .port;

  /// Both layers hold each other reachable on [underlay], or neither does.
  Future<void> until(Underlay underlay, {required bool reachable}) async {
    await stateWhere(
        dialer.store,
        (_) =>
            dialer.peerUnderlays(calleePk).contains(underlay) == reachable);
    if (!reachable) return;
    await stateWhere(callee.store,
        (_) => callee.peerUnderlays(dialerPk).contains(underlay));
  }

  /// A leg opens, by the dialer, and its session.
  Future<void> connectPan() async {
    gatt.advertise(gatt.a, calleePk);
    await until(Underlay.pan, reachable: true);
  }

  /// The callee's instance resolves at its loopback address, and the dialer
  /// dials it.
  Future<void> connectLan() async {
    dialer.debugResolveLanInstance(calleeId.lanToken, lanAddressOf(callee));
    await until(Underlay.lan, reachable: true);
  }

  /// GLP gives the dialer the callee's address, and the dialer dials it.
  Future<void> connectWan() async {
    dialer.wan!.putPeerAddress(calleePk, wanAddressOf(callee));
    await dialer.debugSweepKnownPeers();
    await until(Underlay.wan, reachable: true);
  }

  Future<void> connectAll() async {
    await connectPan();
    await connectLan();
    await connectWan();
  }

  /// The dialer sends [payload]; the underlay it arrives over at the callee.
  Future<Underlay> deliver(List<int> payload,
      {Future<void> Function()? whileSending}) async {
    final arrived = Completer<Underlay>();
    callee.onMessageReceived =
        (sender, received, messageId, senderMessageId, underlay) {
      if (listEquals(received, payload) && !arrived.isCompleted) {
        arrived.complete(underlay);
      }
    };
    await dialer.send(calleePk, Uint8List.fromList(payload));
    await whileSending?.call();
    return arrived.future;
  }

  /// Every message the dialer sent has settled: each of its fragments was
  /// acknowledged.
  Future<void> settled() => stateWhere(
      dialer.store,
      (state) => state.messages.outgoingMessages.values.every((message) =>
          message.status == MessageStatus.sent ||
          message.status == MessageStatus.delivered));
}
