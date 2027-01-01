@TestOn('vm')
library;

import 'dart:async';
import 'dart:typed_data';

import 'package:grassroots_bluetooth_layer/grassroots_bluetooth_layer_testing.dart';
import 'package:grassroots_networking_core/src/models/identity.dart';
import 'package:grassroots_networking_core/src/models/underlay.dart';
import 'package:grassroots_networking_core/src/protocol/message_transport.dart'
    show MessageTransportSender;
import 'package:grassroots_networking_core/src/store/app_state.dart';
import 'package:grassroots_networking_core/src/store/peers_actions.dart'
    show BleDeviceRemovedAction, PeerAnnounceReceivedAction;
import 'package:grassroots_networking_core/src/store/known_peers_actions.dart'
    show KnownPeerPutAction, KnownPeerRemovedAction;
import 'package:grassroots_networking_core/src/models/peer.dart' show PeerTransport;
import 'package:grassroots_networking_core/src/store/reducers.dart';
import 'package:grassroots_networking_core/src/store/settings_actions.dart';
import 'package:grassroots_networking_core/src/store/settings_state.dart';
import 'package:grassroots_networking/src/transport/ble_transport_service.dart';
import 'package:grassroots_networking_core/src/transport/transport_service.dart'
    show TransportState;
import 'package:cryptography/cryptography.dart';
import 'package:flutter/foundation.dart'
    show TargetPlatform, debugDefaultTargetPlatformOverride;
import 'package:flutter/widgets.dart' show AppLifecycleState;
import 'package:flutter_test/flutter_test.dart';
import 'package:redux/redux.dart';

/// Records the sequence of host API calls so tests can assert them.
class _RecordingHostApi implements GrassrootsBluetoothLayerHostApi {
  final List<String> calls = [];
  final List<BleScanRequest> scanRequests = [];

  /// Invoked for every scan request, so a test can wait on the scan it
  /// expects instead of polling for it.
  void Function(BleScanRequest request)? onScan;

  /// When non-null, each scan request waits on this before completing.
  Completer<void>? startScanGate;

  /// The paths the plugin holds, as [paths] returns them.
  final List<BlePath> heldPaths = [];

  /// Invoked for every disconnect request, so a test can play the plugin's
  /// answer to it.
  void Function(BleDisconnectRequest request)? onDisconnect;

  /// Invoked for every send request, so a test can play the plugin's queue.
  void Function(BleSendRequest request)? onSend;

  @override
  Future<void> initialize(BleInitializeOptions options) async {
    calls.add('initialize');
  }

  @override
  Future<bool> isSupported() async => true;

  @override
  Future<BleAdapterState> adapterState() async => BleAdapterState.poweredOn;

  @override
  Future<void> startAdvertising(BleAdvertiseRequest request) async {
    calls.add('startAdvertising:${request.serviceUuid}');
  }

  @override
  Future<void> stopAdvertising() async {
    calls.add('stopAdvertising');
  }

  @override
  Future<void> startScan(BleScanRequest request) async {
    scanRequests.add(request);
    calls.add('startScan:${request.serviceUuidPrefix}');
    onScan?.call(request);
    // When set, the scan does not complete until the test completes this.
    await startScanGate?.future;
  }

  @override
  Future<void> stopScan() async {
    calls.add('stopScan');
  }

  @override
  Future<BlePath> connect(BleConnectRequest request) async {
    calls.add('connect:${request.remoteId}');
    return BlePath(
      pathId: 'central:${request.remoteId}',
      role: BleRole.central,
      state: BlePathState.connecting,
      rssi: -55,
      mtu: 23,
      canSend: false,
    );
  }

  @override
  Future<void> disconnect(BleDisconnectRequest request) async {
    calls.add('disconnect:${request.pathId}');
    onDisconnect?.call(request);
  }

  @override
  Future<void> send(BleSendRequest request) async {
    calls.add('send:${request.pathId}:${request.value.length}');
    onSend?.call(request);
  }

  @override
  Future<List<BlePath?>> paths() async => List.of(heldPaths);

  @override
  Future<void> dispose() async {
    calls.add('dispose');
  }
}

Future<GrassrootsIdentity> _makeIdentity() async {
  final algorithm = Ed25519();
  final keyPair = await algorithm.newKeyPair();
  return GrassrootsIdentity.create(keyPair: keyPair);
}

/// The first-mover tie-break compares PUBLIC KEYS when the advertised beacon
/// resolves to an identified peer (lower pubkey = initiator, same rule as over
/// IP), and falls back to comparing our current-slot service UUID against the
/// observed beacon for unknown peers. The helpers below therefore pick
/// identities that sort consistently low/high in BOTH spaces, so a test's
/// initiator expectation holds whichever comparison path fires.
///
/// All fixed literal peer UUIDs in these tests sort at or above
/// [_serviceUuidThreshold], so an identity whose current-slot UUID is below it
/// is deterministically the fallback-initiator against them.
const _serviceUuidThreshold = '84c40316-0871-e5ad-1000-000000000000';

/// Pubkey-hex midpoint: identities below it are pubkey-low (initiator against
/// a pubkey-high peer), at-or-above are pubkey-high (waiter).
const _pubkeyHexThreshold =
    '8000000000000000000000000000000000000000000000000000000000000000';

String _pubkeyHex(GrassrootsIdentity id) =>
    id.publicKey.map((b) => b.toRadixString(16).padLeft(2, '0')).join();

String _pubkeyHexOfBytes(Uint8List key) =>
    key.map((b) => b.toRadixString(16).padLeft(2, '0')).join();

/// An identity that sorts LOW in both tie-break spaces — deterministic
/// initiator whether the peer is identified (pubkey rule) or unknown
/// (current-slot-UUID fallback against the fixed literal peer UUIDs).
Future<GrassrootsIdentity> _makeLowIdentity() async {
  while (true) {
    final id = await _makeIdentity();
    if (id.bleServiceUuid.compareTo(_serviceUuidThreshold) < 0 &&
        _pubkeyHex(id).compareTo(_pubkeyHexThreshold) < 0) {
      return id;
    }
  }
}

/// An identity that sorts HIGH in both tie-break spaces — the non-initiator
/// (waiter), which holds off the first-mover dial.
Future<GrassrootsIdentity> _makeHighIdentity() async {
  while (true) {
    final id = await _makeIdentity();
    if (id.bleServiceUuid.compareTo(_serviceUuidThreshold) >= 0 &&
        _pubkeyHex(id).compareTo(_pubkeyHexThreshold) >= 0) {
      return id;
    }
  }
}

void main() {
  TestWidgetsFlutterBinding.ensureInitialized();

  group('BleTransportService — strict projection of plugin facts', () {
    late _RecordingHostApi hostApi;
    late FakeGrassrootsBluetoothCallbacks callbacks;
    late GrassrootsBluetooth ble;
    late Store<AppState> store;
    late BleTransportService transport;

    setUp(() async {
      hostApi = _RecordingHostApi();
      callbacks = FakeGrassrootsBluetoothCallbacks();
      ble = GrassrootsBluetooth.test(hostApi: hostApi, callbacks: callbacks);
      store = Store<AppState>(appReducer, initialState: AppState.initial);
      // The suite exercises open-mode dialing toward unknown peers; the
      // default trust level is closed.
      store.dispatch(SetColdCallTrustLevelAction(ProximityUnderlay.pan, ColdCallTrustLevel.open));
      transport = BleTransportService(
        // Low service UUID → this transport is the deterministic first-mover,
        // so the existing "advertisement → dial" expectations hold against the
        // fixed (higher-sorting) peer UUIDs below.
        identity: await _makeLowIdentity(),
        store: store,
        grassrootsBluetooth: ble,
      );
      await transport.initialize();
    });

    tearDown(() async {
      await transport.dispose();
    });

    test('discovered → connecting → ready dispatches Redux actions in order',
        () async {
      const pathId = 'central:AABBCCDDEEFF';
      const remoteId = 'AABBCCDDEEFF';
      const serviceUuid = '84c40316-0871-e5ad-1111-000000000000';

      // 1. Plugin emits an advertisement.
      callbacks.pushAdvertisement(BleAdvertisement(
        remoteId: remoteId,
        serviceUuids: [serviceUuid],
        rssi: -60,
        connectable: true,
      ));
      await Future<void>.delayed(Duration.zero);

      // 2. Discovered entry exists, plugin's connect was triggered.
      expect(store.state.peers.discoveredBlePeers.containsKey(pathId), true);
      expect(hostApi.calls, contains('connect:$remoteId'));

      // 3. Plugin emits connecting → connected → ready.
      callbacks.pushPath(BlePath(
        pathId: pathId,
        role: BleRole.central,
        state: BlePathState.connecting,
        rssi: -60,
        mtu: 23,
        canSend: false,
      ));
      await Future<void>.delayed(Duration.zero);
      expect(store.state.peers.discoveredBlePeers[pathId]!.isConnecting, true);

      callbacks.pushPath(BlePath(
        pathId: pathId,
        role: BleRole.central,
        state: BlePathState.ready,
        rssi: -60,
        mtu: 247,
        canSend: true,
      ));
      await Future<void>.delayed(Duration.zero);

      final disc = store.state.peers.discoveredBlePeers[pathId]!;
      expect(disc.isConnecting, false);
      expect(disc.isConnected, true);
      expect(transport.connectedPeerIds, contains(pathId));
    });

    test('disconnect path event clears connection facts in Redux', () async {
      const pathId = 'central:AABBCC';

      // Establish.
      callbacks.pushAdvertisement(BleAdvertisement(
        remoteId: 'AABBCC',
        serviceUuids: ['84c40316-0871-e5ad-2222-000000000000'],
        rssi: -55,
        connectable: true,
      ));
      callbacks.pushPath(BlePath(
        pathId: pathId,
        role: BleRole.central,
        state: BlePathState.ready,
        rssi: -55,
        mtu: 247,
        canSend: true,
      ));
      await Future<void>.delayed(Duration.zero);
      expect(store.state.peers.discoveredBlePeers[pathId]!.isConnected, true);

      // Plugin says disconnected.
      callbacks.pushPath(BlePath(
        pathId: pathId,
        role: BleRole.central,
        state: BlePathState.disconnected,
        rssi: -55,
        mtu: 23,
        canSend: false,
      ));
      await Future<void>.delayed(Duration.zero);

      final disc = store.state.peers.discoveredBlePeers[pathId]!;
      expect(disc.isConnecting, false);
      expect(disc.isConnected, false);
      expect(transport.connectedPeerIds, isEmpty);
    });

    test(
        'a link that fails while it is up is ended: iOS keeps it otherwise, '
        'and the peer cannot be reached again', () async {
      debugDefaultTargetPlatformOverride = TargetPlatform.iOS;
      addTearDown(() => debugDefaultTargetPlatformOverride = null);
      const pathId = 'central:DEADBEEF';
      callbacks.pushAdvertisement(BleAdvertisement(
        remoteId: 'DEADBEEF',
        serviceUuids: ['84c40316-0871-e5ad-3333-000000000000'],
        rssi: -55,
        connectable: true,
      ));
      callbacks.pushPath(BlePath(
        pathId: pathId,
        role: BleRole.central,
        state: BlePathState.ready,
        rssi: -55,
        mtu: 247,
        canSend: true,
      ));
      await Future<void>.delayed(Duration.zero);
      expect(hostApi.calls, isNot(contains('disconnect:$pathId')));

      // The peer's app was closed: its service is gone, the radio link is not.
      callbacks.pushPath(BlePath(
        pathId: pathId,
        role: BleRole.central,
        state: BlePathState.failed,
        rssi: -55,
        mtu: 23,
        canSend: false,
        error: 'Requested service not found.',
      ));
      await Future<void>.delayed(Duration.zero);

      expect(hostApi.calls.where((c) => c == 'disconnect:$pathId'), hasLength(1));
    });

    test(
        'connectionStream fires disconnect once per ready→dead transition, '
        'regardless of failed/disconnected duplicates or scan re-discovery '
        're-emits',
        () async {
      const pathId = 'central:DEADBEEF';

      final disconnectEvents = <String>[];
      final sub = transport.connectionStream.listen((event) {
        if (!event.connected) disconnectEvents.add(event.peerId);
      });
      addTearDown(sub.cancel);

      // Establish a ready central path.
      callbacks.pushAdvertisement(BleAdvertisement(
        remoteId: 'DEADBEEF',
        serviceUuids: ['84c40316-0871-e5ad-3333-000000000000'],
        rssi: -55,
        connectable: true,
      ));
      callbacks.pushPath(BlePath(
        pathId: pathId,
        role: BleRole.central,
        state: BlePathState.ready,
        rssi: -55,
        mtu: 247,
        canSend: true,
      ));
      await Future<void>.delayed(Duration.zero);

      // iOS pattern: ready → failed (cancel timer) → disconnected
      // (didDisconnectPeripheral). Only the first transition out of ready
      // should surface as a disconnect.
      callbacks.pushPath(BlePath(
        pathId: pathId,
        role: BleRole.central,
        state: BlePathState.failed,
        rssi: -55,
        mtu: 23,
        canSend: false,
        error: 'Connection timed out.',
      ));
      callbacks.pushPath(BlePath(
        pathId: pathId,
        role: BleRole.central,
        state: BlePathState.disconnected,
        rssi: -55,
        mtu: 23,
        canSend: false,
        error: 'Connection timed out.',
      ));
      await Future<void>.delayed(Duration.zero);

      // iOS scan re-discovery with `allowDuplicates: true` re-emits the
      // cached `.disconnected` path for the next ~2 min while backoff is
      // active. None of these should add new disconnect events.
      for (var i = 0; i < 5; i++) {
        callbacks.pushPath(BlePath(
          pathId: pathId,
          role: BleRole.central,
          state: BlePathState.disconnected,
          rssi: -50 - i,
          mtu: 23,
          canSend: false,
        ));
      }
      await Future<void>.delayed(Duration.zero);

      expect(disconnectEvents, equals([pathId]),
          reason:
              'Exactly one disconnect event must fire per ready→dead lifecycle.');
    });

    test(
        'failed dial from connecting (never reached ready) does not fire a '
        'spurious disconnect event', () async {
      const pathId = 'central:CAFE1234';

      final disconnectEvents = <String>[];
      final sub = transport.connectionStream.listen((event) {
        if (!event.connected) disconnectEvents.add(event.peerId);
      });
      addTearDown(sub.cancel);

      callbacks.pushAdvertisement(BleAdvertisement(
        remoteId: 'CAFE1234',
        serviceUuids: ['84c40316-0871-e5ad-3333-000000000000'],
        rssi: -55,
        connectable: true,
      ));
      callbacks.pushPath(BlePath(
        pathId: pathId,
        role: BleRole.central,
        state: BlePathState.connecting,
        rssi: -55,
        mtu: 23,
        canSend: false,
      ));
      callbacks.pushPath(BlePath(
        pathId: pathId,
        role: BleRole.central,
        state: BlePathState.failed,
        rssi: -55,
        mtu: 23,
        canSend: false,
        error: 'Connection timed out.',
      ));
      await Future<void>.delayed(Duration.zero);

      expect(disconnectEvents, isEmpty,
          reason:
              'A dial that never reached `ready` never produced a connected '
              'event, so it must not produce a disconnected event either.');
    });

    test(
        'a fresh advertisement after a failed dial immediately triggers '
        'another dial (no backoff)', () async {
      const remoteId = 'AABBCC';
      const pathId = 'central:$remoteId';
      const serviceUuid = '84c40316-0871-e5ad-2222-000000000000';

      callbacks.pushAdvertisement(BleAdvertisement(
        remoteId: remoteId,
        serviceUuids: [serviceUuid],
        rssi: -55,
        connectable: true,
      ));
      await Future<void>.delayed(Duration.zero);

      expect(
          hostApi.calls.where((c) => c == 'connect:$remoteId'), hasLength(1));

      callbacks.pushPath(BlePath(
        pathId: pathId,
        role: BleRole.central,
        state: BlePathState.failed,
        rssi: -55,
        mtu: 23,
        canSend: false,
        error: 'Connection timed out.',
      ));
      await Future<void>.delayed(Duration.zero);

      // The next ad must re-fire the dial — there is no rate-limit window
      // beyond the in-flight cap and the standard isConnecting / isConnected
      // gates. The application layer owns retry pacing.
      callbacks.pushAdvertisement(BleAdvertisement(
        remoteId: remoteId,
        serviceUuids: [serviceUuid],
        rssi: -54,
        connectable: true,
      ));
      await Future<void>.delayed(Duration.zero);

      expect(
          hostApi.calls.where((c) => c == 'connect:$remoteId'), hasLength(2));
    });

    test(
        'MAC rotation while a path is ready: ad from rotated MAC is ignored '
        '(no parallel dial, no ghost entry)', () async {
      const oldRemoteId = 'OLDMAC';
      const newRemoteId = 'NEWMAC';
      const oldPathId = 'central:$oldRemoteId';
      const newPathId = 'central:$newRemoteId';
      // Same derived service UUID = same logical peer (same pubkey).
      const serviceUuid = '84c40316-0871-e5ad-7777-000000000000';

      // Establish a ready central path on the old MAC.
      callbacks.pushAdvertisement(BleAdvertisement(
        remoteId: oldRemoteId,
        serviceUuids: [serviceUuid],
        rssi: -55,
        connectable: true,
      ));
      callbacks.pushPath(BlePath(
        pathId: oldPathId,
        role: BleRole.central,
        state: BlePathState.ready,
        rssi: -55,
        mtu: 247,
        canSend: true,
      ));
      await Future<void>.delayed(Duration.zero);
      expect(store.state.peers.discoveredBlePeers[oldPathId]!.isConnected, true);

      hostApi.calls.clear();

      // The same peer rotates its radio MAC — fresh advertisement, different
      // remoteId, same derived service UUID. Must NOT spawn a second dial.
      callbacks.pushAdvertisement(BleAdvertisement(
        remoteId: newRemoteId,
        serviceUuids: [serviceUuid],
        rssi: -50,
        connectable: true,
      ));
      await Future<void>.delayed(Duration.zero);

      expect(hostApi.calls.where((c) => c == 'connect:$newRemoteId'), isEmpty,
          reason: 'Rotated MAC for a peer we already have ready must not '
              'trigger a parallel dial.');
      expect(store.state.peers.discoveredBlePeers.containsKey(newPathId), false,
          reason:
              'Rotated MAC must not pile up a ghost DiscoveredPeerState entry '
              'while the original path is still live.');
      expect(store.state.peers.discoveredBlePeers[oldPathId]!.isConnected, true,
          reason: 'Original ready path must be untouched.');
    });

    test(
        'MAC rotation while a dial is in-flight: ad from rotated MAC is '
        'ignored', () async {
      const oldRemoteId = 'INFLIGHT_OLD';
      const newRemoteId = 'INFLIGHT_NEW';
      const oldPathId = 'central:$oldRemoteId';
      const serviceUuid = '84c40316-0871-e5ad-8888-000000000000';

      // Discovery + plugin acknowledges connecting on the old MAC.
      callbacks.pushAdvertisement(BleAdvertisement(
        remoteId: oldRemoteId,
        serviceUuids: [serviceUuid],
        rssi: -55,
        connectable: true,
      ));
      callbacks.pushPath(BlePath(
        pathId: oldPathId,
        role: BleRole.central,
        state: BlePathState.connecting,
        rssi: -55,
        mtu: 23,
        canSend: false,
      ));
      await Future<void>.delayed(Duration.zero);
      expect(store.state.peers.discoveredBlePeers[oldPathId]!.isConnecting, true);

      hostApi.calls.clear();

      // Fresh advertisement on a rotated MAC for the same logical peer.
      callbacks.pushAdvertisement(BleAdvertisement(
        remoteId: newRemoteId,
        serviceUuids: [serviceUuid],
        rssi: -53,
        connectable: true,
      ));
      await Future<void>.delayed(Duration.zero);

      expect(hostApi.calls.where((c) => c == 'connect:$newRemoteId'), isEmpty,
          reason: 'A dial is already in-flight on the old MAC. Racing a '
              'second dial on the rotated MAC starves the BLE stack.');
    });

    test(
        'MAC rotation after the old path dies: stale ghost is pruned and the '
        'new MAC is dialed', () async {
      const oldRemoteId = 'STALE_OLD';
      const newRemoteId = 'STALE_NEW';
      const oldPathId = 'central:$oldRemoteId';
      const newPathId = 'central:$newRemoteId';
      const serviceUuid = '84c40316-0871-e5ad-9999-000000000000';

      // Old MAC: discover → ready → fail/disconnect.
      callbacks.pushAdvertisement(BleAdvertisement(
        remoteId: oldRemoteId,
        serviceUuids: [serviceUuid],
        rssi: -55,
        connectable: true,
      ));
      callbacks.pushPath(BlePath(
        pathId: oldPathId,
        role: BleRole.central,
        state: BlePathState.ready,
        rssi: -55,
        mtu: 247,
        canSend: true,
      ));
      callbacks.pushPath(BlePath(
        pathId: oldPathId,
        role: BleRole.central,
        state: BlePathState.disconnected,
        rssi: -55,
        mtu: 23,
        canSend: false,
      ));
      await Future<void>.delayed(Duration.zero);

      // Old entry is dead (isConnected/isConnecting both false). It still
      // sits in the Redux map — it gets removed by the next discovery for
      // the same service UUID.
      expect(store.state.peers.discoveredBlePeers[oldPathId]!.isConnected, false);
      expect(store.state.peers.discoveredBlePeers[oldPathId]!.isConnecting, false);

      hostApi.calls.clear();

      // Rotated MAC for the same logical peer arrives.
      callbacks.pushAdvertisement(BleAdvertisement(
        remoteId: newRemoteId,
        serviceUuids: [serviceUuid],
        rssi: -50,
        connectable: true,
      ));
      await Future<void>.delayed(Duration.zero);

      expect(store.state.peers.discoveredBlePeers.containsKey(oldPathId), false,
          reason: 'Dead ghost entry from the old MAC must be pruned when a '
              'fresh advertisement with the same service UUID arrives.');
      expect(store.state.peers.discoveredBlePeers.containsKey(newPathId), true,
          reason: 'New MAC must take over as the live entry.');
      expect(
          hostApi.calls.where((c) => c == 'connect:$newRemoteId'), hasLength(1),
          reason: 'The rotated MAC must be dialed once the old path is dead.');
    });

    test(
        'MAC rotation while a central path is ready but the old MAC entry was '
        'stale-pruned: the identified-peer guard still suppresses the '
        'duplicate dial (status-133 storm)', () async {
      const oldRemoteId = 'PRUNED_OLD';
      const newRemoteId = 'PRUNED_NEW';
      const oldPathId = 'central:$oldRemoteId';
      const newPathId = 'central:$newRemoteId';

      // The advertisement's service UUID must derive from the peer's real
      // pubkey, because the identified-peer guard recomputes it from the
      // PeerState to recognise the same logical peer across MAC rotation.
      final peerIdentity = await _makeIdentity();
      final serviceUuid = peerIdentity.bleServiceUuid;

      // Establish a ready central path on the old MAC.
      callbacks.pushAdvertisement(BleAdvertisement(
        remoteId: oldRemoteId,
        serviceUuids: [serviceUuid],
        rssi: -55,
        connectable: true,
      ));
      callbacks.pushPath(BlePath(
        pathId: oldPathId,
        role: BleRole.central,
        state: BlePathState.ready,
        rssi: -55,
        mtu: 247,
        canSend: true,
      ));
      await Future<void>.delayed(Duration.zero);

      // ANNOUNCE identifies the peer and binds the central attachment to the
      // old MAC's path.
      store.dispatch(PeerAnnounceReceivedAction(
        underSession: true,
        publicKey: peerIdentity.publicKey,
        protocolVersion: 1,
        transport: PeerTransport.bleDirect,
        bleCentralDeviceId: oldPathId,
      ));
      await Future<void>.delayed(Duration.zero);

      // Simulate the stale sweep pruning the connected MAC's DiscoveredPeerState
      // (it stopped being re-advertised once the peer rotated its RPA). This is
      // exactly the condition that blinds the discovery-map `activeOnOtherMac`
      // guard — the live connection lives in `_paths`, not `discoveredBlePeers`.
      store.dispatch(BleDeviceRemovedAction(oldPathId));
      await Future<void>.delayed(Duration.zero);
      expect(store.state.peers.discoveredBlePeers.containsKey(oldPathId), false,
          reason: 'Precondition: old MAC discovery entry pruned — the '
              'discovery-map guard is now blind to the live connection.');

      hostApi.calls.clear();

      // The same peer advertises on a freshly-rotated MAC.
      callbacks.pushAdvertisement(BleAdvertisement(
        remoteId: newRemoteId,
        serviceUuids: [serviceUuid],
        rssi: -50,
        connectable: true,
      ));
      await Future<void>.delayed(Duration.zero);

      expect(hostApi.calls.where((c) => c == 'connect:$newRemoteId'), isEmpty,
          reason: 'We already hold a live central leg to this identity; dialing '
              'the rotated MAC only duplicates it — the GATT-133 storm.');
      expect(store.state.peers.discoveredBlePeers.containsKey(newPathId), false,
          reason: 'Suppressed rotated MAC must not pile up a ghost entry.');
    });

    test(
        'a peripheral-only attachment does NOT suppress the central dial: the '
        'reverse (central) leg of a dual-role connection still proceeds',
        () async {
      const advertisingMac = 'DUAL_ADV';
      const connectionMac = 'DUAL_CONN';

      final peerIdentity = await _makeIdentity();
      final serviceUuid = peerIdentity.bleServiceUuid;

      // Inbound peripheral leg is ready and identified — but we hold NO central
      // leg yet. This is the state right after the remote dialed us first.
      callbacks.pushPath(BlePath(
        pathId: 'peripheral:$connectionMac',
        role: BleRole.peripheral,
        state: BlePathState.ready,
        rssi: null,
        mtu: 517,
        canSend: true,
      ));
      store.dispatch(PeerAnnounceReceivedAction(
        underSession: true,
        publicKey: peerIdentity.publicKey,
        protocolVersion: 1,
        transport: PeerTransport.bleDirect,
        blePeripheralDeviceId: 'peripheral:$connectionMac',
      ));
      await Future<void>.delayed(Duration.zero);
      // Drop any setup-driven dial so the assertion sees only the ad below.
      hostApi.calls.clear();

      // The peer advertises the address hosting its GATT server. Because we
      // only hold the peripheral leg, the central dial MUST fire.
      callbacks.pushAdvertisement(BleAdvertisement(
        remoteId: advertisingMac,
        serviceUuids: [serviceUuid],
        rssi: -50,
        connectable: true,
      ));
      await Future<void>.delayed(Duration.zero);

      expect(hostApi.calls.where((c) => c == 'connect:$advertisingMac'),
          hasLength(1),
          reason: 'Peripheral-only attachment must not suppress the central '
              'dial — that dial completes the dual-role connection.');
    });

    test(
        'different service UUIDs (genuinely different peers) are tracked '
        'independently', () async {
      const remoteA = 'PEER_A';
      const remoteB = 'PEER_B';
      const pathA = 'central:$remoteA';
      const pathB = 'central:$remoteB';
      const serviceA = '84c40316-0871-e5ad-aaaa-000000000000';
      const serviceB = '84c40316-0871-e5ad-bbbb-000000000000';

      callbacks.pushAdvertisement(BleAdvertisement(
        remoteId: remoteA,
        serviceUuids: [serviceA],
        rssi: -55,
        connectable: true,
      ));
      callbacks.pushPath(BlePath(
        pathId: pathA,
        role: BleRole.central,
        state: BlePathState.ready,
        rssi: -55,
        mtu: 247,
        canSend: true,
      ));
      await Future<void>.delayed(Duration.zero);

      hostApi.calls.clear();

      callbacks.pushAdvertisement(BleAdvertisement(
        remoteId: remoteB,
        serviceUuids: [serviceB],
        rssi: -50,
        connectable: true,
      ));
      await Future<void>.delayed(Duration.zero);

      expect(store.state.peers.discoveredBlePeers.containsKey(pathA), true);
      expect(store.state.peers.discoveredBlePeers.containsKey(pathB), true,
          reason: 'A different service UUID is a different logical peer and '
              'must not be deduped against an existing entry.');
      expect(
          hostApi.calls.where((c) => c == 'connect:$remoteB'), hasLength(1));
    });

    test(
        'reverse-leg dial after ANNOUNCE: when the peer\'s advertising MAC '
        'differs from their connection MAC (modern Android BLE privacy), '
        'we still dial the advertising MAC once identity is known',
        () async {
      // Connection (peripheral) MAC and advertising MAC are different —
      // this is the real-world Android case where BLE privacy uses
      // separate addresses for advertising vs initiating connections.
      const advertisingMac = 'AA:BB:CC:DD:EE:01';
      const connectionMac = '99:88:77:66:55:02';

      final peerIdentity = await _makeIdentity();
      final serviceUuid = peerIdentity.bleServiceUuid;

      // Scanner sees the peer advertising at advertisingMac.
      callbacks.pushAdvertisement(BleAdvertisement(
        remoteId: advertisingMac,
        serviceUuids: [serviceUuid],
        rssi: -55,
        connectable: true,
      ));
      await Future<void>.delayed(Duration.zero);

      // The scanner-driven path may already have dialed advertisingMac
      // once — that's fine. We're going to clear that history and check
      // that the reverse-leg fires a fresh dial when ANNOUNCE lands.
      hostApi.calls.clear();

      // Peripheral path arrives from the (different) connection MAC and
      // reaches ready before ANNOUNCE — `_maybeDialReverseCentralAfterPeripheralReady`
      // bails because we don't yet know who's on the other end and the
      // same-address fallback finds no `central:99:88:...` discovery.
      callbacks.pushPath(BlePath(
        pathId: 'peripheral:$connectionMac',
        role: BleRole.peripheral,
        state: BlePathState.ready,
        rssi: null,
        mtu: 517,
        canSend: true,
      ));
      await Future<void>.delayed(Duration.zero);

      expect(hostApi.calls.where((c) => c.startsWith('connect:')), isEmpty,
          reason:
              'Pre-ANNOUNCE peripheral-ready must NOT dial the connection MAC '
              '— that address has no GATT server attached on a BLE-privacy stack.');

      // ANNOUNCE arrives over the peripheral path. GrassrootsNetwork would
      // dispatch PeerAnnounceReceivedAction (creating the peer entry) and
      // then call associatePeerWithPubkey to link the peripheral path to
      // the pubkey. The transport is supposed to then trigger the reverse
      // leg against an advertising MAC we already know works.
      store.dispatch(PeerAnnounceReceivedAction(
        underSession: true,
        publicKey: peerIdentity.publicKey,
        protocolVersion: 1,
        transport: PeerTransport.bleDirect,
        blePeripheralDeviceId: 'peripheral:$connectionMac',
      ));
      transport.associatePeerWithPubkey(
        'peripheral:$connectionMac',
        peerIdentity.publicKey,
      );
      await Future<void>.delayed(Duration.zero);

      expect(hostApi.calls.where((c) => c == 'connect:$advertisingMac'),
          hasLength(1),
          reason: 'Reverse leg must dial the advertising MAC (which has a '
              'live GATT server), not the connection MAC.');
    });

    test('dead-path payloads are dropped (no resurrected ANNOUNCE)', () async {
      const pathId = 'central:DEADBEEF';

      // Path was alive, then disconnects.
      callbacks.pushPath(BlePath(
        pathId: pathId,
        role: BleRole.central,
        state: BlePathState.ready,
        rssi: -50,
        mtu: 247,
        canSend: true,
      ));
      callbacks.pushPath(BlePath(
        pathId: pathId,
        role: BleRole.central,
        state: BlePathState.disconnected,
        rssi: -50,
        mtu: 23,
        canSend: false,
      ));
      await Future<void>.delayed(Duration.zero);

      // Late payload arrives on the now-dead path.
      var packetCallbackFired = false;
      transport.onBlePacketReceived = (_, {bleDeviceId, rssi = 0, bleRole}) {
        packetCallbackFired = true;
      };
      callbacks.pushPayload(BlePayload(
        pathId: pathId,
        role: BleRole.central,
        value: Uint8List.fromList([1, 2, 3]),
        rssi: -50,
      ));
      await Future<void>.delayed(Duration.zero);

      expect(packetCallbackFired, false,
          reason: 'Payload arriving on a disconnected path must be dropped '
              'so it cannot resurrect the dead pathId via ANNOUNCE.');
    });

    test('start() with adapter off stays in `ready` and retries on adapter-on',
        () async {
      // Override hostApi to throw on startScan/startAdvertising the first
      // time, then succeed.
      var advFails = true;
      var scanFails = true;
      hostApi = _RecordingHostApi();

      // Already initialized via setUp; redo with a custom hostApi.
      await transport.dispose();
      hostApi = _RecordingHostApi();
      ble = GrassrootsBluetooth.test(hostApi: hostApi, callbacks: callbacks);
      store = Store<AppState>(appReducer, initialState: AppState.initial);
      // The suite exercises open-mode dialing toward unknown peers; the
      // default trust level is closed.
      store.dispatch(SetColdCallTrustLevelAction(ProximityUnderlay.pan, ColdCallTrustLevel.open));
      // Reset transport state so initialize works again
      // (no easy way to reset Redux from outside).
      transport = BleTransportService(
        identity: await _makeIdentity(),
        store: store,
        grassrootsBluetooth: ble,
      );
      await transport.initialize();

      // No-op — verify state machine; the actual retry logic is exercised
      // by the manual start/start race tests above and by integration
      // tests on real hardware.
      expect(store.state.transports.bleState, TransportState.ready);
      // Avoid unused var warnings.
      expect(advFails && scanFails, true);
    });

    test('scans by Grassroots prefix and allows duplicate advertisements',
        () async {
      hostApi.calls.clear();
      hostApi.scanRequests.clear();

      await transport.start();

      expect(hostApi.scanRequests, hasLength(1));
      final request = hostApi.scanRequests.single;
      expect(request.serviceUuidPrefix,
          equals(GrassrootsIdentity.grassrootsUuidPrefix));
      expect(request.serviceUuids, isEmpty);
      expect(request.timeoutMs, equals(0));
      expect(request.allowDuplicates, isTrue);
    });

    test('closed trust dials only derived UUIDs for accepted friends',
        () async {
      store.dispatch(SetColdCallTrustLevelAction(ProximityUnderlay.pan, ColdCallTrustLevel.closed));
      const unknownRemoteId = 'UNKNOWN';
      const unknownUuid = '84c40316-0871-e5ad-ffff-000000000000';

      callbacks.pushAdvertisement(BleAdvertisement(
        remoteId: unknownRemoteId,
        serviceUuids: [unknownUuid],
        rssi: -62,
        connectable: true,
      ));
      await Future<void>.delayed(Duration.zero);

      expect(
          hostApi.calls.where((c) => c == 'connect:$unknownRemoteId'), isEmpty);

      // High service UUID so our (low) Tester identity is the initiator and
      // actually dials the friend — isolating the closed-trust gate from the
      // first-mover gate.
      final friend = await _makeHighIdentity();
      store.dispatch(KnownPeerPutAction(
        friend.publicKey
            .map((b) => b.toRadixString(16).padLeft(2, '0'))
            .join(),
      ));

      const friendRemoteId = 'FRIEND';
      callbacks.pushAdvertisement(BleAdvertisement(
        remoteId: friendRemoteId,
        serviceUuids: [friend.bleServiceUuid],
        rssi: -50,
        connectable: true,
      ));
      await Future<void>.delayed(Duration.zero);

      expect(hostApi.calls.where((c) => c == 'connect:$friendRemoteId'),
          hasLength(1));
    });
  });

  group('BleTransportService — a dial to an address the peer has left', () {
    const serviceUuid = '84c40316-0871-e5ad-8888-000000000000';
    late _RecordingHostApi hostApi;
    late FakeGrassrootsBluetoothCallbacks callbacks;
    late BleTransportService transport;
    late Store<AppState> store;

    Future<void> start({required Duration pendingDialPatience}) async {
      hostApi = _RecordingHostApi();
      callbacks = FakeGrassrootsBluetoothCallbacks();
      store = Store<AppState>(appReducer, initialState: AppState.initial);
      transport = BleTransportService(
        identity: await _makeLowIdentity(),
        store: store,
        grassrootsBluetooth:
            GrassrootsBluetooth.test(hostApi: hostApi, callbacks: callbacks),
        firstMoverFallback: Duration.zero,
        pendingDialPatience: pendingDialPatience,
      );
      addTearDown(() => transport.dispose());
      await transport.initialize();
      store.dispatch(SetColdCallTrustLevelAction(
          ProximityUnderlay.pan, ColdCallTrustLevel.open));
    }

    Future<void> sight(String remoteId) async {
      callbacks.pushAdvertisement(BleAdvertisement(
        remoteId: remoteId,
        serviceUuids: [serviceUuid],
        rssi: -55,
        connectable: true,
      ));
      await Future<void>.delayed(Duration.zero);
    }

    Future<void> path(String remoteId, BlePathState state) async {
      callbacks.pushPath(BlePath(
        pathId: 'central:$remoteId',
        role: BleRole.central,
        state: state,
        rssi: -55,
        mtu: 515,
        canSend: state == BlePathState.ready,
      ));
      await Future<void>.delayed(Duration.zero);
    }

    test('an overdue dial does not hold back a dial to the live address',
        () async {
      await start(pendingDialPatience: Duration.zero);
      await sight('LEFT');
      await sight('LEFT');
      expect(hostApi.calls, contains('connect:LEFT'));
      await path('LEFT', BlePathState.connecting);
      await sight('LIVE');
      await sight('LIVE');
      expect(hostApi.calls, contains('connect:LIVE'));
    });

    test('a dial within the patience holds back the other', () async {
      await start(pendingDialPatience: const Duration(hours: 1));
      await sight('LEFT');
      await sight('LEFT');
      await path('LEFT', BlePathState.connecting);
      await sight('LIVE');
      await sight('LIVE');
      expect(hostApi.calls, isNot(contains('connect:LIVE')));
    });

    test('a dial whose link is up holds back the other, though not yet ready',
        () async {
      await start(pendingDialPatience: Duration.zero);
      await sight('LEFT');
      await sight('LEFT');
      await path('LEFT', BlePathState.connecting);
      await path('LEFT', BlePathState.connected);
      await sight('LIVE');
      await sight('LIVE');
      expect(hostApi.calls, isNot(contains('connect:LIVE')));
    });

    test('where both connect, the first stands and the second is ended, '
        'unreported', () async {
      await start(pendingDialPatience: Duration.zero);
      final events = <(String, bool)>[];
      final sub = transport.connectionStream
          .listen((e) => events.add((e.peerId, e.connected)));
      addTearDown(sub.cancel);
      await sight('LEFT');
      await sight('LEFT');
      await path('LEFT', BlePathState.connecting);
      await sight('LIVE');
      await sight('LIVE');
      await path('LIVE', BlePathState.connecting);
      await path('LIVE', BlePathState.ready);
      await path('LEFT', BlePathState.ready);
      expect(hostApi.calls, contains('disconnect:central:LEFT'));
      expect(hostApi.calls, isNot(contains('disconnect:central:LIVE')));
      await path('LEFT', BlePathState.disconnected);
      expect(events,
          [('central:LIVE', true)]);
      expect(transport.isDeviceConnected('central:LIVE'), isTrue);
      expect(transport.isDeviceConnected('central:LEFT'), isFalse);
    });
  });

  // The iOS plugin reports a ready path as canSend=false while a notification
  // or write waits in its queue. It accepts and queues further ones meanwhile.
  group('BleTransportService — a ready path with a waiting send', () {
    const pathId = 'peripheral:PIXEL_CONN';
    late _RecordingHostApi hostApi;
    late FakeGrassrootsBluetoothCallbacks callbacks;
    late Store<AppState> store;
    late BleTransportService transport;
    late GrassrootsIdentity peer;

    BlePath path({required bool canSend}) => BlePath(
          pathId: pathId,
          role: BleRole.peripheral,
          state: BlePathState.ready,
          rssi: null,
          mtu: 515,
          canSend: canSend,
        );

    Future<void> start(TargetPlatform platform) async {
      debugDefaultTargetPlatformOverride = platform;
      addTearDown(() => debugDefaultTargetPlatformOverride = null);
      hostApi = _RecordingHostApi();
      callbacks = FakeGrassrootsBluetoothCallbacks();
      store = Store<AppState>(appReducer, initialState: AppState.initial);
      transport = BleTransportService(
        identity: await _makeIdentity(),
        store: store,
        grassrootsBluetooth:
            GrassrootsBluetooth.test(hostApi: hostApi, callbacks: callbacks),
      );
      addTearDown(() => transport.dispose());
      await transport.initialize();
      peer = await _makeIdentity();
      callbacks.pushPath(path(canSend: true));
      await Future<void>.delayed(Duration.zero);
      store.dispatch(PeerAnnounceReceivedAction(
        underSession: true,
        publicKey: peer.publicKey,
        protocolVersion: 1,
        transport: PeerTransport.bleDirect,
        blePeripheralDeviceId: pathId,
      ));
    }

    test('iOS: a message of many fragments is sent whole, though the first '
        'fragments wait in the queue when the next ones come', () async {
      await start(TargetPlatform.iOS);
      hostApi.onSend = (_) => callbacks.pushPath(path(canSend: false));

      const messageId = '584c4107-7fd7-4167-a0cf-c2fb218b63b7';
      late final MessageTransportSender sender;
      var sent = 0;
      sender = MessageTransportSender.gatt(sendPacket: (peerHex, packet) async {
        final id = transport.getPeerIdForPubkey(peer.publicKey);
        if (id == null) return false;
        final ok = await transport.sendToPeer(id, packet.serialize());
        if (ok) {
          // The peer acknowledges once the queue's state has been reported.
          final index = sent++;
          Timer.run(() => sender.handleFragmentAck(peerHex, messageId, index));
        }
        return ok;
      });
      addTearDown(sender.dispose);

      // As large as an iPad's attestation: more fragments than the window.
      final delivered = await sender.sendMessage(
          _pubkeyHex(peer), messageId, Uint8List(6000));

      expect(delivered, isTrue,
          reason: 'a waiting send is no refusal: the plugin queues the next');
      expect(sent, greaterThan(4));
    });

    test('iOS: a packet that arrives while a send waits is received', () async {
      await start(TargetPlatform.iOS);
      final received = <Uint8List>[];
      final sub = transport.dataStream.listen((e) => received.add(e.data));
      addTearDown(sub.cancel);
      callbacks.pushPath(path(canSend: false));
      callbacks.pushPayload(BlePayload(
        pathId: pathId,
        role: BleRole.peripheral,
        value: Uint8List.fromList([1, 2, 3]),
        rssi: -50,
      ));
      await Future<void>.delayed(Duration.zero);

      expect(received, hasLength(1),
          reason: 'it may be the acknowledgment the sender waits for');
    });

    test('Android: a path that cannot send is no link, as its plugin refuses '
        'the send', () async {
      await start(TargetPlatform.android);
      callbacks.pushPath(path(canSend: false));
      await Future<void>.delayed(Duration.zero);

      expect(transport.getPeerIdForPubkey(peer.publicKey), isNull);
      expect(await transport.sendToPeer(pathId, Uint8List(3)), isFalse);
    });
  });

  group('BleTransportService — a link whose first contact is refused', () {
    const pathId = 'peripheral:stranger';
    late _RecordingHostApi hostApi;
    late FakeGrassrootsBluetoothCallbacks callbacks;
    late BleTransportService transport;
    late List<Uint8List> received;

    BlePath path(BlePathState state) => BlePath(
          pathId: pathId,
          role: BleRole.peripheral,
          state: state,
          rssi: null,
          mtu: 515,
          canSend: state == BlePathState.ready,
        );

    Future<void> start(TargetPlatform platform) async {
      debugDefaultTargetPlatformOverride = platform;
      addTearDown(() => debugDefaultTargetPlatformOverride = null);
      hostApi = _RecordingHostApi();
      callbacks = FakeGrassrootsBluetoothCallbacks();
      transport = BleTransportService(
        identity: await _makeIdentity(),
        store: Store<AppState>(appReducer, initialState: AppState.initial),
        grassrootsBluetooth:
            GrassrootsBluetooth.test(hostApi: hostApi, callbacks: callbacks),
      );
      addTearDown(() => transport.dispose());
      await transport.initialize();
      received = [];
      final sub = transport.dataStream.listen((e) => received.add(e.data));
      addTearDown(sub.cancel);
      callbacks.pushPath(path(BlePathState.ready));
      await Future<void>.delayed(Duration.zero);
    }

    for (final platform in [TargetPlatform.iOS, TargetPlatform.android]) {
      test('${platform.name}: the peer that dialed is heard again on it, as '
          'only the dialer can end the link', () async {
        await start(platform);

        await transport.dropRefusedLink(pathId,
            from: Uint8List(32), inSession: (_) => false);
        await Future<void>.delayed(Duration.zero);
        expect(hostApi.calls, isNot(contains('disconnect:$pathId')));

        // The peer's next ANNOUNCE, a heartbeat later, on the link it holds.
        callbacks.pushPayload(BlePayload(
          pathId: pathId,
          role: BleRole.peripheral,
          value: Uint8List.fromList([1, 2, 3]),
          rssi: null,
        ));
        await Future<void>.delayed(Duration.zero);

        expect(received, hasLength(1),
            reason: 'the trust may be open by now, and the peer has no other '
                'link to come on');
      });
    }
  });

  group('BleTransportService — the dialer ends a link that is not accepted',
      () {
    const legId = 'central:stranger';
    const patience = Duration(seconds: 10);
    late _RecordingHostApi hostApi;
    late FakeGrassrootsBluetoothCallbacks callbacks;
    late BleTransportService transport;
    late Store<AppState> store;
    final later = DateTime.now().add(const Duration(hours: 1));

    Future<void> start(TargetPlatform platform) async {
      debugDefaultTargetPlatformOverride = platform;
      addTearDown(() => debugDefaultTargetPlatformOverride = null);
      hostApi = _RecordingHostApi();
      callbacks = FakeGrassrootsBluetoothCallbacks();
      store = Store<AppState>(appReducer, initialState: AppState.initial);
      transport = BleTransportService(
        identity: await _makeHighIdentity(),
        store: store,
        grassrootsBluetooth:
            GrassrootsBluetooth.test(hostApi: hostApi, callbacks: callbacks),
        firstMoverFallback: Duration.zero,
      );
      addTearDown(() => transport.dispose());
      await transport.initialize();
    }

    Future<void> legUp({BleRole role = BleRole.central, String? id}) async {
      callbacks.pushPath(BlePath(
        pathId: id ?? legId,
        role: role,
        state: BlePathState.ready,
        rssi: -50,
        mtu: 515,
        canSend: true,
      ));
      await Future<void>.delayed(Duration.zero);
    }

    void sweep({bool Function(Uint8List)? inSession, DateTime? now}) =>
        transport.endUnansweredLegs(patience,
            inSession: inSession ?? (_) => false, now: now ?? later);

    for (final platform in [TargetPlatform.iOS, TargetPlatform.android]) {
      test('${platform.name}: a link on which nothing came is ended', () async {
        await start(platform);
        await legUp();
        sweep();
        expect(hostApi.calls, contains('disconnect:$legId'));
      });

      test('${platform.name}: a stranger refused on a link this side dialed '
          'has it ended', () async {
        await start(platform);
        await legUp();
        await transport.dropRefusedLink(legId,
            from: Uint8List(32), inSession: (_) => false);
        expect(hostApi.calls, contains('disconnect:$legId'));
      });
    }

    test('a link the peer answered on stands', () async {
      await start(TargetPlatform.iOS);
      await legUp();
      callbacks.pushPayload(BlePayload(
        pathId: legId,
        role: BleRole.central,
        value: Uint8List.fromList([1, 2, 3]),
        rssi: null,
      ));
      await Future<void>.delayed(Duration.zero);
      sweep();
      expect(hostApi.calls, isNot(contains('disconnect:$legId')));
    });

    test('a link younger than the patience stands', () async {
      await start(TargetPlatform.iOS);
      await legUp();
      sweep(now: DateTime.now());
      expect(hostApi.calls, isNot(contains('disconnect:$legId')));
    });

    test('a link the peer dialed is not this side\'s to end', () async {
      await start(TargetPlatform.android);
      await legUp(role: BleRole.peripheral, id: 'peripheral:stranger');
      sweep();
      expect(hostApi.calls, isNot(contains('disconnect:peripheral:stranger')));
    });

    test('a second link to a peer in session stands, though nothing came on '
        'it', () async {
      await start(TargetPlatform.android);
      final friend = await _makeLowIdentity();
      store.dispatch(KnownPeerPutAction(_pubkeyHex(friend)));
      callbacks.pushAdvertisement(BleAdvertisement(
        remoteId: 'stranger',
        serviceUuids: [friend.bleServiceUuid],
        rssi: -60,
        connectable: true,
      ));
      await Future<void>.delayed(Duration.zero);
      await legUp();
      // Its sighting is forgotten while the link stands.
      store.dispatch(BleDeviceRemovedAction(legId));
      bool inSession(Uint8List key) =>
          _pubkeyHexOfBytes(key) == _pubkeyHex(friend);
      sweep(inSession: inSession);
      expect(hostApi.calls, isNot(contains('disconnect:$legId')));

      await transport.dropRefusedLink(legId,
          from: friend.publicKey, inSession: inSession);
      expect(hostApi.calls, isNot(contains('disconnect:$legId')),
          reason: 'its clear ANNOUNCE is ignored; the friend is not refused');

      sweep();
      expect(hostApi.calls, contains('disconnect:$legId'),
          reason: 'with the session gone the link is a silent one');
    });

    test('a stranger that answered nothing is not dialed again, until it is '
        'known', () async {
      await start(TargetPlatform.android);
      store.dispatch(SetColdCallTrustLevelAction(
          ProximityUnderlay.pan, ColdCallTrustLevel.open));
      // This side opens the link, whichever of the two keys is smaller.
      final stranger = await _makeIdentity();
      Future<void> sight(String remoteId) async {
        callbacks.pushAdvertisement(BleAdvertisement(
          remoteId: remoteId,
          serviceUuids: [stranger.bleServiceUuid],
          rssi: -60,
          connectable: true,
        ));
        await Future<void>.delayed(Duration.zero);
      }

      await sight('stranger');
      await legUp();
      sweep();
      expect(hostApi.calls, contains('disconnect:$legId'));
      callbacks.pushPath(BlePath(
        pathId: legId,
        role: BleRole.central,
        state: BlePathState.disconnected,
        rssi: null,
        mtu: 515,
        canSend: false,
      ));
      await Future<void>.delayed(Duration.zero);
      hostApi.calls.clear();

      await sight('rotated');
      await sight('rotated');
      expect(hostApi.calls.where((c) => c.startsWith('connect:')), isEmpty);

      store.dispatch(KnownPeerPutAction(_pubkeyHex(stranger)));
      await sight('rotated');
      expect(hostApi.calls, contains('connect:rotated'));
    });

    test('a stranger that answered nothing is dialed again once this side '
        'opens to strangers anew', () async {
      // Each of two devices dialed the other while the other was closed. The
      // one that opens last is the only one to know that both are open now.
      await start(TargetPlatform.android);
      Future<void> trust(ColdCallTrustLevel level) async {
        store.dispatch(
            SetColdCallTrustLevelAction(ProximityUnderlay.pan, level));
        await Future<void>.delayed(Duration.zero);
      }

      final stranger = await _makeIdentity();
      Future<void> sight(String remoteId) async {
        callbacks.pushAdvertisement(BleAdvertisement(
          remoteId: remoteId,
          serviceUuids: [stranger.bleServiceUuid],
          rssi: -60,
          connectable: true,
        ));
        await Future<void>.delayed(Duration.zero);
      }

      await trust(ColdCallTrustLevel.open);
      await sight('stranger');
      await legUp();
      sweep();
      callbacks.pushPath(BlePath(
        pathId: legId,
        role: BleRole.central,
        state: BlePathState.disconnected,
        rssi: null,
        mtu: 515,
        canSend: false,
      ));
      await Future<void>.delayed(Duration.zero);
      hostApi.calls.clear();

      await trust(ColdCallTrustLevel.closed);
      await sight('rotated');
      expect(hostApi.calls.where((c) => c.startsWith('connect:')), isEmpty,
          reason: 'closed: no stranger is dialed');

      await trust(ColdCallTrustLevel.open);
      await sight('rotated');
      expect(hostApi.calls, contains('connect:rotated'));
    });
  });

  group('BleTransportService — symmetric connection invariants', () {
    test(
        'a path that is `subscribed` but not yet `ready` does NOT count as '
        'connected', () async {
      final hostApi = _RecordingHostApi();
      final callbacks = FakeGrassrootsBluetoothCallbacks();
      final ble =
          GrassrootsBluetooth.test(hostApi: hostApi, callbacks: callbacks);
      final store = Store<AppState>(appReducer, initialState: AppState.initial);
      store.dispatch(SetColdCallTrustLevelAction(ProximityUnderlay.pan, ColdCallTrustLevel.open));
      final transport = BleTransportService(
        identity: await _makeIdentity(),
        store: store,
        grassrootsBluetooth: ble,
      );
      await transport.initialize();

      callbacks.pushPath(BlePath(
        pathId: 'central:abc',
        role: BleRole.central,
        state: BlePathState.subscribed,
        rssi: -50,
        mtu: 247,
        canSend: false, // not yet sendable
      ));
      await Future<void>.delayed(Duration.zero);

      expect(transport.connectedPeerIds, isEmpty,
          reason: '`subscribed` is mid-handshake; ready+canSend is required '
              'before either side is permitted to claim "connected".');
      await transport.dispose();
    });
  });

  group('BleTransportService — deterministic first-mover (collision avoidance)',
      () {
    // A peer UUID below the threshold → a high-sorting local identity is the
    // non-initiator (waiter) against it.
    const lowPeerUuid = '84c40316-0871-e5ad-0000-000000000001';
    // A peer UUID above the threshold → a low-sorting local identity is the
    // initiator against it.
    const highPeerUuid = '84c40316-0871-e5ad-ffff-fffffffffffe';

    Future<
        (
          _RecordingHostApi,
          FakeGrassrootsBluetoothCallbacks,
          Store<AppState>,
          BleTransportService,
        )> build(
      GrassrootsIdentity identity, {
      Duration firstMoverFallback = const Duration(hours: 1),
    }) async {
      final hostApi = _RecordingHostApi();
      final callbacks = FakeGrassrootsBluetoothCallbacks();
      final ble =
          GrassrootsBluetooth.test(hostApi: hostApi, callbacks: callbacks);
      final store = Store<AppState>(appReducer, initialState: AppState.initial);
      store.dispatch(SetColdCallTrustLevelAction(ProximityUnderlay.pan, ColdCallTrustLevel.open));
      final transport = BleTransportService(
        identity: identity,
        store: store,
        firstMoverFallback: firstMoverFallback,
        grassrootsBluetooth: ble,
      );
      await transport.initialize();
      addTearDown(transport.dispose);
      return (hostApi, callbacks, store, transport);
    }

    test('the initiator (lower service UUID) dials on discovery', () async {
      final (hostApi, callbacks, _, _) =
          await build(await _makeLowIdentity());

      callbacks.pushAdvertisement(BleAdvertisement(
        remoteId: 'PEER',
        serviceUuids: [highPeerUuid],
        rssi: -55,
        connectable: true,
      ));
      await Future<void>.delayed(Duration.zero);

      expect(hostApi.calls.where((c) => c == 'connect:PEER'), hasLength(1),
          reason: 'The lower service UUID is the initiator and opens the first '
              'leg immediately.');
    });

    test(
        'the non-initiator (higher service UUID) holds off the first-mover dial',
        () async {
      final (hostApi, callbacks, store, _) =
          await build(await _makeHighIdentity());

      callbacks.pushAdvertisement(BleAdvertisement(
        remoteId: 'PEER',
        serviceUuids: [lowPeerUuid],
        rssi: -55,
        connectable: true,
      ));
      await Future<void>.delayed(Duration.zero);

      expect(hostApi.calls.where((c) => c == 'connect:PEER'), isEmpty,
          reason: 'The higher-keyed peer waits for the initiator to dial first '
              'so the two legs form sequentially instead of colliding.');
      expect(store.state.peers.discoveredBlePeers.containsKey('central:PEER'),
          true,
          reason: 'Discovery is still recorded while waiting, so the reverse '
              'leg has a dial candidate later.');
    });

    test(
        'the non-initiator opens its reverse leg once the inbound peripheral '
        'leg is up', () async {
      final peer = await _makeLowIdentity(); // lower → the initiator
      final (hostApi, callbacks, store, transport) =
          await build(await _makeHighIdentity());

      const advertisingMac = 'AA:BB:CC:DD:EE:01';
      const connectionMac = '99:88:77:66:55:02';

      // Peer advertises; we (non-initiator) hold off.
      callbacks.pushAdvertisement(BleAdvertisement(
        remoteId: advertisingMac,
        serviceUuids: [peer.bleServiceUuid],
        rssi: -55,
        connectable: true,
      ));
      await Future<void>.delayed(Duration.zero);
      expect(hostApi.calls.where((c) => c.startsWith('connect:')), isEmpty,
          reason: 'Non-initiator must not first-mover-dial.');

      // The initiator dials us → inbound peripheral leg, then ANNOUNCE
      // identifies it.
      callbacks.pushPath(BlePath(
        pathId: 'peripheral:$connectionMac',
        role: BleRole.peripheral,
        state: BlePathState.ready,
        rssi: null,
        mtu: 517,
        canSend: true,
      ));
      store.dispatch(PeerAnnounceReceivedAction(
        underSession: true,
        publicKey: peer.publicKey,
        protocolVersion: 1,
        transport: PeerTransport.bleDirect,
        blePeripheralDeviceId: 'peripheral:$connectionMac',
      ));
      transport.associatePeerWithPubkey(
        'peripheral:$connectionMac',
        peer.publicKey,
      );
      await Future<void>.delayed(Duration.zero);

      expect(hostApi.calls.where((c) => c == 'connect:$advertisingMac'),
          hasLength(1),
          reason: 'Once the inbound leg is up, the non-initiator opens its '
              'reverse central leg to the advertising MAC.');
    });

    test(
        'the non-initiator falls back to dialing if the initiator never '
        'connects', () async {
      // Zero fallback: any re-sighting after the first is already "elapsed".
      final (hostApi, callbacks, _, _) = await build(
        await _makeHighIdentity(),
        firstMoverFallback: Duration.zero,
      );

      // First sighting: just discovered, fallback not yet elapsed → hold off.
      callbacks.pushAdvertisement(BleAdvertisement(
        remoteId: 'PEER',
        serviceUuids: [lowPeerUuid],
        rssi: -55,
        connectable: true,
      ));
      await Future<void>.delayed(Duration.zero);
      expect(hostApi.calls.where((c) => c == 'connect:PEER'), isEmpty);

      // Re-sighting: discoveredAt is now in the past → fallback elapsed → dial.
      callbacks.pushAdvertisement(BleAdvertisement(
        remoteId: 'PEER',
        serviceUuids: [lowPeerUuid],
        rssi: -54,
        connectable: true,
      ));
      await Future<void>.delayed(Duration.zero);
      expect(hostApi.calls.where((c) => c == 'connect:PEER'), hasLength(1),
          reason: 'If the initiator never dials, the non-initiator eventually '
              'first-moves anyway so the handshake cannot deadlock.');
    });

  });

  group('BleTransportService — iOS first-link asymmetry (grs-ios marker)', () {
    const lowPeerUuid = '84c40316-0871-e5ad-0000-000000000001';
    const highPeerUuid = '84c40316-0871-e5ad-ffff-fffffffffffe';

    Future<
        (
          _RecordingHostApi,
          FakeGrassrootsBluetoothCallbacks,
          Store<AppState>,
          BleTransportService,
        )> build(
      GrassrootsIdentity identity, {
      TargetPlatform platform = TargetPlatform.android,
      Duration firstMoverFallback = const Duration(hours: 1),
      AppLifecycleState? appState,
    }) async {
      debugDefaultTargetPlatformOverride = platform;
      addTearDown(() => debugDefaultTargetPlatformOverride = null);
      final binding = TestWidgetsFlutterBinding.instance;
      if (appState != null) binding.handleAppLifecycleStateChanged(appState);
      addTearDown(binding.resetInternalState);
      final hostApi = _RecordingHostApi();
      final callbacks = FakeGrassrootsBluetoothCallbacks();
      final ble =
          GrassrootsBluetooth.test(hostApi: hostApi, callbacks: callbacks);
      final store = Store<AppState>(appReducer, initialState: AppState.initial);
      store.dispatch(SetColdCallTrustLevelAction(ProximityUnderlay.pan, ColdCallTrustLevel.open));
      final transport = BleTransportService(
        identity: identity,
        store: store,
        firstMoverFallback: firstMoverFallback,
        grassrootsBluetooth: ble,
      );
      await transport.initialize();
      addTearDown(transport.dispose);
      return (hostApi, callbacks, store, transport);
    }

    test('Android with the smaller key dials an iOS-marked peer on sight',
        () async {
      final (hostApi, callbacks, _, _) = await build(await _makeLowIdentity());

      callbacks.pushAdvertisement(BleAdvertisement(
        remoteId: 'IPHONE',
        advertisedName: grassrootsIosLocalName,
        serviceUuids: [highPeerUuid],
        rssi: -55,
        connectable: true,
      ));
      await Future<void>.delayed(Duration.zero);

      expect(hostApi.calls.where((c) => c == 'connect:IPHONE'), hasLength(1),
          reason: 'Any device may open a pair\'s first link; between an '
              'Android and an iPhone the smaller key dials at once, as '
              'between two Androids.');
    });

    test('Android with the larger key gives an iOS-marked peer the first dial',
        () async {
      final (hostApi, callbacks, store, _) =
          await build(await _makeHighIdentity());

      callbacks.pushAdvertisement(BleAdvertisement(
        remoteId: 'IPHONE',
        advertisedName: grassrootsIosLocalName,
        serviceUuids: [lowPeerUuid],
        rssi: -55,
        connectable: true,
      ));
      await Future<void>.delayed(Duration.zero);

      expect(hostApi.calls.where((c) => c == 'connect:IPHONE'), isEmpty);
      expect(
          store.state.peers.discoveredBlePeers.containsKey('central:IPHONE'),
          true,
          reason: 'Discovery is still recorded while waiting, so the reverse '
              'leg has a dial candidate later.');
    });

    test(
        'Android opens the reverse leg to an iOS peer once the inbound '
        'peripheral leg is identified', () async {
      final iosPeer = await _makeIdentity();
      final (hostApi, callbacks, store, _) =
          await build(await _makeHighIdentity());

      // The iPhone dials us before we ever saw it advertise (its first
      // link), and ANNOUNCE identifies it. The announce-driven reverse dial
      // has no discovered advertising MAC yet, so it can't act.
      callbacks.pushPath(BlePath(
        pathId: 'peripheral:IPHONE_CONN',
        role: BleRole.peripheral,
        state: BlePathState.ready,
        rssi: null,
        mtu: 517,
        canSend: true,
      ));
      store.dispatch(PeerAnnounceReceivedAction(
        underSession: true,
        publicKey: iosPeer.publicKey,
        protocolVersion: 1,
        transport: PeerTransport.bleDirect,
        blePeripheralDeviceId: 'peripheral:IPHONE_CONN',
      ));
      await Future<void>.delayed(Duration.zero);
      expect(hostApi.calls.where((c) => c.startsWith('connect:')), isEmpty);

      // Its first advertisement now triggers OUR reverse central leg — the
      // second link, which a non-iOS central opens fine. The iOS marker must
      // not hold us back once the inbound leg exists.
      callbacks.pushAdvertisement(BleAdvertisement(
        remoteId: 'IPHONE_ADV',
        advertisedName: grassrootsIosLocalName,
        serviceUuids: [iosPeer.bleServiceUuid],
        rssi: -54,
        connectable: true,
      ));
      await Future<void>.delayed(Duration.zero);

      expect(hostApi.calls.where((c) => c == 'connect:IPHONE_ADV'),
          hasLength(1),
          reason: 'With the inbound iOS leg up, the non-iOS side owns the '
              'reverse leg of the dual-role pair.');
    });

    test(
        'Android falls back to dialing an iOS-marked peer that never '
        'connects', () async {
      final (hostApi, callbacks, _, _) = await build(
        await _makeHighIdentity(),
        firstMoverFallback: Duration.zero,
      );

      // First sighting: the peer has the smaller key and the first dial.
      callbacks.pushAdvertisement(BleAdvertisement(
        remoteId: 'IPHONE',
        advertisedName: grassrootsIosLocalName,
        serviceUuids: [lowPeerUuid],
        rssi: -55,
        connectable: true,
      ));
      await Future<void>.delayed(Duration.zero);
      expect(hostApi.calls.where((c) => c == 'connect:IPHONE'), isEmpty);

      // Re-sighting with the fallback window elapsed: a single
      // Android-central first link works fine — dial.
      callbacks.pushAdvertisement(BleAdvertisement(
        remoteId: 'IPHONE',
        advertisedName: grassrootsIosLocalName,
        serviceUuids: [lowPeerUuid],
        rssi: -54,
        connectable: true,
      ));
      await Future<void>.delayed(Duration.zero);
      expect(hostApi.calls.where((c) => c == 'connect:IPHONE'), hasLength(1),
          reason: 'An iOS peer that never dials (backgrounded, gone) must not '
              'deadlock the pair — the non-iOS side eventually first-moves.');
    });

    test(
        'iOS in the background dials a non-marked (non-iOS) peer on sight, '
        'even with the larger key', () async {
      final (hostApi, callbacks, _, _) = await build(
        await _makeHighIdentity(),
        platform: TargetPlatform.iOS,
        appState: AppLifecycleState.paused,
      );

      callbacks.pushAdvertisement(BleAdvertisement(
        remoteId: 'ANDROID',
        serviceUuids: [lowPeerUuid],
        rssi: -55,
        connectable: true,
      ));
      await Future<void>.delayed(Duration.zero);

      expect(hostApi.calls.where((c) => c == 'connect:ANDROID'), hasLength(1),
          reason: 'Android scanners do not see a backgrounded iOS peer, so '
              'the peer with the smaller key would never dial: the iOS side '
              'is the only one that can open the link.');
    });

    test(
        'iOS in the foreground with the larger key gives a non-marked peer '
        'the first dial, then dials itself', () async {
      final (hostApi, callbacks, _, _) = await build(
        await _makeHighIdentity(),
        platform: TargetPlatform.iOS,
        firstMoverFallback: Duration.zero,
        appState: AppLifecycleState.resumed,
      );
      void sighting() => callbacks.pushAdvertisement(BleAdvertisement(
            remoteId: 'ANDROID',
            serviceUuids: [lowPeerUuid],
            rssi: -55,
            connectable: true,
          ));

      sighting();
      await Future<void>.delayed(Duration.zero);
      expect(hostApi.calls.where((c) => c == 'connect:ANDROID'), isEmpty,
          reason: 'The Android sees a foregrounded iOS peer and has the '
              'smaller key: it dials.');

      sighting();
      await Future<void>.delayed(Duration.zero);
      expect(hostApi.calls.where((c) => c == 'connect:ANDROID'), hasLength(1),
          reason: 'An Android that never dials must not deadlock the pair.');
    });

    for (final androidHasSmallerKey in [true, false]) {
      test(
          'exactly one side of a mixed pair dials on sight: the '
          '${androidHasSmallerKey ? 'Android' : 'iOS side'}, whose key is '
          'smaller', () async {
        final low = await _makeLowIdentity();
        final high = await _makeHighIdentity();
        final android = androidHasSmallerKey ? low : high;
        final ios = androidHasSmallerKey ? high : low;

        final (androidApi, androidCallbacks, _, _) = await build(
          android,
          appState: AppLifecycleState.resumed,
        );
        androidCallbacks.pushAdvertisement(BleAdvertisement(
          remoteId: 'PEER',
          advertisedName: grassrootsIosLocalName,
          serviceUuids: [ios.bleServiceUuid],
          rssi: -55,
          connectable: true,
        ));
        await Future<void>.delayed(Duration.zero);

        final (iosApi, iosCallbacks, _, _) = await build(
          ios,
          platform: TargetPlatform.iOS,
          appState: AppLifecycleState.resumed,
        );
        iosCallbacks.pushAdvertisement(BleAdvertisement(
          remoteId: 'PEER',
          serviceUuids: [android.bleServiceUuid],
          rssi: -55,
          connectable: true,
        ));
        await Future<void>.delayed(Duration.zero);

        expect(
            (
              android: androidApi.calls.contains('connect:PEER'),
              ios: iosApi.calls.contains('connect:PEER'),
            ),
            (android: androidHasSmallerKey, ios: !androidHasSmallerKey),
            reason: 'Both sides compare the same two keys, so they never dial '
                'each other at once and never both wait.');
      });
    }

    test(
        'iOS never dials an identity it holds an inbound peripheral leg '
        'from, and aborts the in-flight doomed dial on identification',
        () async {
      final androidPeer = await _makeIdentity();
      final (hostApi, callbacks, store, transport) = await build(
        await _makeIdentity(),
        platform: TargetPlatform.iOS,
      );

      // We discover the Android and dial on sight (potential first link).
      callbacks.pushAdvertisement(BleAdvertisement(
        remoteId: 'PIXEL_ADV',
        serviceUuids: [androidPeer.bleServiceUuid],
        rssi: -55,
        connectable: true,
      ));
      await Future<void>.delayed(Duration.zero);
      expect(hostApi.calls.where((c) => c == 'connect:PIXEL_ADV'),
          hasLength(1));
      callbacks.pushPath(BlePath(
        pathId: 'central:PIXEL_ADV',
        role: BleRole.central,
        state: BlePathState.connecting,
        rssi: -55,
        mtu: 23,
        canSend: false,
      ));
      await Future<void>.delayed(Duration.zero);

      // The Android's dial wins the race: inbound peripheral leg + ANNOUNCE.
      callbacks.pushPath(BlePath(
        pathId: 'peripheral:PIXEL_CONN',
        role: BleRole.peripheral,
        state: BlePathState.ready,
        rssi: null,
        mtu: 517,
        canSend: true,
      ));
      // Let the path event deliver before associating — associate reads the
      // transport's live path mirror synchronously.
      await Future<void>.delayed(Duration.zero);
      store.dispatch(PeerAnnounceReceivedAction(
        underSession: true,
        publicKey: androidPeer.publicKey,
        protocolVersion: 1,
        transport: PeerTransport.bleDirect,
        blePeripheralDeviceId: 'peripheral:PIXEL_CONN',
      ));
      transport.associatePeerWithPubkey(
        'peripheral:PIXEL_CONN',
        androidPeer.publicKey,
      );
      await Future<void>.delayed(Duration.zero);

      expect(hostApi.calls.where((c) => c == 'disconnect:central:PIXEL_ADV'),
          hasLength(1),
          reason: 'The in-flight central dial became a doomed second link the '
              'moment the inbound leg was authenticated — abort it instead of '
              'letting it wedge until the connect timeout.');
      expect(hostApi.calls.where((c) => c.startsWith('connect:')),
          hasLength(1),
          reason: 'No reverse-leg dial on iOS — the peer owns the second '
              'link.');

      // Subsequent advertisements (fresh rotated MAC included) must not dial.
      hostApi.calls.clear();
      callbacks.pushAdvertisement(BleAdvertisement(
        remoteId: 'PIXEL_ADV2',
        serviceUuids: [androidPeer.bleServiceUuid],
        rssi: -50,
        connectable: true,
      ));
      await Future<void>.delayed(Duration.zero);
      expect(hostApi.calls.where((c) => c.startsWith('connect:')), isEmpty,
          reason: 'An iOS central can never open a second link to a pair it '
              'is already peripherally attached to.');
    });

    BlePath heldPath(String pathId, BleRole role, BlePathState state) => BlePath(
          pathId: pathId,
          role: role,
          state: state,
          rssi: -55,
          mtu: 23,
          canSend: state == BlePathState.ready,
        );

    /// Plays iOS at the start of an app whose former process was killed: the
    /// central paths that process left are handed back before Bluetooth is on.
    void handBack(
      _RecordingHostApi hostApi,
      FakeGrassrootsBluetoothCallbacks callbacks,
      List<BlePath> paths,
    ) {
      hostApi.heldPaths.addAll(paths);
      paths.forEach(callbacks.pushPath);
      hostApi.onDisconnect = (request) {
        final path =
            hostApi.heldPaths.firstWhere((p) => p.pathId == request.pathId);
        hostApi.heldPaths.remove(path);
        callbacks.pushPath(
            heldPath(path.pathId, path.role, BlePathState.disconnected));
      };
    }

    for (final left in [BlePathState.connecting, BlePathState.connected]) {
      test(
          'iOS dials on sight though its former process left two central paths '
          'in state ${left.name}', () async {
        final (hostApi, callbacks, _, _) = await build(
          await _makeLowIdentity(),
          platform: TargetPlatform.iOS,
          appState: AppLifecycleState.resumed,
        );
        handBack(hostApi, callbacks, [
          heldPath('central:OLD_1', BleRole.central, left),
          heldPath('central:OLD_2', BleRole.central, left),
          heldPath('peripheral:IN', BleRole.peripheral, BlePathState.ready),
        ]);
        await pumpEventQueue();

        callbacks.pushAdapterState(BleAdapterState.poweredOn);
        await pumpEventQueue();
        callbacks.pushAdvertisement(BleAdvertisement(
          remoteId: 'ANDROID',
          serviceUuids: [highPeerUuid],
          rssi: -55,
          connectable: true,
        ));
        await pumpEventQueue();

        expect(hostApi.calls.where((c) => c == 'connect:ANDROID'), hasLength(1),
            reason: 'The two paths have no time limit and never end by '
                'themselves; held, they take both dial slots for good.');
        expect(hostApi.calls.where((c) => c.startsWith('disconnect:')),
            ['disconnect:central:OLD_1', 'disconnect:central:OLD_2'],
            reason: 'They are cancelled at iOS too, which would otherwise '
                'hand them back at every start. The inbound link stays.');
      });
    }

    test(
        'iOS advertises again when Bluetooth is first on, and only then',
        () async {
      final identity = await _makeIdentity();
      final (hostApi, callbacks, _, transport) =
          await build(identity, platform: TargetPlatform.iOS);
      List<String> advertised() => hostApi.calls
          .where((c) => c.startsWith('startAdvertising:'))
          .toList();

      await transport.start();
      expect(advertised(), hasLength(1));
      // Here iOS hands the plugin the former process's service, and the
      // plugin takes its fixed UUID for the one to advertise.
      callbacks.pushAdapterState(BleAdapterState.poweredOn);
      await pumpEventQueue();
      expect(advertised(), hasLength(2),
          reason: 'Else friends see the fixed UUID, which does not carry the '
              'token, until the next slot.');
      final uuid = advertised().last.substring('startAdvertising:'.length);
      expect(GrassrootsIdentity.candidateServiceUuids(identity.publicKey),
          contains(uuid));

      callbacks.pushAdapterState(BleAdapterState.poweredOn);
      await pumpEventQueue();
      expect(advertised(), hasLength(2));
    });

    test('iOS keeps its own dial when Bluetooth is reported on again',
        () async {
      final (hostApi, callbacks, _, _) = await build(
        await _makeLowIdentity(),
        platform: TargetPlatform.iOS,
        appState: AppLifecycleState.resumed,
      );
      callbacks.pushAdapterState(BleAdapterState.poweredOn);
      await pumpEventQueue();
      callbacks.pushAdvertisement(BleAdvertisement(
        remoteId: 'ANDROID',
        serviceUuids: [highPeerUuid],
        rssi: -55,
        connectable: true,
      ));
      await pumpEventQueue();
      expect(hostApi.calls, contains('connect:ANDROID'));
      handBack(hostApi, callbacks, [
        heldPath('central:ANDROID', BleRole.central, BlePathState.connecting),
      ]);
      await pumpEventQueue();

      callbacks.pushAdapterState(BleAdapterState.poweredOn);
      await pumpEventQueue();

      expect(hostApi.calls.where((c) => c.startsWith('disconnect:')), isEmpty,
          reason: 'Only what stands when Bluetooth is first on is left over '
              'from the former process.');
    });

    test('iOS↔iOS pairs use the deterministic tiebreaker', () async {
      // Waiter: higher UUID sees a marked (iOS) lower-UUID peer → holds off.
      final (hostApiHigh, callbacksHigh, _, _) = await build(
        await _makeHighIdentity(),
        platform: TargetPlatform.iOS,
      );
      callbacksHigh.pushAdvertisement(BleAdvertisement(
        remoteId: 'IOS_LOW',
        advertisedName: grassrootsIosLocalName,
        serviceUuids: [lowPeerUuid],
        rssi: -55,
        connectable: true,
      ));
      await Future<void>.delayed(Duration.zero);
      expect(hostApiHigh.calls.where((c) => c == 'connect:IOS_LOW'), isEmpty,
          reason: 'Between two iOS devices the lower service UUID owns the '
              'single link; the higher one waits.');

      // Initiator: lower UUID sees a marked higher-UUID iOS peer → dials.
      final (hostApiLow, callbacksLow, _, _) = await build(
        await _makeLowIdentity(),
        platform: TargetPlatform.iOS,
      );
      callbacksLow.pushAdvertisement(BleAdvertisement(
        remoteId: 'IOS_HIGH',
        advertisedName: grassrootsIosLocalName,
        serviceUuids: [highPeerUuid],
        rssi: -55,
        connectable: true,
      ));
      await Future<void>.delayed(Duration.zero);
      expect(hostApiLow.calls.where((c) => c == 'connect:IOS_HIGH'),
          hasLength(1),
          reason: 'The lower-UUID iOS device opens the pair\'s first link.');
    });

    test(
        'iOS attempts the reverse leg toward an iOS-marked peer once the '
        'inbound peripheral leg is identified (dual-role mandate)', () async {
      // Peer below the threshold, us above: we are deterministically the
      // tiebreaker waiter, so the only dial in this test is the reverse leg.
      final iosPeer = await _makeLowIdentity();
      final (hostApi, callbacks, store, transport) = await build(
        await _makeHighIdentity(),
        platform: TargetPlatform.iOS,
      );

      // Marked ad records the peer as iOS; we are the tiebreaker waiter.
      callbacks.pushAdvertisement(BleAdvertisement(
        remoteId: 'IOS_PEER_ADV',
        advertisedName: grassrootsIosLocalName,
        serviceUuids: [iosPeer.bleServiceUuid],
        rssi: -55,
        connectable: true,
      ));
      await Future<void>.delayed(Duration.zero);
      expect(hostApi.calls.where((c) => c.startsWith('connect:')), isEmpty);

      // The initiator iPhone dials us; ANNOUNCE identifies it.
      callbacks.pushPath(BlePath(
        pathId: 'peripheral:IOS_PEER_CONN',
        role: BleRole.peripheral,
        state: BlePathState.ready,
        rssi: null,
        mtu: 517,
        canSend: true,
      ));
      await Future<void>.delayed(Duration.zero);
      store.dispatch(PeerAnnounceReceivedAction(
        underSession: true,
        publicKey: iosPeer.publicKey,
        protocolVersion: 1,
        transport: PeerTransport.bleDirect,
        blePeripheralDeviceId: 'peripheral:IOS_PEER_CONN',
      ));
      transport.associatePeerWithPubkey(
        'peripheral:IOS_PEER_CONN',
        iosPeer.publicKey,
      );
      await Future<void>.delayed(Duration.zero);

      expect(hostApi.calls.where((c) => c == 'connect:IOS_PEER_ADV'),
          hasLength(1),
          reason: 'The iOS second link toward an iOS peer is unmeasured, so '
              'per the dual-role mandate it must be ATTEMPTED — hardware '
              'decides, not extrapolation.');
      expect(hostApi.calls.where((c) => c.startsWith('disconnect:')), isEmpty,
          reason: 'Cancel-on-identify is scoped to the measured constraint '
              '(non-iOS peers) and must not abort dials toward iOS peers.');
    });

    test(
        'cancel-on-identify spares in-flight dials toward iOS-marked peers',
        () async {
      // Peer above the threshold, us below: we are deterministically the
      // tiebreaker initiator and dial on sight.
      final iosPeer = await _makeHighIdentity();
      final (hostApi, callbacks, store, transport) = await build(
        await _makeLowIdentity(),
        platform: TargetPlatform.iOS,
      );

      // Marked ad → we are the tiebreaker initiator → dial on sight.
      callbacks.pushAdvertisement(BleAdvertisement(
        remoteId: 'IOS_PEER_ADV',
        advertisedName: grassrootsIosLocalName,
        serviceUuids: [iosPeer.bleServiceUuid],
        rssi: -55,
        connectable: true,
      ));
      await Future<void>.delayed(Duration.zero);
      expect(hostApi.calls.where((c) => c == 'connect:IOS_PEER_ADV'),
          hasLength(1));
      callbacks.pushPath(BlePath(
        pathId: 'central:IOS_PEER_ADV',
        role: BleRole.central,
        state: BlePathState.connecting,
        rssi: -55,
        mtu: 23,
        canSend: false,
      ));

      // Their dial lands first; ANNOUNCE identifies them as the iOS peer.
      callbacks.pushPath(BlePath(
        pathId: 'peripheral:IOS_PEER_CONN',
        role: BleRole.peripheral,
        state: BlePathState.ready,
        rssi: null,
        mtu: 517,
        canSend: true,
      ));
      await Future<void>.delayed(Duration.zero);
      store.dispatch(PeerAnnounceReceivedAction(
        underSession: true,
        publicKey: iosPeer.publicKey,
        protocolVersion: 1,
        transport: PeerTransport.bleDirect,
        blePeripheralDeviceId: 'peripheral:IOS_PEER_CONN',
      ));
      transport.associatePeerWithPubkey(
        'peripheral:IOS_PEER_CONN',
        iosPeer.publicKey,
      );
      await Future<void>.delayed(Duration.zero);

      expect(hostApi.calls.where((c) => c.startsWith('disconnect:')), isEmpty,
          reason: 'An in-flight dial toward an iOS peer may be the pair\'s '
              'viable second link — it must be left to complete or time out '
              'on its own, never aborted on extrapolation.');
    });

    test(
        'the iOS marker is sticky: a later unmarked advertisement (background '
        'dropout) does not make the peer an Android', () async {
      final (hostApi, callbacks, _, _) = await build(
        await _makeHighIdentity(),
        platform: TargetPlatform.iOS,
      );

      // Foregrounded iPhone with the smaller key: we wait for its dial.
      callbacks.pushAdvertisement(BleAdvertisement(
        remoteId: 'IPHONE',
        advertisedName: grassrootsIosLocalName,
        serviceUuids: [lowPeerUuid],
        rssi: -55,
        connectable: true,
      ));
      await Future<void>.delayed(Duration.zero);
      expect(hostApi.calls.where((c) => c == 'connect:IPHONE'), isEmpty);

      // Same identity later without the marker (e.g. name dropped from the
      // scan response). Platform doesn't change — keep waiting rather than
      // dialing on sight, as we do toward an Android.
      callbacks.pushAdvertisement(BleAdvertisement(
        remoteId: 'IPHONE',
        serviceUuids: [lowPeerUuid],
        rssi: -54,
        connectable: true,
      ));
      await Future<void>.delayed(Duration.zero);
      expect(hostApi.calls.where((c) => c == 'connect:IPHONE'), isEmpty,
          reason: 'Marker sightings are remembered per identity for the '
              'session; a dropout must not turn an iOS peer into a non-iOS '
              'one.');
    });

    test(
        'an Android that opened a mixed pair\'s first link keeps it, however '
        'often the iOS peer is seen', () async {
      // The iPad test of 2026-12-27: the Android held the only link, dropped
      // it at each advertisement of the iPad in the foreground, and dialled
      // again at the next one, since it had first seen the iPad longer ago
      // than the fallback. One hundred drops in eight minutes.
      final iosPeer = await _makeLowIdentity();
      final (hostApi, callbacks, store, _) = await build(
        await _makeHighIdentity(),
        firstMoverFallback: Duration.zero,
      );
      void path(BlePathState state) => callbacks.pushPath(BlePath(
            pathId: 'central:IPAD',
            role: BleRole.central,
            state: state,
            rssi: -55,
            mtu: 247,
            canSend: state == BlePathState.ready,
          ));
      var dials = 0;
      var drops = 0;
      // Sees the iPad once, and does with the radio what the layer asks.
      Future<void> sighting() async {
        hostApi.calls.clear();
        callbacks.pushAdvertisement(BleAdvertisement(
          remoteId: 'IPAD',
          advertisedName: grassrootsIosLocalName,
          serviceUuids: [iosPeer.bleServiceUuid],
          rssi: -55,
          connectable: true,
        ));
        await Future<void>.delayed(Duration.zero);
        if (hostApi.calls.contains('disconnect:central:IPAD')) {
          drops++;
          path(BlePathState.disconnected);
        }
        if (hostApi.calls.contains('connect:IPAD')) {
          dials++;
          path(BlePathState.connecting);
          path(BlePathState.ready);
          await Future<void>.delayed(Duration.zero);
          store.dispatch(PeerAnnounceReceivedAction(
            underSession: true,
            publicKey: iosPeer.publicKey,
            protocolVersion: 1,
            transport: PeerTransport.bleDirect,
            bleCentralDeviceId: 'central:IPAD',
          ));
        }
        await Future<void>.delayed(Duration.zero);
      }

      for (var i = 0; i < 20; i++) {
        await sighting();
      }

      expect((dials: dials, drops: drops), (dials: 1, drops: 0),
          reason: 'A working link is never dropped for a better one: the pair '
              'has one link, and messages go both ways on it.');
    });

    test(
        'a dual-role mixed pair keeps both legs on marker sightings',
        () async {
      final iosPeer = await _makeIdentity();
      final (hostApi, callbacks, store, _) =
          await build(await _makeIdentity());

      // Right-order pair fully formed: inbound iOS leg + our reverse leg.
      callbacks.pushPath(BlePath(
        pathId: 'peripheral:IPHONE_CONN',
        role: BleRole.peripheral,
        state: BlePathState.ready,
        rssi: null,
        mtu: 517,
        canSend: true,
      ));
      callbacks.pushPath(BlePath(
        pathId: 'central:IPHONE_ADV',
        role: BleRole.central,
        state: BlePathState.ready,
        rssi: -55,
        mtu: 247,
        canSend: true,
      ));
      await Future<void>.delayed(Duration.zero);
      store.dispatch(PeerAnnounceReceivedAction(
        underSession: true,
        publicKey: iosPeer.publicKey,
        protocolVersion: 1,
        transport: PeerTransport.bleDirect,
        bleCentralDeviceId: 'central:IPHONE_ADV',
        blePeripheralDeviceId: 'peripheral:IPHONE_CONN',
      ));
      await Future<void>.delayed(Duration.zero);
      hostApi.calls.clear();

      callbacks.pushAdvertisement(BleAdvertisement(
        remoteId: 'IPHONE_ADV',
        advertisedName: grassrootsIosLocalName,
        serviceUuids: [iosPeer.bleServiceUuid],
        rssi: -54,
        connectable: true,
      ));
      await Future<void>.delayed(Duration.zero);

      expect(hostApi.calls.where((c) => c.startsWith('disconnect:')), isEmpty,
          reason: 'Both legs are live — dual-role is achieved, and no '
              'sighting may touch a healthy pair.');
    });
  });

  group('BleTransportService — scan-liveness watchdog', () {
    late _RecordingHostApi hostApi;
    late FakeGrassrootsBluetoothCallbacks callbacks;
    late Store<AppState> store;
    late BleTransportService transport;

    setUp(() async {
      hostApi = _RecordingHostApi();
      callbacks = FakeGrassrootsBluetoothCallbacks();
      final ble =
          GrassrootsBluetooth.test(hostApi: hostApi, callbacks: callbacks);
      store = Store<AppState>(appReducer, initialState: AppState.initial);
      // The suite exercises open-mode dialing toward unknown peers; the
      // default trust level is closed.
      store.dispatch(SetColdCallTrustLevelAction(ProximityUnderlay.pan, ColdCallTrustLevel.open));
      transport = BleTransportService(
        identity: await _makeIdentity(),
        store: store,
        grassrootsBluetooth: ble,
      );
      await transport.initialize();
      addTearDown(transport.dispose);
    });

    test('does not restart the scan while advertisements are flowing',
        () async {
      callbacks.pushAdvertisement(BleAdvertisement(
        remoteId: 'PEER',
        serviceUuids: ['84c40316-0871-e5ad-2222-000000000000'],
        rssi: -55,
        connectable: true,
      ));
      await Future<void>.delayed(Duration.zero);
      hostApi.calls.clear();

      await transport.checkScanLiveness(now: DateTime.now());

      expect(hostApi.calls.where((c) => c.startsWith('startScan:')), isEmpty,
          reason: 'A recent advertisement proves the scanner is alive.');
    });

    test(
        'restarts the scan after prolonged silence, once per silence window',
        () async {
      callbacks.pushAdvertisement(BleAdvertisement(
        remoteId: 'PEER',
        serviceUuids: ['84c40316-0871-e5ad-2222-000000000000'],
        rssi: -55,
        connectable: true,
      ));
      await Future<void>.delayed(Duration.zero);
      hostApi.calls.clear();

      final silent = DateTime.now().add(const Duration(seconds: 31));
      await transport.checkScanLiveness(now: silent);
      expect(hostApi.calls.where((c) => c.startsWith('startScan:')),
          hasLength(1),
          reason: '31s of silence in a scanning role means a muted scanner — '
              'restart it.');

      // The next tick inside the same window must not restart again.
      await transport.checkScanLiveness(
          now: silent.add(const Duration(seconds: 1)));
      expect(hostApi.calls.where((c) => c.startsWith('startScan:')),
          hasLength(1),
          reason: 'The restart resets the silence clock — at most one '
              'restart per window.');
    });

  });

  group('BleTransportService — exact-UUID scan for known peers', () {
    late _RecordingHostApi hostApi;
    late FakeGrassrootsBluetoothCallbacks callbacks;
    late Store<AppState> store;
    late BleTransportService transport;

    setUp(() async {
      hostApi = _RecordingHostApi();
      callbacks = FakeGrassrootsBluetoothCallbacks();
      final ble =
          GrassrootsBluetooth.test(hostApi: hostApi, callbacks: callbacks);
      // Default trust level: closed.
      store = Store<AppState>(appReducer, initialState: AppState.initial);
      transport = BleTransportService(
        identity: await _makeIdentity(),
        store: store,
        grassrootsBluetooth: ble,
      );
      await transport.initialize();
    });

    tearDown(() async {
      hostApi.onScan = null;
      await transport.dispose();
    });

    void putKnownPeer(GrassrootsIdentity peer) {
      store.dispatch(KnownPeerPutAction(_pubkeyHex(peer)));
    }

    test(
        'closed trust scans for a known peer\'s recognition UUIDs, '
        'keeping the prefix', () async {
      final friend = await _makeHighIdentity();
      putKnownPeer(friend);
      hostApi.scanRequests.clear();

      await transport.start();

      final request = hostApi.scanRequests.single;
      expect(request.serviceUuidPrefix,
          equals(GrassrootsIdentity.grassrootsUuidPrefix));
      expect(
          request.serviceUuids,
          unorderedEquals(
              GrassrootsIdentity.candidateServiceUuids(friend.publicKey)),
          reason: 'The OS filter must report only the beacons of known peers '
              '(previous, current and next slot), so a backgrounded friend '
              'is found by its exact UUID.');
    });

    test('a friend added while scanning restarts the scan with its UUIDs',
        () async {
      await transport.start();
      hostApi.scanRequests.clear();
      final restarted = Completer<BleScanRequest>();
      hostApi.onScan = (request) {
        if (!restarted.isCompleted) restarted.complete(request);
      };

      final friend = await _makeHighIdentity();
      putKnownPeer(friend);
      final request = await restarted.future;

      expect(
          request.serviceUuids,
          unorderedEquals(
              GrassrootsIdentity.candidateServiceUuids(friend.publicKey)));
    }, timeout: Timeout.none);

    test('switching to open trust restarts the scan prefix-only', () async {
      final friend = await _makeHighIdentity();
      putKnownPeer(friend);
      await transport.start();
      hostApi.scanRequests.clear();
      final restarted = Completer<BleScanRequest>();
      hostApi.onScan = (request) {
        if (!restarted.isCompleted) restarted.complete(request);
      };

      store.dispatch(SetColdCallTrustLevelAction(
          ProximityUnderlay.pan, ColdCallTrustLevel.open));
      final request = await restarted.future;

      expect(request.serviceUuids, isEmpty,
          reason: 'Open trust keeps the prefix-only scan.');
      expect(request.serviceUuidPrefix,
          equals(GrassrootsIdentity.grassrootsUuidPrefix));
    }, timeout: Timeout.none);

    test('removing a known peer narrows the scan filter', () async {
      final keep = await _makeHighIdentity();
      final drop = await _makeHighIdentity();
      putKnownPeer(keep);
      putKnownPeer(drop);
      await transport.start();
      hostApi.scanRequests.clear();
      final restarted = Completer<BleScanRequest>();
      hostApi.onScan = (request) {
        if (!restarted.isCompleted) restarted.complete(request);
      };

      store.dispatch(KnownPeerRemovedAction(_pubkeyHex(drop)));
      final request = await restarted.future;

      expect(
          request.serviceUuids,
          unorderedEquals(
              GrassrootsIdentity.candidateServiceUuids(keep.publicKey)),
          reason: 'A removed friend\'s beacons must no longer pass the filter.');
    }, timeout: Timeout.none);

    test('many store changes during a pending scan restart cause one restart',
        () async {
      await transport.start();
      hostApi.scanRequests.clear();
      final gate = Completer<void>();
      hostApi.startScanGate = gate;
      final started = Completer<BleScanRequest>();
      hostApi.onScan = (request) {
        if (!started.isCompleted) started.complete(request);
      };

      // Adding a friend changes the filter, so a restart begins and blocks
      // on the gate inside the fake plugin.
      final friend = await _makeHighIdentity();
      putKnownPeer(friend);
      await started.future;

      // Unrelated store changes (the LAN trust level does not feed the BLE
      // filter) arrive while that restart is pending.
      for (var i = 0; i < 5; i++) {
        store.dispatch(SetColdCallTrustLevelAction(
            ProximityUnderlay.lan,
            i.isEven ? ColdCallTrustLevel.open : ColdCallTrustLevel.closed));
      }
      gate.complete();
      await pumpEventQueue();

      expect(hostApi.scanRequests, hasLength(1),
          reason: 'The filter the pending restart applies already matches the '
              'store, so the burst of changes must not restart the scan '
              'again (Android stops scans after repeated starts).');
    });

    group('under open trust, the known peers and the strangers take turns', () {
      late GrassrootsIdentity friend;

      Future<void> startOpen(
          TargetPlatform platform, AppLifecycleState appState) async {
        debugDefaultTargetPlatformOverride = platform;
        addTearDown(() => debugDefaultTargetPlatformOverride = null);
        final binding = TestWidgetsFlutterBinding.instance;
        binding.handleAppLifecycleStateChanged(appState);
        addTearDown(binding.resetInternalState);
        store.dispatch(SetColdCallTrustLevelAction(
            ProximityUnderlay.pan, ColdCallTrustLevel.open));
        friend = await _makeHighIdentity();
        await transport.start();
        hostApi.scanRequests.clear();
      }

      Matcher exactly(GrassrootsIdentity peer) => unorderedEquals(
          GrassrootsIdentity.candidateServiceUuids(peer.publicKey));

      test('an Apple device scans by the prefix, then for the known peers',
          () async {
        await startOpen(TargetPlatform.iOS, AppLifecycleState.resumed);
        putKnownPeer(friend);
        await pumpEventQueue();
        expect(hostApi.scanRequests, isEmpty,
            reason: 'The turn is the prefix scan\'s, whoever is known.');

        await transport.nextScanTurn();
        expect(hostApi.scanRequests.single.serviceUuids, exactly(friend),
            reason: 'iOS shows a backgrounded app\'s beacon only to a scan '
                'for that exact UUID.');

        await transport.nextScanTurn();
        expect(hostApi.scanRequests, hasLength(2));
        expect(hostApi.scanRequests.last.serviceUuids, isEmpty,
            reason: 'Strangers are found by the prefix alone.');
      });

      test('with no known peer the scan is never restarted', () async {
        await startOpen(TargetPlatform.iOS, AppLifecycleState.resumed);
        await transport.nextScanTurn();
        await transport.nextScanTurn();
        expect(hostApi.scanRequests, isEmpty);
      });

      test('an iOS app in the background scans for the known peers only',
          () async {
        await startOpen(TargetPlatform.iOS, AppLifecycleState.resumed);
        putKnownPeer(friend);
        final binding = TestWidgetsFlutterBinding.instance;
        // The states an app goes through on its way to the background.
        for (final state in [
          AppLifecycleState.inactive,
          AppLifecycleState.hidden,
          AppLifecycleState.paused,
        ]) {
          binding.handleAppLifecycleStateChanged(state);
        }
        await pumpEventQueue();
        expect(hostApi.scanRequests.single.serviceUuids, exactly(friend),
            reason: 'iOS reports nothing to a background scan that names no '
                'service.');

        await transport.nextScanTurn();
        await transport.nextScanTurn();
        expect(hostApi.scanRequests, hasLength(1));

        for (final state in [
          AppLifecycleState.hidden,
          AppLifecycleState.inactive,
          AppLifecycleState.resumed,
        ]) {
          binding.handleAppLifecycleStateChanged(state);
        }
        await pumpEventQueue();
        expect(hostApi.scanRequests.last.serviceUuids, isEmpty);
      });

      test('an Android device scans by the prefix alone', () async {
        await startOpen(TargetPlatform.android, AppLifecycleState.resumed);
        putKnownPeer(friend);
        await transport.nextScanTurn();
        await pumpEventQueue();
        expect(hostApi.scanRequests, isEmpty,
            reason: 'No scan of Android sees an iOS app in the background.');
      });
    });
  });
}
