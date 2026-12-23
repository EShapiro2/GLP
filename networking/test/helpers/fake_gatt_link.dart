import 'dart:async';
import 'dart:typed_data';

import 'package:grassroots_bluetooth_layer/grassroots_bluetooth_layer_testing.dart';

import 'package:grassroots_networking_core/src/models/identity.dart';

/// Two Bluetooth hosts within radio range, without a radio: what one writes on
/// a GATT leg arrives at the other as a payload of its end of the leg, in
/// order.  Each host's [bluetooth] is given to a layer in place of the
/// platform's.
class FakeGattLink {
  final FakeGattHost a = FakeGattHost._('A');
  final FakeGattHost b = FakeGattHost._('B');

  FakeGattLink() {
    a
      .._far = b
      .._link = this;
    b
      .._far = a
      .._link = this;
  }

  /// While true, what either side writes is lost on the way.
  bool silent = false;

  Completer<void>? _lost;

  /// Completes when a write is next lost.
  Future<void> nextLost() => (_lost = Completer<void>()).future;

  /// [host] sees the other's advertisement, which carries the token of
  /// [farKey], and dials it if it is to.
  void advertise(FakeGattHost host, Uint8List farKey) =>
      host._callbacks.pushAdvertisement(BleAdvertisement(
        remoteId: host._far._name,
        serviceUuids: [
          GrassrootsIdentity.deriveServiceUuidForSlot(
              farKey, GrassrootsIdentity.currentBleSlot()),
        ],
        rssi: -50,
        connectable: true,
      ));

  void _write(FakeGattHost from, BleSendRequest request) {
    if (silent) {
      final lost = _lost;
      _lost = null;
      lost?.complete();
      return;
    }
    final asCentral = request.pathId.startsWith('central:');
    from._far._callbacks.pushPayload(BlePayload(
      pathId: '${asCentral ? 'peripheral' : 'central'}:${from._name}',
      role: asCentral ? BleRole.peripheral : BleRole.central,
      value: request.value,
      rssi: -50,
    ));
  }
}

/// One host of a [FakeGattLink].
class FakeGattHost implements GrassrootsBluetoothLayerHostApi {
  FakeGattHost._(this._name);

  final String _name;
  final FakeGrassrootsBluetoothCallbacks _callbacks =
      FakeGrassrootsBluetoothCallbacks();
  late final FakeGattHost _far;

  /// The Bluetooth layer of this host.
  late final GrassrootsBluetooth bluetooth =
      GrassrootsBluetooth.test(hostApi: this, callbacks: _callbacks);

  /// The legs up, by this end's path id.
  final Set<String> _legs = {};
  bool _disposed = false;
  late final FakeGattLink _link;

  static BleRole _roleOf(String pathId) =>
      pathId.startsWith('central:') ? BleRole.central : BleRole.peripheral;

  /// This end's path id is the other end's with the role and the name turned.
  String _farEnd(String pathId) =>
      '${_roleOf(pathId) == BleRole.central ? 'peripheral' : 'central'}:$_name';

  BlePath _path(String pathId, BlePathState state) => BlePath(
        pathId: pathId,
        role: _roleOf(pathId),
        state: state,
        rssi: -50,
        mtu: 247,
        canSend: state == BlePathState.ready,
      );

  void _set(String pathId, BlePathState state) {
    if (state == BlePathState.ready ? !_legs.add(pathId) : !_legs.remove(pathId)) {
      return;
    }
    if (!_disposed) _callbacks.pushPath(_path(pathId, state));
  }

  @override
  Future<BlePath> connect(BleConnectRequest request) async {
    final pathId = 'central:${request.remoteId}';
    _set(pathId, BlePathState.ready);
    _far._set(_farEnd(pathId), BlePathState.ready);
    return _path(pathId, BlePathState.ready);
  }

  @override
  Future<void> disconnect(BleDisconnectRequest request) async {
    _set(request.pathId, BlePathState.disconnected);
    _far._set(_farEnd(request.pathId), BlePathState.disconnected);
  }

  @override
  Future<void> send(BleSendRequest request) async =>
      _link._write(this, request);

  @override
  Future<void> dispose() async => _disposed = true;

  @override
  Future<void> initialize(BleInitializeOptions options) async {}

  @override
  Future<bool> isSupported() async => true;

  @override
  Future<BleAdapterState> adapterState() async => BleAdapterState.poweredOn;

  @override
  Future<void> startAdvertising(BleAdvertiseRequest request) async {}

  @override
  Future<void> stopAdvertising() async {}

  @override
  Future<void> startScan(BleScanRequest request) async {}

  @override
  Future<void> stopScan() async {}

  @override
  Future<List<BlePath?>> paths() async => const [];
}
