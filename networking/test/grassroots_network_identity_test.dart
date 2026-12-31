import 'dart:async';
import 'dart:io';

import 'package:connectivity_plus/connectivity_plus.dart';
import 'package:cryptography/cryptography.dart';
import 'package:flutter/services.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:redux/redux.dart';
import 'package:shared_preferences/shared_preferences.dart';
import 'package:sodium_libs/sodium_libs_sumo.dart';

import 'package:grassroots_networking/src/grassroots_network.dart';
import 'package:grassroots_networking_core/src/models/identity.dart';
import 'package:grassroots_networking_core/src/store/store.dart';
import 'package:grassroots_networking_core/src/transport/local_network.dart';
import 'package:grassroots_networking_core/src/transport/transport_service.dart'
    show TransportState;

import 'helpers/event_waits.dart';
import 'helpers/sodium_test_bootstrap.dart';
import 'package:grassroots_networking_core/src/models/underlay.dart';

/// Spec conformance for the local-network identity calls (GLP Networking API
/// §Local Network Identity): `networkIdentity()` returns an opaque fingerprint
/// of the attached local network, or null when it is attached to none, and
/// `onNetworkChanged(cb)` fires with `(oldId, newId)` when it changes. The
/// fingerprint is independent of the public address in both directions.
void main() {
  TestWidgetsFlutterBinding.ensureInitialized();

  late SodiumSumo sodium;
  setUpAll(() async {
    sodium = await initTestSodium();
  });

  setUp(() {
    // The layer keeps its fair-delivery queue in the application's
    // SharedPreferences, read when it is made; a fresh store for every test.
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

  Future<GrassrootsIdentity> identity() async {
    return GrassrootsIdentity.create(
      keyPair: await Ed25519().newKeyPair(),
    );
  }

  LocalNetwork networkOf(String address) =>
      localNetworkFromPrefixes([localPrefixOf(InternetAddress(address))]);

  test('networkIdentity reports the held fingerprint', () async {
    final self = await identity();
    final store = Store<AppState>(appReducer, initialState: const AppState());
    final network = GrassrootsNetwork(
      identity: self,
      underlays: const {Underlay.pan, Underlay.lan, Underlay.wan},
      store: store,
      sodium: sodium,
    );

    final home = networkOf('192.168.1.5');
    store.dispatch(LocalNetworkChangedAction(home));

    expect(network.wan!.networkIdentity(), home.networkId);
    await network.dispose();
  });

  test('networkIdentity is null when attached to no local network', () async {
    final self = await identity();
    final store = Store<AppState>(appReducer, initialState: const AppState());
    final network = GrassrootsNetwork(
      identity: self,
      underlays: const {Underlay.pan, Underlay.lan, Underlay.wan},
      store: store,
      sodium: sodium,
    );

    store.dispatch(LocalNetworkChangedAction(LocalNetwork.none));

    expect(network.wan!.networkIdentity(), isNull);
    await network.dispose();
  });

  test('the fingerprint is independent of the public address', () async {
    final self = await identity();
    final store = Store<AppState>(appReducer, initialState: const AppState());
    final network = GrassrootsNetwork(
      identity: self,
      underlays: const {Underlay.pan, Underlay.lan, Underlay.wan},
      store: store,
      sodium: sodium,
    );

    final home = networkOf('192.168.1.5');
    store.dispatch(LocalNetworkChangedAction(home));
    final before = network.wan!.networkIdentity();

    // The public address changes; the attached local network does not.
    store.dispatch(PublicAddressUpdatedAction('[2001:db8::1]:9514'));
    expect(network.wan!.networkIdentity(), before);

    // The attached local network changes; the public address does not.
    store.dispatch(LocalNetworkChangedAction(networkOf('10.11.12.5')));
    expect(network.wan!.networkIdentity(), isNot(before));
    expect(store.state.transports.publicAddress, '[2001:db8::1]:9514');

    await network.dispose();
  });

  test('the layer reads the attached local network at construction', () async {
    final self = await identity();
    final store = Store<AppState>(appReducer, initialState: const AppState());
    final network = GrassrootsNetwork(
      identity: self,
      underlays: const {Underlay.pan, Underlay.lan, Underlay.wan},
      store: store,
      sodium: sodium,
    );

    final expected = await readLocalNetwork();
    // The constructor's read is in flight: wait for it to land in the store,
    // where a machine attached to no local network reads nothing to land.
    if (expected.networkId != null) {
      await stateWhere(store, (state) => state.localNetwork.networkId != null);
    }

    expect(network.wan!.networkIdentity(), expected.networkId);
    await network.dispose();
  }, timeout: Timeout.none);

  test('a public-address change does not fire onNetworkChanged', () async {
    final self = await identity();
    final store = Store<AppState>(appReducer, initialState: const AppState());
    final network = GrassrootsNetwork(
      identity: self,
      underlays: const {Underlay.pan, Underlay.lan, Underlay.wan},
      store: store,
      sodium: sodium,
    );

    // Let the construction-time read land in the store before watching for
    // changes; a machine attached to no local network reads nothing to land.
    if ((await readLocalNetwork()).networkId != null) {
      await stateWhere(store, (state) => state.localNetwork.networkId != null);
    }

    final networkChanges = <String?>[];
    network.wan!.onNetworkChanged = (oldId, newId) => networkChanges.add(newId);

    store.dispatch(PublicAddressUpdatedAction('[2001:db8::1]:9514'));
    await Future<void>.delayed(const Duration(milliseconds: 50));

    expect(networkChanges, isEmpty);
    await network.dispose();
  });

  // Dan, 2026-12-20 ("say wifi off if it is"; device run 10, p2-lan-loss
  // steps 2 and 3, where Bob's layer reported `[local-network] 7eb0544b… ->
  // aa9b2454…` with Wi-Fi off): with Wi-Fi off a phone's interfaces hold
  // only loopback and link-local addresses, so it is attached to no local
  // network, and the layer says so, `onNetworkChanged(N, null)`; with Wi-Fi
  // back it reports `onNetworkChanged(null, N)`, the same N (GNA ip.tex,
  // Local Network Identity: null "when it is attached to none or no
  // constituent is readable").  The loopback and link-local prefixes stay
  // the agent's local prefixes, so a peer at either is LAN contact.
  test('with Wi-Fi off only loopback and link-local remain: the layer reports '
      'no network, and the same fingerprint when Wi-Fi returns', () async {
    final offPrefixes = [
      localPrefixOf(InternetAddress('127.0.0.1')),
      localPrefixOf(InternetAddress('::1')),
      localPrefixOf(InternetAddress('fe80::1c2:3ff:fe44:5566')),
    ];
    final wifi = localNetworkFromPrefixes(
        [localPrefixOf(InternetAddress('192.168.7.5')), ...offPrefixes]);
    final off = localNetworkFromPrefixes(offPrefixes);
    var attached = wifi;

    final self = await identity();
    final store = Store<AppState>(appReducer, initialState: const AppState());
    final network = GrassrootsNetwork(
      identity: self,
      underlays: const {Underlay.pan, Underlay.lan, Underlay.wan},
      store: store,
      sodium: sodium,
      localNetworkReader: () async => attached,
    );
    addTearDown(network.dispose);
    final changes = <(String?, String?)>[];
    network.wan!.onNetworkChanged =
        (oldId, newId) => changes.add((oldId, newId));
    await stateWhere(store, (s) => s.localNetwork.network == wifi);
    final n = network.wan!.networkIdentity();
    expect(n, isNotNull);

    // Wi-Fi off.
    attached = off;
    await network.debugRefreshLocalNetwork();
    expect(network.wan!.networkIdentity(), isNull,
        reason: 'attached to no local network');
    final held = store.state.localNetwork.network;
    expect(held.containsAddress(InternetAddress('fe80::99')), isTrue,
        reason: 'a link-local peer is still LAN contact');
    expect(held.containsAddress(InternetAddress.loopbackIPv4), isTrue,
        reason: 'a loopback peer is still LAN contact');

    // Wi-Fi on.
    attached = wifi;
    await network.debugRefreshLocalNetwork();
    expect(network.wan!.networkIdentity(), n);

    expect(changes, [(null, n), (n, null), (null, n)]);
  }, timeout: Timeout.none);

  // The callback is told "when the fingerprint changes" (GNA ip.tex, Local
  // Network Identity), and the UDP transport restarts on "a move from one
  // local network to another" ([GrassrootsNetwork._refreshLocalNetwork]): a
  // link-local address that comes or goes, the attached network the same,
  // is neither, though the new prefix is LAN contact at once.
  test('a link-local prefix that comes, the network the same, tells no '
      'change and restarts nothing, and is LAN contact', () async {
    final wifiPrefixes = [
      localPrefixOf(InternetAddress('192.168.7.5')),
      localPrefixOf(InternetAddress('127.0.0.1')),
    ];
    final wifi = localNetworkFromPrefixes(wifiPrefixes);
    var attached = wifi;

    final self = await identity();
    final store = Store<AppState>(appReducer, initialState: const AppState());
    final network = GrassrootsNetwork(
      identity: self,
      underlays: const {Underlay.lan, Underlay.wan},
      store: store,
      sodium: sodium,
      localHostAddressReader: LoopbackHostReader().call,
      localNetworkReader: () async => attached,
      config: const GrassrootsNetworkConfig(
        // No tick re-reads the local network inside the test: it drives the
        // reads itself.
        announceInterval: Duration(minutes: 30),
      ),
    );
    addTearDown(network.dispose);
    expect(await network.initialize(), isTrue,
        reason: 'UDP must initialize on loopback');
    await network.start();
    await stateWhere(store, (s) => s.localNetwork.network == wifi);
    final n = network.wan!.networkIdentity();
    expect(n, isNotNull);

    final changes = <(String?, String?)>[];
    network.wan!.onNetworkChanged =
        (oldId, newId) => changes.add((oldId, newId));
    final restarts = network.debugUdpRestartsScheduled;

    attached = localNetworkFromPrefixes([
      ...wifiPrefixes,
      localPrefixOf(InternetAddress('fe80::1c2:3ff:fe44:5566')),
    ]);
    await network.debugRefreshLocalNetwork();

    expect(store.state.localNetwork.network, attached,
        reason: 'the new prefixes are held');
    expect(
        store.state.localNetwork.network
            .containsAddress(InternetAddress('fe80::99')),
        isTrue,
        reason: 'a link-local peer is LAN contact');
    expect(network.wan!.networkIdentity(), n);
    expect(changes, isEmpty, reason: 'the fingerprint did not change');
    expect(network.debugUdpRestartsScheduled, restarts,
        reason: 'no move from one local network to another');
  }, timeout: Timeout.none);

  // On a started layer, Wi-Fi off (N to null) and Wi-Fi back (null to N)
  // restart nothing from the local-network read: a loss of every network and
  // a return from none are the connection type's to report and to restart on
  // ([GrassrootsNetwork._refreshLocalNetwork]), and the sessions standing at
  // the loss end by liveness (GNA ip.tex, "Address-change recovery": "their
  // sessions are torn down by liveness").  Until 2026-12-20 a phone's
  // Wi-Fi-off read was a fingerprint of its own and restarted the transport
  // offline (lan-stall report: "a registration Bob made while his Wi-Fi was
  // off, at the restart for the dummy-only local network").
  test('on a started layer, Wi-Fi off and back, N to null to N, restart '
      'nothing from the local-network read', () async {
    final offPrefixes = [
      localPrefixOf(InternetAddress('127.0.0.1')),
      localPrefixOf(InternetAddress('::1')),
      localPrefixOf(InternetAddress('fe80::1c2:3ff:fe44:5566')),
    ];
    final wifi = localNetworkFromPrefixes(
        [localPrefixOf(InternetAddress('192.168.7.5')), ...offPrefixes]);
    final off = localNetworkFromPrefixes(offPrefixes);
    var attached = wifi;

    final self = await identity();
    final store = Store<AppState>(appReducer, initialState: const AppState());
    final network = GrassrootsNetwork(
      identity: self,
      underlays: const {Underlay.lan, Underlay.wan},
      store: store,
      sodium: sodium,
      localHostAddressReader: LoopbackHostReader().call,
      localNetworkReader: () async => attached,
      config: const GrassrootsNetworkConfig(
        announceInterval: Duration(minutes: 30),
      ),
    );
    addTearDown(network.dispose);
    expect(await network.initialize(), isTrue,
        reason: 'UDP must initialize on loopback');
    await network.start();
    await network.debugLocalNetworkRead;
    final n = network.wan!.networkIdentity();
    expect(n, isNotNull);
    final changes = <(String?, String?)>[];
    network.wan!.onNetworkChanged =
        (oldId, newId) => changes.add((oldId, newId));
    final restarts = network.debugUdpRestartsScheduled;

    attached = off;
    await network.debugRefreshLocalNetwork();
    expect(network.debugUdpRestartsScheduled, restarts,
        reason: 'Wi-Fi off restarts nothing here');

    attached = wifi;
    await network.debugRefreshLocalNetwork();
    expect(network.debugUdpRestartsScheduled, restarts,
        reason: 'Wi-Fi back restarts nothing here');

    expect(changes, [(n, null), (null, n)]);
  }, timeout: Timeout.none);

  // A move from one local network to another restarts the UDP transport
  // ([GrassrootsNetwork._refreshLocalNetwork]), and so does one whose reads
  // pass through none on the way, the connection type the same throughout:
  // a phone roaming from Wi-Fi A to Wi-Fi B, a heartbeat read landing while
  // only its link-local address is up, reads A, null, B, and no `none` event
  // restarts it (review of 9c9d40488, M2).  A return to the network it left,
  // A, null, A, restarts nothing here: the test above.
  test('on a started layer, a move A to none to B, the connection type the '
      'same, restarts the UDP transport once', () async {
    final offPrefixes = [
      localPrefixOf(InternetAddress('127.0.0.1')),
      localPrefixOf(InternetAddress('::1')),
      localPrefixOf(InternetAddress('fe80::1c2:3ff:fe44:5566')),
    ];
    final a = localNetworkFromPrefixes(
        [localPrefixOf(InternetAddress('192.168.7.5')), ...offPrefixes]);
    final between = localNetworkFromPrefixes(offPrefixes);
    final b = localNetworkFromPrefixes(
        [localPrefixOf(InternetAddress('172.20.10.2')), ...offPrefixes]);
    var attached = a;

    final self = await identity();
    final store = Store<AppState>(appReducer, initialState: const AppState());
    final network = GrassrootsNetwork(
      identity: self,
      underlays: const {Underlay.lan, Underlay.wan},
      store: store,
      sodium: sodium,
      localHostAddressReader: LoopbackHostReader().call,
      localNetworkReader: () async => attached,
      config: const GrassrootsNetworkConfig(
        announceInterval: Duration(minutes: 30),
      ),
    );
    addTearDown(network.dispose);
    expect(await network.initialize(), isTrue,
        reason: 'UDP must initialize on loopback');
    await network.start();
    await network.debugLocalNetworkRead;
    expect(network.wan!.networkIdentity(), a.networkId);
    expect(store.state.transports.udpState, TransportState.active);
    final changes = <(String?, String?)>[];
    network.wan!.onNetworkChanged =
        (oldId, newId) => changes.add((oldId, newId));
    final restarts = network.debugUdpRestartsScheduled;

    // The restart, seen as the transport going down and coming up again.
    final restarted = Completer<void>();
    var down = false;
    final sub = store.onChange.listen((s) {
      if (s.transports.udpState == TransportState.uninitialized) {
        down = true;
      } else if (down &&
          s.transports.udpState == TransportState.active &&
          !restarted.isCompleted) {
        restarted.complete();
      }
    });
    addTearDown(sub.cancel);

    attached = between;
    await network.debugRefreshLocalNetwork();
    expect(network.debugUdpRestartsScheduled, restarts,
        reason: 'the loss restarts nothing here');

    attached = b;
    await network.debugRefreshLocalNetwork();
    expect(network.debugUdpRestartsScheduled, restarts + 1,
        reason: 'B is another network than A, the last one attached');
    await restarted.future;

    expect(changes, [(a.networkId, null), (null, b.networkId)]);
  }, timeout: Timeout.none);

  // Issue 212, Dan's run of 2026-12-31 on two phones: Wi-Fi comes back with
  // its IPv4 address, the router's global IPv6 prefix comes about 7 s later,
  // and the restart it caused dropped the LAN session that stood on the IPv4
  // address.  The fingerprint is of both prefixes, so the runtime is told.
  group('on a started layer', () {
    final local = [
      localPrefixOf(InternetAddress('127.0.0.1')),
      localPrefixOf(InternetAddress('fe80::1c2:3ff:fe44:5566')),
    ];
    LocalNetwork at(List<String> addresses) => localNetworkFromPrefixes([
          for (final a in addresses) localPrefixOf(InternetAddress(a)),
          ...local,
        ]);
    final v4 = at(['192.168.7.5']);
    final both = at(['192.168.7.5', '2001:db8:1::5']);
    final off = at([]);

    late GrassrootsNetwork network;
    late LocalNetwork attached;
    late List<(String?, String?)> changes;

    Future<void> startOn(LocalNetwork first) async {
      attached = first;
      network = GrassrootsNetwork(
        identity: await identity(),
        underlays: const {Underlay.lan, Underlay.wan},
        store: Store<AppState>(appReducer, initialState: const AppState()),
        sodium: sodium,
        localHostAddressReader: LoopbackHostReader().call,
        localNetworkReader: () async => attached,
        config: const GrassrootsNetworkConfig(
          announceInterval: Duration(minutes: 30),
        ),
      );
      addTearDown(network.dispose);
      expect(await network.initialize(), isTrue);
      await network.start();
      await network.debugLocalNetworkRead;
      changes = [];
      network.wan!.onNetworkChanged =
          (oldId, newId) => changes.add((oldId, newId));
    }

    Future<int> restartsOn(LocalNetwork next) async {
      final before = network.debugUdpRestartsScheduled;
      attached = next;
      await network.debugRefreshLocalNetwork();
      return network.debugUdpRestartsScheduled - before;
    }

    test('an IPv6 prefix that comes beside the IPv4 one, or goes, is told '
        'and restarts nothing', () async {
      await startOn(v4);
      expect(await restartsOn(both), 0);
      expect(await restartsOn(v4), 0);
      expect(await restartsOn(both), 0);
      expect(changes, [
        (v4.networkId, both.networkId),
        (both.networkId, v4.networkId),
        (v4.networkId, both.networkId),
      ]);
    }, timeout: Timeout.none);

    test('a move to another network of the same IPv4 prefix restarts once, '
        'also where its IPv6 prefix comes later', () async {
      await startOn(both);
      final other = at(['192.168.7.5', '2001:db8:2::5']);
      expect(await restartsOn(other), 1);
      expect(await restartsOn(v4), 0);
      expect(await restartsOn(both), 1);
    }, timeout: Timeout.none);

    test('Wi-Fi off and back, the IPv6 prefix later, restarts once, by the '
        'connection type', () async {
      await startOn(both);
      network.debugConnectivityChanged([ConnectivityResult.wifi]);
      final before = network.debugUdpRestartsScheduled;

      attached = off;
      network.debugConnectivityChanged([ConnectivityResult.none]);
      await pumpEventQueue();
      expect(network.debugUdpRestartsScheduled, before);

      attached = v4;
      network.debugConnectivityChanged([ConnectivityResult.wifi]);
      await pumpEventQueue();
      expect(network.debugUdpRestartsScheduled, before + 1);

      expect(await restartsOn(both), 0);
    }, timeout: Timeout.none);

    test('Wi-Fi off and on at another network restarts once', () async {
      await startOn(both);
      network.debugConnectivityChanged([ConnectivityResult.wifi]);
      final before = network.debugUdpRestartsScheduled;

      attached = off;
      network.debugConnectivityChanged([ConnectivityResult.none]);
      await pumpEventQueue();
      attached = at(['172.20.10.2']);
      network.debugConnectivityChanged([ConnectivityResult.wifi]);
      await pumpEventQueue();
      expect(network.debugUdpRestartsScheduled, before + 1);

      expect(await restartsOn(both), 1, reason: 'a later move is a move');
    }, timeout: Timeout.none);
  });

  test('onNetworkChanged fires with the old and new fingerprint', () async {
    final self = await identity();
    final store = Store<AppState>(appReducer, initialState: const AppState());
    final network = GrassrootsNetwork(
      identity: self,
      underlays: const {Underlay.pan, Underlay.lan, Underlay.wan},
      store: store,
      sodium: sodium,
    );

    final changes = <(String?, String?)>[];
    final firstChange = Completer<void>();
    network.wan!.onNetworkChanged = (oldId, newId) {
      changes.add((oldId, newId));
      if (!firstChange.isCompleted) firstChange.complete();
    };

    // The construction-time read reports the first attachment: null -> id;
    // a machine attached to no local network has nothing to report.
    if ((await readLocalNetwork()).networkId != null) {
      await firstChange.future;
    }

    if (changes.isNotEmpty) {
      expect(changes.single.$1, isNull);
      expect(changes.single.$2, network.wan!.networkIdentity());
    } else {
      // No non-loopback interface on this machine: attached to no local
      // network, so there is nothing to report.
      expect(network.wan!.networkIdentity(), isNull);
    }
    await network.dispose();
  }, timeout: Timeout.none);
}
