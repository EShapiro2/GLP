/// The phone's layer (GrassrootsNetwork) before its start: a Sphere App shows
/// its first screen and then starts the layer (lib/main_sphere.dart), so what
/// the agent declares and sends before the start stands in the layer.  A
/// message sent before the layer starts is kept on the phone before `send`
/// returns, is there in the layer of the next opening when the app is closed
/// before the start, and arrives, once, when the layer runs.
library;

import 'dart:async';
import 'dart:convert';

import 'package:cryptography/cryptography.dart' show Ed25519;
import 'package:flutter/services.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:glp_runtime/multiagent/glp_network.dart' as glp;
import 'package:grassroots_networking/src/grassroots_network.dart';
import 'package:grassroots_networking_core/src/headless/headless_grassroots_network.dart';
import 'package:grassroots_networking_core/src/headless/libsodium_loader.dart'
    show initHeadlessSodium;
import 'package:grassroots_networking_core/src/models/identity.dart';
import 'package:grassroots_networking_core/src/models/underlay.dart';
import 'package:grassroots_networking_core/src/protocol/outbound_queue_store.dart';
import 'package:grassroots_networking_core/src/store/store.dart';
import 'package:grassroots_networking_glue/grassroots_glp_network.dart';
import 'package:redux/redux.dart';
import 'package:shared_preferences/shared_preferences.dart';
import 'package:sodium/sodium_sumo.dart';

void main() {
  TestWidgetsFlutterBinding.ensureInitialized();
  SodiumSumo? sodium;
  String? noSodium;
  setUpAll(() async {
    try {
      sodium = await initHeadlessSodium();
    } on Object catch (e) {
      noSodium = 'no libsodium: $e';
    }
  });
  setUp(() {
    SharedPreferences.setMockInitialValues({});
    final messenger =
        TestDefaultBinaryMessengerBinding.instance.defaultBinaryMessenger;
    messenger.setMockMethodCallHandler(
        const MethodChannel('dev.fluttercommunity.plus/connectivity'),
        (call) async => ['wifi']);
    messenger.setMockStreamHandler(
        const EventChannel('dev.fluttercommunity.plus/connectivity_status'),
        MockStreamHandler.inline(onListen: (arguments, events) {}));
  });

  Future<GrassrootsIdentity> identity(int fill) async =>
      GrassrootsIdentity.create(
          keyPair: await Ed25519()
              .newKeyPairFromSeed(Uint8List.fromList(List.filled(32, fill))));

  GrassrootsNetwork phone(GrassrootsIdentity id) => GrassrootsNetwork(
        identity: id,
        underlays: const {Underlay.pan, Underlay.lan, Underlay.wan},
        store: Store<AppState>(appReducer, initialState: const AppState()),
        sodium: sodium!,
        config: const GrassrootsNetworkConfig(
            announceInterval: Duration(seconds: 2)),
      );

  for (final closed in [false, true]) {
    test(
        'a message sent before the layer starts arrives once'
        '${closed ? ', and so does an older one, of an app closed before its layer started' : ''}',
        () async {
      if (noSodium != null) return markTestSkipped(noSodium!);
      final aliceId = await identity(closed ? 0x61 : 0x51);
      final bobId = await identity(closed ? 0x62 : 0x52);
      final bob = HeadlessGrassrootsNetwork(
          identity: bobId,
          sodium: sodium!,
          outboundQueueStore: MemoryOutboundQueueStore());
      addTearDown(bob.dispose);
      final got = <String>[], sent = closed ? ['older', 'early'] : ['early'];
      final all = Completer<void>();
      bob.onMessageReceived = (sender, payload, id, senderId, underlay) {
        got.add(utf8.decode(payload));
        if (got.toSet().length == sent.length && !all.isCompleted) {
          all.complete();
        }
        unawaited(bob.acknowledge(id));
      };
      bob.putKnownPeer(aliceId.publicKey);
      expect(await bob.start(), isTrue);

      final bobKey = glp.PubKey.fromList(bobId.publicKey);
      // What the runtime does at a restart, before the start of the layer.
      void declares(GrassrootsGlpNetwork net) {
        net.putKnownPeer(bobKey);
        net.setTrustLevel(glp.ProximityUnderlay.lan, glp.TrustLevel.open);
        net.putRendezvousServer(
            glp.PubKey.fromList(List.filled(32, 7)), '127.0.0.1:9');
      }

      var alice = phone(aliceId);
      var net = GrassrootsGlpNetwork(alice);
      declares(net);
      await net.send(bobKey, Uint8List.fromList(utf8.encode(sent.first)));
      if (closed) {
        await alice.dispose();
        alice = phone(aliceId);
        net = GrassrootsGlpNetwork(alice);
        declares(net);
        await net.send(bobKey, Uint8List.fromList(utf8.encode(sent.last)));
      }
      addTearDown(alice.dispose);
      expect(await alice.initialize(), isTrue);
      net.putPeerAddress(bobKey, '127.0.0.1:${bob.boundPort}');
      await all.future.timeout(const Duration(seconds: 60));
      // Long enough for a second delivery, were there one.
      await Future<void>.delayed(const Duration(seconds: 8));
      expect(got..sort(), sent..sort());
      expect(alice.store.state.settings.trustLevelOf(ProximityUnderlay.lan).name,
          'open');
    }, timeout: const Timeout(Duration(minutes: 2)));
  }
}
