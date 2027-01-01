/// Two phones of the Childhood Sphere App that are far from each other, over
/// GNA's layer on this machine's loopback, with the rendezvous server's own
/// program, programs/examples/rendezvous/rv_agent.glp (GNA, Section 6,
/// "Reconnection"; programs/vglp/cva/platform/sphere.glp.txt, "A phone that is
/// far").
///
/// Alice and Bob meet and befriend while each phone knows the address of the
/// other, as phones that are near.  Then both apps are closed and opened
/// again, each over a new layer at a new address, which knows no address of
/// the other.  Each has the permission that the other gave, the server tells
/// each the address of the other, and a message arrives.
///
/// A stranger who gives Alice's phone a permission is told no address of hers:
/// her phone asks the server only for an agent that its state names.
///
/// With no server the message does not arrive, so it is the server that
/// brings the two together.
///
/// Needs a native libsodium; skips itself when there is none.
@Timeout(Duration(minutes: 5))
library;

import 'dart:async';
import 'dart:io';
import 'dart:typed_data';

import 'package:cryptography/cryptography.dart' show Ed25519;
import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/isolate_protocol.dart' show screenTermOf;
import 'package:glp_multiagent/sphere_host.dart';
import 'package:glp_multiagent/sphere_screen.dart' show messagesOf;
import 'package:glp_multiagent/superapp_host.dart';
import 'package:glp_multiagent/ui_runtime/term.dart';
import 'package:glp_runtime/multiagent/agent_runtime.dart';
import 'package:glp_runtime/multiagent/agent_state_store.dart';
import 'package:glp_runtime/multiagent/glp_network.dart' as glp;
import 'package:glp_runtime/runtime/terms.dart' as rt;
import 'package:grassroots_networking_core/grassroots_networking_core.dart'
    hide ProximityUnderlay;
import 'package:grassroots_networking_glue/headless_glp_network.dart';
import 'package:sodium/sodium_sumo.dart';

import 'helpers/air.dart' show airApp;
import 'helpers/sphere_phone.dart';
import 'programs_dir.dart';

void main() {
  SodiumSumo? sodium;
  String? noSodium;
  late final SphereBuild built;
  final dir = Directory.systemTemp.createTempSync('sphere_far');

  setUpAll(() async {
    try {
      sodium = await initHeadlessSodium();
    } on Object catch (e) {
      noSodium = 'no libsodium: $e';
      return;
    }
    built = await buildSphere(dir);
  });
  tearDownAll(() {
    if (noSodium == null) built.sphere.deleteSync(recursive: true);
    dir.deleteSync(recursive: true);
  });

  Future<GrassrootsIdentity> identity(int fill) async =>
      GrassrootsIdentity.create(
          keyPair: await Ed25519()
              .newKeyPairFromSeed(Uint8List.fromList(List.filled(32, fill))));

  /// The rendezvous server: its key and its address.
  Future<Service> server(int fill) async {
    final probe = await RawDatagramSocket.bind(InternetAddress.loopbackIPv4, 0);
    final port = probe.port;
    probe.close();
    final id = await identity(fill), address = '127.0.0.1:$port';
    final layer = HeadlessGrassrootsNetwork(
      identity: id,
      serverAddress: ServerAddress(listenPort: port, publicAddress: address),
      rendezvousServer: true,
      sodium: sodium!,
      outboundQueueStore: MemoryOutboundQueueStore(),
    );
    final agent = AgentRuntime(
      agentId: 'rendezvous',
      program: '${programsDir()}/examples/rendezvous/rv_agent.glp',
      rootSelfGlpPath: '${programsDir()}/self.glp',
      network: HeadlessGlpNetwork(layer),
    );
    addTearDown(() async {
      agent.dispose();
      await layer.dispose();
    });
    await agent.initialize();
    expect(await layer.start(), isTrue);
    return (
      kind: ServiceKind.rendezvous,
      key: glp.PubKey.fromList(id.publicKey).hex,
      address: address
    );
  }

  /// The queue that each phone's layer keeps on the phone.
  final queues = <String, MemoryOutboundQueueStore>{};

  /// A phone over a new layer at a new address.  The agent starts first, and
  /// then, unless [online] is false, the layer.
  Future<(SpherePhone, HeadlessGrassrootsNetwork)> phone(
      String name, int fill, List<Service> services,
      {bool online = true}) async {
    final layer = HeadlessGrassrootsNetwork(
      identity: await identity(fill),
      sodium: sodium!,
      outboundQueueStore: queues[name] ??= MemoryOutboundQueueStore(),
    );
    final net = HeadlessGlpNetwork(layer);
    final p = SpherePhone(
        name,
        sphereHost(
          agentId: name,
          program: built.glp.sphereProgram(built.name),
          compiled: built.compiled,
          rootSelfGlpPath: built.glp.rootSelfGlp,
          network: net,
          kind: isPerson,
          services: services,
          stateStore: FileAgentStateStore('${dir.path}/$name.state'),
          installedApp: airApp,
        ),
        net);
    await p.host.start();
    if (online) expect(await layer.start(), isTrue);
    return (p, layer);
  }

  /// Alice and Bob befriend, then both apps are opened again elsewhere, and
  /// Alice writes to Bob.
  ///
  /// With [beforeNetwork], Alice writes before the layer of her phone starts,
  /// closes the app, and opens it again.
  Future<(SpherePhone, SpherePhone)> goApart(int fill, List<Service> services,
      {bool beforeNetwork = false}) async {
    final names = ('alice$fill', 'bob$fill');
    var (alice, a) = await phone(names.$1, fill, services);
    var (bob, b) = await phone(names.$2, fill + 1, services);
    for (final p in [alice, bob]) {
      await p.until('the screen', () => p.view.screen != null);
      await p.view.undertake();
      await p.until('undertaken', () => p.screen.undertaken);
    }
    // They are near: each layer finds the other, and knows its address.
    a.wan.putPeerAddress(b.getIdentity(), '127.0.0.1:${b.boundPort}');
    b.wan.putPeerAddress(a.getIdentity(), '127.0.0.1:${a.boundPort}');
    alice.net.onPeerDiscovered
        ?.call(bob.net.getIdentity(), glp.ProximityUnderlay.pan);
    bob.net.onPeerDiscovered
        ?.call(alice.net.getIdentity(), glp.ProximityUnderlay.pan);
    await alice.until('Bob near', () => alice.screen.near.contains(bob.key));
    await alice.press('Acquaint', values: [GAtom(bob.key)]);
    await bob.yes();
    await alice.until('contact', () => alice.has('Contacts', bob.key));
    await alice.press('Befriend', with_: bob.key);
    await bob.yes();
    await alice.until('friend', () => alice.has('Friends', bob.key));
    await bob.until('friend', () => bob.has('Friends', alice.key));
    // The permissions pass: for three seconds neither phone has one to send.
    final since = Stopwatch()..start();
    while (since.elapsed < const Duration(seconds: 3)) {
      for (final (p, name) in [(alice, names.$1), (bob, names.$2)]) {
        if ((await queues[name]!.load(p.key)).isNotEmpty) since.reset();
      }
      await Future<void>.delayed(const Duration(milliseconds: 100));
    }

    for (final (p, layer) in [(alice, a), (bob, b)]) {
      expect(await p.host.save(), isTrue);
      p.host.dispose();
      await layer.dispose();
      expect(p.errors, isEmpty);
    }
    if (beforeNetwork) {
      (alice, a) = await phone(names.$1, fill, services, online: false);
      await alice.until('the friend', () => alice.has('Friends', bob.key));
      final queue = queues[names.$1]!;
      Future<List<OutboundQueueEntry>> toBob() async => [
            for (final e in await queue.load(alice.key))
              if (e.recipientHex == bob.key) e
          ];
      expect(await toBob(), isEmpty);
      await alice
          .press('Message', with_: bob.key, values: [const GAtom('From afar')]);
      // The request waits until the phone reaches Bob's (IVMAT, Section 8).
      await alice.until(
          'the message that waits', () => alice.screen.waiting.isNotEmpty);
      expect(await toBob(), isEmpty);
      expect(await alice.host.save(), isTrue);
      alice.host.dispose();
      await a.dispose();
      expect(alice.errors, isEmpty);
    }
    (alice, a) = await phone(names.$1, fill, services);
    (bob, b) = await phone(names.$2, fill + 1, services);
    addTearDown(() async {
      for (final (p, layer) in [(alice, a), (bob, b)]) {
        p.host.dispose();
        await layer.dispose();
      }
    });
    expect(a.wan.observedPeerAddress(b.getIdentity()), isNull);
    await alice.until('the friend', () => alice.has('Friends', bob.key));
    if (!beforeNetwork) {
      await alice
          .press('Message', with_: bob.key, values: [const GAtom('From afar')]);
    }
    return (alice, bob);
  }

  bool arrived(SpherePhone alice, SpherePhone bob) =>
      bob.view.screen != null &&
      messagesOf(bob.screen, GAtom(alice.key))
          .any((m) => m.text == 'From afar');

  test('friends who went apart find each other by the rendezvous server',
      () async {
    if (noSodium != null) return markTestSkipped(noSodium!);
    final (alice, bob) = await goApart(0x21, [await server(0x20)]);
    final clock = Stopwatch()..start();
    await bob.until('the message', () => arrived(alice, bob));
    printOnFailure('arrived in ${clock.elapsedMilliseconds} ms');
    expect([...alice.errors, ...bob.errors], isEmpty);
  });

  test('a message written before the network starts arrives, also when the app '
      'is closed before the network starts', () async {
    if (noSodium != null) return markTestSkipped(noSodium!);
    final (alice, bob) =
        await goApart(0x41, [await server(0x40)], beforeNetwork: true);
    await bob.until('the message', () => arrived(alice, bob));
    expect([...alice.errors, ...bob.errors], isEmpty);
  });

  test('a stranger who gives a phone a permission gets no address of it',
      () async {
    if (noSodium != null) return markTestSkipped(noSodium!);
    final rv = await server(0x50);
    final kept = MemoryOutboundQueueStore();
    final layer = HeadlessGrassrootsNetwork(
        identity: await identity(0x53),
        sodium: sodium!,
        outboundQueueStore: kept);
    final stranger = AgentRuntime(
      agentId: 'stranger',
      program: '${programsDir()}/tests/spheres/stranger/self.glp',
      rootSelfGlpPath: '${programsDir()}/self.glp',
      network: HeadlessGlpNetwork(layer),
    );
    addTearDown(() async {
      stranger.dispose();
      await layer.dispose();
    });
    final told = <String>[];
    stranger.onUserOutput = (t) => told.add(formatTerm(screenTermOf(t)));
    await stranger.initialize();
    expect(await layer.start(), isTrue);

    Future<void> waits(String what, bool Function() test) async {
      for (var i = 0; !test(); i++) {
        if (i > 1500) fail('no $what; the stranger is told $told');
        await Future<void>.delayed(const Duration(milliseconds: 20));
      }
    }

    // Alice's phone, whose layer knows the stranger's key and address.
    final sees = layer.getIdentity();
    var (alice, a) = await phone('alice50', 0x51, [rv]);
    await alice.until('the screen', () => alice.view.screen != null);
    a.wan.putPeerAddress(sees, '127.0.0.1:${layer.boundPort}');
    layer.wan.putPeerAddress(a.getIdentity(), '127.0.0.1:${a.boundPort}');
    await stranger.injectUserInput(rt.StructTerm('gives', [
      rt.ConstTerm(alice.key),
      rt.ConstTerm(rv.key),
      rt.ConstTerm(rv.address),
    ]));
    await waits('permission given', () => told.contains('gave'));
    await Future<void>.delayed(const Duration(seconds: 3));
    expect(await kept.load(glp.PubKey.fromList(sees).hex), isEmpty,
        reason: 'the permission is delivered');

    // At its new address the phone asks the server for whom it may.
    expect(await alice.host.save(), isTrue);
    alice.host.dispose();
    await a.dispose();
    (alice, a) = await phone('alice50', 0x51, [rv]);
    addTearDown(() async {
      alice.host.dispose();
      await a.dispose();
    });
    await alice.until('the screen', () => alice.view.screen != null);
    await Future<void>.delayed(const Duration(seconds: 20));
    expect(told, ['gave']);
    expect([...alice.errors], isEmpty);
  });

  test('with no server they do not', () async {
    if (noSodium != null) return markTestSkipped(noSodium!);
    final (alice, bob) = await goApart(0x31, const []);
    await Future<void>.delayed(const Duration(seconds: 25));
    expect(arrived(alice, bob), isFalse);
  });
}
