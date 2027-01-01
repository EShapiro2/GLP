/// The rendezvous server of a guardian, an organisation of the Childhood
/// sphere whose app runs on a server with no screen: a founder founds it and
/// opens it, a parent and the child come to know it, and the parent presents to
/// it the child's permission (Digital Whereabouts, clause 1; Rendezvous, clause
/// 4).  The server's program does not yet tell the two phones each other's
/// address.
///
/// Needs a native libsodium; skips itself when there is none.
@Timeout(Duration(minutes: 10))
library;

import 'dart:async';
import 'dart:io';
import 'dart:typed_data';

import 'package:cryptography/cryptography.dart' show Ed25519;
import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/sphere_host.dart';
import 'package:glp_multiagent/superapp_host.dart';
import 'package:glp_multiagent/ui_runtime/term.dart';
import 'package:glp_runtime/multiagent/agent_state_store.dart';
import 'package:glp_runtime/multiagent/glp_network.dart' as glp;
import 'package:glp_runtime/multiagent/identity.dart' show PersonIdentity;
import 'package:glp_runtime/multiagent/stored_program.dart';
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
  late final StoredProgram onServer;
  final dir = Directory.systemTemp.createTempSync('sphere_server');

  setUpAll(() async {
    try {
      sodium = await initHeadlessSodium();
    } on Object catch (e) {
      noSodium = 'no libsodium: $e';
      return;
    }
    built = await buildSphere(dir);
    // The app of a server: x is a service (developer.glp).
    final d = File('${built.sphere.path}/app/developer.glp');
    final phone = d.readAsStringSync();
    d.writeAsStringSync(
        phone.replaceFirst('\nservice(no).', '\nservice(yes).'));
    onServer = StoredProgram.compile('${built.sphere.path}/app',
        rootSelfGlpPath: '${programsDir()}/self.glp',
        host: PersonIdentity.generate(),
        hostsOwn: true);
    d.writeAsStringSync(phone);
  });
  tearDownAll(() {
    if (noSodium == null) built.sphere.deleteSync(recursive: true);
    dir.deleteSync(recursive: true);
  });

  Future<GrassrootsIdentity> identity(int fill) async =>
      GrassrootsIdentity.create(
          keyPair: await Ed25519()
              .newKeyPairFromSeed(Uint8List.fromList(List.filled(32, fill))));

  Future<(SpherePhone, HeadlessGrassrootsNetwork)> agent(
      String name, int fill, String kind,
      {List<Service> services = const [], ServerAddress? at}) async {
    final layer = HeadlessGrassrootsNetwork(
      identity: await identity(fill),
      serverAddress: at,
      rendezvousServer: at != null,
      sodium: sodium!,
      outboundQueueStore: MemoryOutboundQueueStore(),
    );
    final net = HeadlessGlpNetwork(layer);
    final p = SpherePhone(
        name,
        sphereHost(
          agentId: name,
          program: built.glp.sphereProgram(built.name),
          compiled: at != null ? onServer : built.compiled,
          rootSelfGlpPath: built.glp.rootSelfGlp,
          network: net,
          kind: kind,
          services: services,
          stateStore: FileAgentStateStore('${dir.path}/$name.state'),
          installedApp: airApp,
        ),
        net);
    await p.host.start();
    expect(await layer.start(), isTrue);
    addTearDown(() async {
      p.host.dispose();
      await layer.dispose();
    });
    await p.until('the screen', () => p.view.screen != null);
    return (p, layer);
  }

  void near((SpherePhone, HeadlessGrassrootsNetwork) a,
      (SpherePhone, HeadlessGrassrootsNetwork) b) {
    a.$2.wan.putPeerAddress(b.$2.getIdentity(), '127.0.0.1:${b.$2.boundPort}');
    b.$2.wan.putPeerAddress(a.$2.getIdentity(), '127.0.0.1:${a.$2.boundPort}');
    a.$1.net.onPeerDiscovered
        ?.call(b.$1.net.getIdentity(), glp.ProximityUnderlay.pan);
    b.$1.net.onPeerDiscovered
        ?.call(a.$1.net.getIdentity(), glp.ProximityUnderlay.pan);
  }

  test(
      'a founder opens a server that has no screen, and a parent and a child come to it',
      () async {
    if (noSodium != null) return markTestSkipped(noSodium!);
    final probe = await RawDatagramSocket.bind(InternetAddress.loopbackIPv4, 0);
    final port = probe.port;
    probe.close();
    final address = '127.0.0.1:$port';
    final dave = await agent('dave', 0x60, isOperated,
        at: ServerAddress(listenPort: port, publicAddress: address));
    final services = [
      (kind: ServiceKind.rendezvous, key: dave.$1.key, address: address)
    ];
    final alice = await agent('alice60', 0x61, isPerson, services: services);
    await alice.$1.view.undertake();
    await alice.$1.until('undertaken', () => alice.$1.screen.undertaken);
    await dave.$1.view.choose(alice.$1.key);
    await alice.$1.until('the server\'s key',
        () => alice.$1.screen.newPhones.contains(dave.$1.key));
    await alice.$1.press('Found', values: [
      GAtom(dave.$1.key),
      const GAtom('An officer decides.'),
      const GAtom('Founder')
    ]);
    await alice.$1
        .until('the server', () => alice.$1.button('Open server') != null);
    await alice.$1.press('Open server', with_: dave.$1.key);
    await alice.$1.until('the open server',
        () => alice.$1.button('Sign link', dave.$1.key) != null);

    // Bob, a parent, comes to know the server by its officer, and his child
    // Wendy by him.
    final bob = await agent('bob62', 0x62, isPerson, services: services);
    await bob.$1.view.undertake();
    await bob.$1.until('undertaken', () => bob.$1.screen.undertaken);
    near(alice, bob);
    await alice.$1
        .until('Bob near', () => alice.$1.screen.near.contains(bob.$1.key));
    await alice.$1.press('Acquaint', values: [GAtom(bob.$1.key)]);
    await bob.$1.yes();
    await alice.$1.until('contact', () => alice.$1.has('Contacts', bob.$1.key));
    await alice.$1.press('Organisation acquaint',
        with_: dave.$1.key, values: [GAtom(bob.$1.key)]);
    await bob.$1.yes();
    await bob.$1.until('the server', () => bob.$1.has('Contacts', dave.$1.key));
    final wendy = await agent('wendy63', 0x63, isOperated, services: services);
    near(bob, wendy);
    await wendy.$1
        .until('Bob near', () => wendy.$1.screen.near.contains(bob.$1.key));
    await wendy.$1.view.choose(bob.$1.key);
    await bob.$1.until('the child\'s key',
        () => bob.$1.screen.newPhones.contains(wendy.$1.key));
    await bob.$1.press('Create child', values: [GAtom(wendy.$1.key)]);
    await bob.$1.until('the child', () => bob.$1.has('Children', wendy.$1.key));
    // Bob's phone tells Wendy's of the server, and hers gives Bob a permission
    // that names it (Digital Whereabouts, clause 1).
    await wendy.$1.until(
        'the server', () => wendy.$1.has('Who can reach me', dave.$1.key));
    await bob.$1.until('the permission', () => bob.$1.button('Reach') != null);
    expect(dave.$1.has('Contacts', wendy.$1.key), isFalse);
    await bob.$1.view.press(bob.$1.button('Reach')!, const []);
    await bob.$1.until('the act', () => bob.$1.screen.waiting.isEmpty);
    expect(bob.$1.view.notice, isNull);
    for (final (p, _) in [alice, bob, wendy, dave]) {
      expect(p.errors, isEmpty);
    }
  });
}
