/// The Childhood Sphere App on two phones in the [Air]: the program that
/// programs/vglp/cva/platform/sphere.sh prints of the sphere's contracts, run
/// by the app's own host (lib/sphere_host.dart), its two persons pressing the
/// buttons that the screens offer.  Each undertakes the contract; they open
/// their places and meet; they acquaint and befriend; one sends the other a
/// message; and an app that is closed and opened again has the same screen and
/// goes on.
@Timeout(Duration(minutes: 5))
library;

import 'dart:io';

import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/glp_sources.dart';
import 'package:glp_multiagent/sphere_host.dart';
import 'package:glp_multiagent/sphere_screen.dart' show messagesOf;
import 'package:glp_multiagent/superapp_host.dart';
import 'package:glp_multiagent/ui_runtime/term.dart';
import 'package:glp_runtime/multiagent/agent_state_store.dart';
import 'package:glp_runtime/multiagent/identity.dart' show PersonIdentity;
import 'package:glp_runtime/multiagent/simulation_network.dart'
    show generateKeyPair;
import 'package:glp_runtime/multiagent/stored_program.dart';

import 'helpers/air.dart';
import 'programs_dir.dart';

/// A phone: its app, and what its person sees and does.
class _Phone {
  final String name;
  final SuperAppHost host;
  final AirNetwork net;
  late final SphereView view = sphereView(host);
  final List<String> errors = [];
  _Phone(this.name, this.host, this.net) {
    host.onOutput = (line) {
      if (line.startsWith('[ERROR]') || line.contains('ABORT')) {
        errors.add(line);
      }
    };
    view;
  }

  String get key => host.key;
  SphereScreenTerm get screen => view.screen ?? const SphereScreenTerm();

  /// Waits until [test] holds of what the person sees.
  Future<void> until(String what, bool Function() test) async {
    final clock = Stopwatch()..start();
    while (!test()) {
      if (errors.isNotEmpty) throw StateError('$name: ${errors.first}');
      if (clock.elapsed > const Duration(seconds: 30)) {
        throw StateError('$name waits for $what; buttons '
            '${[for (final b in screen.buttons) SphereView.keyOf(b)]}, '
            'lists ${[for (final l in screen.lists) '${l.name}: ${l.rows.length}']}, '
            'waiting ${screen.waiting.map(formatTerm)}, '
            'notice ${view.notice}, errors $errors');
      }
      await Future<void>.delayed(const Duration(milliseconds: 20));
    }
  }

  SphereButton? button(String title, [String? with_]) => screen.buttons
      .where((b) =>
          b.title == title &&
          (with_ == null || b.shown.any((v) => textOf(v.value) == with_)))
      .firstOrNull;

  Future<void> press(String title,
      {String? with_, List<GTerm> values = const []}) async {
    await until('the button $title', () => button(title, with_) != null);
    await view.press(button(title, with_)!, values);
  }

  Future<void> yes() async {
    await until('a question', () => screen.questions.isNotEmpty);
    await view.answer(screen.questions.first, true);
  }

  bool has(String list, String who) => screen.lists.any((l) =>
      l.name == list &&
      l.rows.any(
          (r) => r.any((w) => w.value != null && textOf(w.value!) == who)));
}

void main() {
  late final Directory sphere;
  late final GlpPaths glp;
  late final StoredProgram compiled;
  final dir = Directory.systemTemp.createTempSync('sphere');
  // A message waits until the two phones have a session, as in GNA's layer.
  final air = Air(sessionsByRecognition: true);

  // The build of the app (phones/tools/build-sphere.sh): the program printed,
  // then compiled, then staged with what the phone reads besides; the phones
  // read the staged tree alone.
  setUpAll(() async {
    final programs = programsDir(), name = 'test_$pid';
    sphere = Directory('$programs/spheres/$name')..createSync();
    Future<void> run(String what, List<String> args,
        [Map<String, String>? env]) async {
      final r = await Process.run(what, args, environment: env);
      if (r.exitCode != 0) {
        throw StateError('$args: ${r.stdout}\n${r.stderr}');
      }
    }

    for (final f in ['sphere.txt', 'sphere.term']) {
      File('$programs/spheres/childhood/$f').copySync('${sphere.path}/$f');
    }
    await run('sh', [
      '$programs/vglp/cva/platform/sphere.sh',
      '${sphere.path}/sphere.txt',
      '${sphere.path}/app',
    ]);
    File('${sphere.path}/app.program').writeAsBytesSync(StoredProgram.compile(
            '${sphere.path}/app',
            rootSelfGlpPath: '$programs/self.glp',
            host: PersonIdentity.generate(),
            hostsOwn: true)
        .toBytes());
    await run('bash', ['tool/sync_glp_assets.sh', '--sphere', name],
        {'GLP_ASSETS_OUT': '${dir.path}/glp'});
    glp = GlpPaths('', '', '${dir.path}/glp/programs/self.glp');
    compiled = StoredProgram.fromBytes(
        File(glp.sphereCompiled(name)).readAsBytesSync());
    expect(Directory(glp.sphereProgram(name)).existsSync(), isFalse);
    expect(readSphereFile(glp.sphereDir(name)), contains('Childhood'));
  });
  tearDownAll(() {
    sphere.deleteSync(recursive: true);
    dir.deleteSync(recursive: true);
  });

  _Phone phone(String name, AirKeyPair keys, [String kind = isPerson]) {
    final net = AirNetwork(keys, air);
    return _Phone(
        name,
        sphereHost(
          agentId: name,
          program: glp.sphereProgram('test_$pid'),
          compiled: compiled,
          rootSelfGlpPath: glp.rootSelfGlp,
          network: net,
          kind: kind,
          stateStore: FileAgentStateStore('${dir.path}/$name.state'),
          installedApp: airApp,
        ),
        net);
  }

  test('two persons meet, befriend and write, and an app opened again goes on',
      () async {
    final aliceKeys = generateKeyPair(), bobKeys = generateKeyPair();
    AirKeyPair of(dynamic k) => (pub: k.pub, priv: k.priv);
    var alice = phone('alice', of(aliceKeys));
    final bob = phone('bob', of(bobKeys));
    final both = [alice, bob];
    await Future.wait([for (final p in both) p.host.start()]);
    for (final p in both) {
      await p.until('the text', () => p.view.texts.isNotEmpty);
      await p.until('the screen', () => p.view.screen != null);
      expect(p.screen.undertaken, isFalse);
      await p.view.undertake();
    }
    for (final p in both) {
      await p.until('undertaken', () => p.screen.undertaken);
      expect(p.view.placeOpen, isFalse);
      await p.view.place(open: true);
    }
    await alice.until('Bob near', () => alice.screen.near.contains(bob.key));
    expect(alice.view.show(GAtom(bob.key)), SphereView.digits(bob.key));

    await alice.press('Acquaint', values: [GAtom(bob.key)]);
    await bob.yes();
    await alice.until('contact', () => alice.has('Contacts', bob.key));
    await bob.until('contact', () => bob.has('Contacts', alice.key));

    await alice.press('Befriend', with_: bob.key);
    await bob.yes();
    await alice.until('friend', () => alice.has('Friends', bob.key));
    await bob.until('friend', () => bob.has('Friends', alice.key));

    await alice
        .press('Message', with_: bob.key, values: [const GAtom('Hi Bob!')]);
    await bob.until(
        'the message', () => messagesOf(bob.screen, GAtom(alice.key)).isNotEmpty);
    expect(messagesOf(bob.screen, GAtom(alice.key)).single.text, 'Hi Bob!');

    // Alice's app is closed, and opened again.
    expect(await alice.host.save(), isTrue);
    final before = [for (final b in alice.screen.buttons) SphereView.keyOf(b)];
    alice.net.leave();
    alice.host.dispose();
    alice = phone('alice', of(aliceKeys));
    await alice.host.start();
    expect(alice.host.agent.firstStart, isFalse);
    await alice.until('the screen again', () => alice.view.screen != null);
    expect([for (final b in alice.screen.buttons) SphereView.keyOf(b)], before);
    expect(alice.view.placeOpen, isTrue);
    await alice
        .press('Message', with_: bob.key, values: [const GAtom('Again.')]);
    await bob.until('the second message',
        () => messagesOf(bob.screen, GAtom(alice.key)).length == 2);

    // A group of the two, and a post of each, which its leader reads.
    const chat = GAtom('Chat');
    await alice.press('Create', values: [chat]);
    await alice.press('Join', with_: bob.key);
    await bob.yes();
    await alice.press('Post own', with_: 'Chat', values: [const GAtom('Mine')]);
    await bob.press('Post', with_: 'Chat', values: [const GAtom('Yours')]);
    await alice.until(
        'both posts', () => messagesOf(alice.screen, chat).length == 2);
    expect([for (final m in messagesOf(alice.screen, chat)) m.text],
        unorderedEquals(['Mine', 'Yours']));

    expect([...alice.errors, ...bob.errors], isEmpty);
    alice.host.dispose();
    bob.host.dispose();
  });

  test('a person enters a child, whose phone made its key', () async {
    AirKeyPair of(dynamic k) => (pub: k.pub, priv: k.priv);
    final alice = phone('alice2', of(generateKeyPair()));
    final carolKeys = generateKeyPair();
    var carol = phone('carol', of(carolKeys), isOperated);
    await Future.wait([for (final p in [alice, carol]) p.host.start()]);
    await alice.until('the screen', () => alice.view.screen != null);
    await alice.view.undertake();
    await alice.until('undertaken', () => alice.screen.undertaken);
    await carol.until('the screen', () => carol.view.screen != null);
    expect(carol.view.isNew, isTrue);
    expect(carol.view.placeOpen, isTrue);

    await alice.view.place(open: true);
    await carol.until('Alice near', () => carol.screen.near.contains(alice.key));
    await carol.view.choose(alice.key);
    await alice.until(
        'the new phone', () => alice.screen.newPhones.contains(carol.key));
    expect(carol.view.chosen, alice.key);

    expect(alice.button('Enter')!.fields.single.from, 'new_phone');
    await alice.press('Enter', values: [GAtom(carol.key)]);
    await alice.until('the child', () => alice.has('Children', carol.key));
    await carol.until('the agent', () => carol.view.child);
    expect(carol.view.isNew, isFalse);

    await carol.press('Child message',
        with_: alice.key, values: [const GAtom('I am here.')]);
    await alice.until('the message',
        () => messagesOf(alice.screen, GAtom(carol.key)).isNotEmpty);

    // The child's app is closed, and opened again.
    expect(await carol.host.save(), isTrue);
    carol.net.leave();
    carol.host.dispose();
    carol = phone('carol', of(carolKeys));
    await carol.host.start();
    await carol.until('the child again', () => carol.view.child);
    expect(carol.view.isNew, isFalse);
    await alice.press('Message',
        with_: carol.key, values: [const GAtom('Come home.')]);
    await carol.until('the message',
        () => messagesOf(carol.screen, GAtom(alice.key)).isNotEmpty);
    expect([...alice.errors, ...carol.errors], isEmpty);
    alice.host.dispose();
    carol.host.dispose();
  });
}
