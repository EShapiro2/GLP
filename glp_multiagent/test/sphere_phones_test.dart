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
import 'package:glp_multiagent/sphere_host.dart';
import 'package:glp_multiagent/sphere_screen.dart' show messagesOf;
import 'package:glp_multiagent/superapp_host.dart';
import 'package:glp_multiagent/ui_runtime/term.dart';
import 'package:glp_runtime/multiagent/agent_state_store.dart';
import 'package:glp_runtime/multiagent/simulation_network.dart'
    show generateKeyPair;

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
      if (clock.elapsed > const Duration(seconds: 60)) {
        throw StateError('$name waits for $what; buttons '
            '${[for (final b in screen.buttons) SphereView.keyOf(b)]}, '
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
  late final String program;
  final dir = Directory.systemTemp.createTempSync('sphere');
  final air = Air();

  setUpAll(() async {
    final programs = programsDir();
    program = '$programs/spheres/test_$pid';
    final r = await Process.run('sh', [
      '$programs/vglp/cva/platform/sphere.sh',
      '$programs/spheres/childhood/sphere.txt',
      program,
    ]);
    if (r.exitCode != 0) {
      throw StateError('sphere.sh: ${r.stdout}\n${r.stderr}');
    }
  });
  tearDownAll(() {
    if (Directory(program).existsSync()) {
      Directory(program).deleteSync(recursive: true);
    }
    dir.deleteSync(recursive: true);
  });

  _Phone phone(String name, AirKeyPair keys) {
    final net = AirNetwork(keys, air);
    return _Phone(
        name,
        sphereHost(
          agentId: name,
          program: program,
          rootSelfGlpPath: '${programsDir()}/self.glp',
          network: net,
          kind: isPerson,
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
    await alice.view.giveName(bob.key, 'Bob');
    await alice.until('the name', () => alice.view.isNamed(bob.key));
    expect(alice.view.show(GAtom(bob.key)), 'Bob');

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
    expect(alice.view.show(GAtom(bob.key)), 'Bob');
    expect(alice.view.placeOpen, isNotNull);
    await alice
        .press('Message', with_: bob.key, values: [const GAtom('Again.')]);
    await bob.until('the second message',
        () => messagesOf(bob.screen, GAtom(alice.key)).length == 2);

    expect([...alice.errors, ...bob.errors], isEmpty);
    alice.host.dispose();
    bob.host.dispose();
  });
}
