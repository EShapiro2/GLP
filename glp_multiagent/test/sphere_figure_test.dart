/// Prints what two parents, Alice and Bob, and their children, Wendy and Will,
/// see in the Childhood Sphere App on four phones, for Figure 2 of the paper on
/// CSSN (test/sphere_figure_pictures_test.dart draws them):
///
///   FIGURE_OUT=<directory> flutter test test/sphere_figure_test.dart
///
/// It takes minutes, so it runs only where FIGURE_OUT is given.
@Timeout(Duration(minutes: 9))
library;

import 'dart:async';
import 'dart:io';

import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/glp_sources.dart';
import 'package:glp_multiagent/isolate_protocol.dart' show screenTermOf;
import 'package:glp_multiagent/sphere_host.dart';
import 'package:glp_multiagent/ui_runtime/term.dart';
import 'package:glp_runtime/multiagent/agent_state_store.dart';
import 'package:glp_runtime/multiagent/simulation_network.dart'
    show generateKeyPair;
import 'package:glp_runtime/multiagent/stored_program.dart';

import 'helpers/air.dart';
import 'helpers/sphere_phone.dart';

void main() {
  setUpAll(() => SpherePhone.patience = const Duration(seconds: 90));
  late final Directory sphere;
  late final GlpPaths glp;
  late final StoredProgram compiled;
  final dir = Directory.systemTemp.createTempSync('sphere');
  // A message waits until the two phones have a session, as in GNA's layer.
  final air = Air(sessionsByRecognition: true);

  setUpAll(() async {
    final built = await buildSphere(dir);
    final name = built.name;
    sphere = built.sphere;
    glp = built.glp;
    compiled = built.compiled;
    expect(Directory(glp.sphereProgram(name)).existsSync(), isFalse);
    expect(readSphereFile(glp.sphereDir(name)), contains('Childhood'));
  });
  tearDownAll(() {
    sphere.deleteSync(recursive: true);
    dir.deleteSync(recursive: true);
  });

  SpherePhone phone(String name, AirKeyPair keys, [String kind = isPerson]) {
    final net = AirNetwork(keys, air);
    return SpherePhone(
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

  // FIGURE_OUT=<directory> takes what each phone was told at each moment there.
  final out = Platform.environment['FIGURE_OUT'];
  test('two parents and two children: an acquaintance, a befriending, of age',
      () async {
    final alice = phone('alice', _keys(0)), bob = phone('bob', _keys(1));
    final wendy = phone('wendy', _keys(2), isOperated),
        will = phone('will', _keys(3), isOperated);
    final all = [alice, bob, wendy, will];
    // The last term of each kind that the program or the phone gave the screen.
    final last = <String, Map<String, GTerm>>{};
    final asked = <String>{};
    var answers = true;
    void yes(SpherePhone p) {
      for (final q in p.screen.questions) {
        if (asked.add('${p.name} ${formatTerm(q.asked)}')) {
          Timer.run(() => p.view.answer(q, true));
        }
      }
    }

    for (final p in all) {
      final told = p.host.onUserOutput;
      p.host.onUserOutput = (t) {
        final s = screenTermOf(t);
        if (s is GStruct) (last[p.name] ??= {})[s.functor] = s;
        told?.call(t);
      };
      await p.host.start();
      await p.until('the screen', () => p.view.screen != null);
      p.view.addListener(() {
        if (answers) yes(p);
      });
    }
    void save(String moment) {
      Directory(out!).createSync(recursive: true);
      for (final p in all) {
        File('$out/$moment-${p.name}.txt').writeAsStringSync([
          p.key,
          for (final t in last[p.name]!.values) formatTerm(t),
          '',
        ].join('\n'));
      }
      print('saved $moment');
    }

    Future<void> press(SpherePhone p, String title, List<String> those,
        [List<GTerm> values = const [],
        Map<String, String> places = const {}]) async {
      SphereButton? b() => p.screen.buttons
          .where((b) =>
              isCalled(b, title) &&
              those.every((q) => b.shown.any((v) => textOf(v.value) == q)) &&
              b.shown.every((v) =>
                  (places[v.name] ?? textOf(v.value)) == textOf(v.value)))
          .firstOrNull;
      await p.until('the button $title', () => b() != null);
      await p.view.press(b()!, values);
      print('${p.name} $title');
    }

    /// Waits for the question of each of [those], saves the moment, and says
    /// yes on each phone.
    Future<void> questions(String moment, List<SpherePhone> those) async {
      for (final p in those) {
        await p.until('a question', () => p.screen.questions.isNotEmpty);
      }
      save(moment);
      answers = true;
      all.forEach(yes);
    }

    GAtom a(String t) => GAtom(t);
    for (final p in [alice, bob]) {
      await p.view.undertake();
      await p.until('undertaken', () => p.screen.undertaken);
      // Not the act of the contract: after it Befriend stays half done (GUI T5
      // to vGLP T43, 2026-12-31 15:02 UTC).
      await p.view.send(const GAtom('open_place'));
    }
    for (final (p, n) in [(alice, 'Alice'), (bob, 'Bob')]) {
      await press(p, 'Write', [], [a(n), a(n)]);
      await p.until('the name', () => p.has('Public name', n));
    }
    await alice.until('Bob near', () => alice.screen.near.contains(bob.key));
    save('1-near');
    answers = false;
    await press(alice, 'Acquaint', [], [a(bob.key)]);
    await questions('2-acquaint', [bob]);
    await alice.until('contact', () => alice.has('Contacts', bob.key));
    await bob.until('contact', () => bob.has('Contacts', alice.key));
    save('3-acquainted');
    answers = true;
    await press(alice, 'Befriend', [bob.key]);
    await alice.until('friend', () => alice.has('Friends', bob.key));
    for (final (ward, guardian, n) in [
      (wendy, alice, 'Wendy'),
      (will, bob, 'Will')
    ]) {
      await ward.until(
          'the guardian', () => ward.screen.near.contains(guardian.key));
      await ward.view.choose(guardian.key);
      await guardian.until('the key of the ward',
          () => guardian.screen.newPhones.contains(ward.key));
      await press(guardian, 'Create child', [], [a(ward.key)]);
      await guardian.until(
          'the child', () => guardian.has('Children', ward.key));
      await press(guardian, 'Write child', [ward.key], [a(n), a(n)]);
      await ward.until('the name', () => ward.has('Public name', n));
    }
    await press(alice, 'Child acquaint', [wendy.key, bob.key]);
    await bob.until('Wendy', () => bob.has('Contacts', wendy.key));
    await press(bob, 'Child acquaint', [will.key, alice.key]);
    await alice.until('Will', () => alice.has('Contacts', will.key));
    final both = {'Will': will.key, 'Bob': bob.key};
    await press(
        alice, 'Children acquaint', [wendy.key, will.key], const [], both);
    await wendy.until('Will', () => wendy.has('Contacts', will.key));
    await will.until('Wendy', () => will.has('Contacts', wendy.key));
    save('4-before-befriend');
    answers = false;
    await press(
        alice, 'Children befriend', [wendy.key, will.key], const [], both);
    await questions('5-befriend', [bob, wendy, will]);
    await wendy.until('friend', () => wendy.has('Friends', will.key));
    await will.until('friend', () => will.has('Friends', wendy.key));
    // Will's phone then shows its name for friends.
    await wendy.until(
        'the name of Will', () => wendy.view.names[will.key] == 'Will');
    save('6-befriended');
    answers = false;
    await press(wendy, 'Allow', [], [a('foxes.example')]);
    await questions('7-site', [alice]);
    await wendy.until('the site', () => wendy.has('Sites', 'foxes.example'));
    answers = false;
    await press(alice, 'Of age', [wendy.key]);
    await questions('8-of-age', [wendy]);
    await alice.until('no child', () => !alice.has('Children', wendy.key));
    await Future<void>.delayed(const Duration(seconds: 5));
    save('9-aged');
    for (final p in all) {
      expect(p.errors, isEmpty);
      p.host.dispose();
    }
  }, skip: out == null ? 'FIGURE_OUT names no directory' : false);
}

/// A key whose avatar has the colour [at]: each of the four has another.
AirKeyPair _keys(int at) {
  while (true) {
    final k = generateKeyPair();
    if (k.pub.hex.codeUnits.fold(0, (a, b) => a + b) % 7 == at) {
      return (pub: k.pub, priv: k.priv);
    }
  }
}
