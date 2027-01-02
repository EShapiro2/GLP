/// Prints the screens of a parent, two children and a teacher after a day with
/// the Childhood Sphere App on five phones, for the pictures of the pages and
/// for test/sphere_pages_test.dart:
///
///   PAGES_OUT=<directory> flutter test test/sphere_scene_test.dart
///
/// It takes minutes, so it runs only where PAGES_OUT is given.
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
  late final Directory sphere;
  late final GlpPaths glp;
  late final StoredProgram compiled;
  final dir = Directory.systemTemp.createTempSync('sphere');
  // A message waits until the two phones have a session, as in GNA's layer.
  final air = Air(sessionsByRecognition: true);

  setUpAll(() async {
    SpherePhone.patience = const Duration(seconds: 90);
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

  final out = Platform.environment['PAGES_OUT'];
  test('a day of a parent, two children and a teacher', () async {
    final alice = phone('alice', _keys()), bob = phone('bob', _keys());
    final carol = phone('carol', _keys(), isOperated),
        dave = phone('dave', _keys(), isOperated),
        school = phone('school', _keys(), isOperated);
    final all = [alice, bob, carol, dave, school];
    final last = <String, GTerm>{}, kinds = <String, GTerm>{};
    for (final p in all) {
      final told = p.host.onUserOutput;
      p.host.onUserOutput = (t) {
        final s = screenTermOf(t);
        if (s case GStruct(functor: 'screens')) last[p.name] = s;
        if (s case GStruct(functor: 'is_a')) kinds[p.name] = s;
        told?.call(t);
      };
      await p.host.start();
      await p.until('the screen', () => p.view.screen != null);
      final asked = <String>{};
      p.view.addListener(() {
        for (final q in p.screen.questions) {
          if (asked.add(formatTerm(q.asked))) {
            Timer.run(() => p.view.answer(q, true));
          }
        }
      });
    }
    // The button that shows each of [those], each in its place of [places],
    // with [values].  The phone of a guardian offers each person whom the
    // guardian knows as a ward and as a guardian.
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
      await p.until('the button $title of $those', () => b() != null);
      await p.view.press(b()!, values);
      print('${p.name} $title');
    }

    GAtom a(String t) => GAtom(t);
    for (final p in [alice, bob]) {
      await p.view.undertake();
      await p.until('undertaken', () => p.screen.undertaken);
      await p.view.place(open: true);
    }
    await alice.until('Bob near', () => alice.screen.near.contains(bob.key));
    await press(alice, 'Acquaint', [], [a(bob.key)]);
    await alice.until('contact', () => alice.has('Contacts', bob.key));
    for (final (ward, guardian) in [
      (carol, alice),
      (dave, bob),
      (school, bob)
    ]) {
      await ward.until(
          'the guardian', () => ward.screen.near.contains(guardian.key));
      await ward.view.choose(guardian.key);
      await guardian.until('the key of the ward',
          () => guardian.screen.newPhones.contains(ward.key));
    }
    await press(alice, 'Create child', [], [a(carol.key)]);
    await press(bob, 'Create child', [], [a(dave.key)]);
    await alice.until('Carol', () => alice.has('Children', carol.key));
    await bob.until('Dave', () => bob.has('Children', dave.key));
    for (final (p, n) in [(alice, 'Alice'), (bob, 'Bob')]) {
      await press(p, 'Write', [], [a(n), a(n)]);
    }
    await press(alice, 'Write child', [carol.key], [a('Carol'), a('Caro')]);
    await press(bob, 'Write child', [dave.key], [a('Dave'), a('Dave')]);
    await press(alice, 'Befriend', [bob.key]);
    await alice.until('friend', () => alice.has('Friends', bob.key));
    await press(alice, 'Child acquaint', [carol.key, bob.key]);
    await bob.until('Carol', () => bob.has('Contacts', carol.key));
    await press(bob, 'Child acquaint', [dave.key, alice.key]);
    await press(alice, 'Children acquaint', [carol.key, dave.key], const [],
        {'Will': dave.key, 'Bob': bob.key});
    await carol.until('Dave', () => carol.has('Contacts', dave.key));
    await press(alice, 'Children befriend', [carol.key, dave.key], const [],
        {'Will': dave.key, 'Bob': bob.key});
    await carol.until('friend', () => carol.has('Friends', dave.key));

    await press(
        dave, 'Child message', [carol.key], [a('Do you come to the park?')]);
    await press(carol, 'Child message', [dave.key], [a('Yes, at four.')]);
    await press(alice, 'Message', [carol.key], [a('Dinner is at six.')]);
    await press(carol, 'Child message', [alice.key], [a('I am at school.')]);
    await press(carol, 'Child create', [], [a('Kids chat')]);
    await carol.until('group', () => carol.has('Groups', 'Kids chat'));
    await press(carol, 'Allow', [], [a('foxes.example')]);
    // Not the hours of now: a class post waits for the end of quiet hours.
    final hour = DateTime.now().hour, night = hour >= 19 || hour < 7;
    await press(carol, 'Set', [],
        [night ? hoursTerm(8 * 60, 18 * 60) : hoursTerm(20 * 60, 7 * 60)]);
    await press(carol, 'Set alarm', [], [a('07:00')]);

    await press(bob, 'Found', [], [
      a(school.key),
      officerBylaws('to teach'),
      a('Teacher'),
    ]);
    Future<void> motion(String title, String name, List<GTerm> values) async {
      await bob.until('the motion $name',
          () => bob.screen.motions.any((m) => m.name == name));
      final t = motionTerm(
          bob.screen.motions.firstWhere((m) => m.name == name), values);
      await press(bob, 'Propose', [school.key], [t]);
      await school.until(
          'the proposal',
          () => school.screen.standing
              .any((s) => formatTerm(s) == formatTerm(t)));
      if (title.isNotEmpty) {
        await press(bob, title, [school.key], [bob.view.standing.first]);
      }
    }

    await motion('Write organisation', 'to_have_names',
        [a('Our School'), a('Our School')]);
    await press(bob, 'Organisation acquaint', [school.key, alice.key]);
    await motion('', 'to_admit', [a(carol.key)]);
    await press(alice, 'Enrol', [carol.key, bob.key, school.key]);
    await carol.until(
        'the school', () => carol.has('Takes part in', school.key));
    // What each may do next, for the rest of the day.
    for (final p in all) {
      print('${p.name}: ${{for (final b in p.screen.buttons) b.title}}');
      print('${p.name}: ${[
        for (final l in p.screen.lists)
          if (l.rows.isNotEmpty) '${l.name} ${l.rows.length}'
      ]}');
    }
    void save() {
      Directory(out!).createSync(recursive: true);
      for (final p in all) {
        File('$out/${p.name}.txt').writeAsStringSync([
          p.key,
          for (final t in [last[p.name], kinds[p.name]].nonNulls) formatTerm(t),
          ''
        ].join('\n'));
      }
    }

    save();
    await press(bob, 'Open', [school.key], [a('Class 3B')]);
    await bob.until('class', () => bob.has('Classes', 'Class 3B'));
    await press(bob, 'Admit child', [carol.key, 'Class 3B'], const [],
        {'Wendy': carol.key, 'Dave': alice.key});
    await carol.until('pupil', () => carol.has('Pupil of', 'Class 3B'));
    await press(bob, 'Assign', ['Class 3B'],
        [a('Write five lines about your street.')]);
    await bob.until('assignment', () => bob.has('Assignments', 'Class 3B'));
    save();
    await carol.until('the button Hand in',
        () => carol.screen.buttons.any((b) => b.title == 'Hand in'));
    save();
    print('carol Hand in shows ${[
      for (final b in carol.screen.buttons)
        if (b.title == 'Hand in')
          '${[for (final v in b.shown) '${v.name}=${textOf(v.value)}']} '
              'asks ${b.fields.length}'
    ]}');
    await press(carol, 'Child class post', ['Class 3B'], [a('Only five?')]);
    await press(
        carol, 'Hand in', ['Class 3B'], [a('My street has nine houses.')]);
    await bob.until('work', () => bob.has('Work', carol.key));
    await press(carol, 'Start', [dave.key], [a('Chess 1'), GInt(3)]);
    await carol.until('game', () => carol.has('Games', 'Chess 1'));
    save();
    for (final p in all) {
      expect(p.errors, isEmpty);
      p.host.dispose();
    }
  }, skip: out == null ? 'PAGES_OUT names no directory' : false);
}

AirKeyPair _keys() {
  final k = generateKeyPair();
  return (pub: k.pub, priv: k.priv);
}
