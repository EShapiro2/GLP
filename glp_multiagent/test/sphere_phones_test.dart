/// The Childhood Sphere App on two phones in the [Air]: the program that
/// programs/vglp/cva/platform/sphere.sh prints of the sphere's contracts, run
/// by the app's own host (lib/sphere_host.dart), its two persons pressing the
/// buttons that the screens offer.  Each undertakes the contract; they open
/// their places and meet; they acquaint and befriend; one sends the other a
/// message, and one with a picture; and an app that is closed and opened again has the same screen and
/// goes on.  A person founds a school, and enrols a child.
@Timeout(Duration(minutes: 5))
library;

import 'dart:async';
import 'dart:io';
import 'dart:math';
import 'dart:typed_data';

import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/glp_sources.dart';
import 'package:glp_multiagent/message_picture.dart'
    show messageWith, pictureMost;
import 'package:glp_multiagent/chess_board.dart';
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
import 'helpers/sphere_phone.dart';

/// A message with a picture of the most bytes that a phone sends.
final String picture = messageWith(
    Uint8List.fromList([
      0xff, 0xd8, //
      for (var i = 2, r = Random(1); i < pictureMost; i++) r.nextInt(256)
    ]),
    'Again.');

void main() {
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
    await bob.until('the message',
        () => messagesOf(bob.screen, GAtom(alice.key)).isNotEmpty);
    expect(messagesOf(bob.screen, GAtom(alice.key)).single.text, 'Hi Bob!');

    // A game: a move that the rules do not have is refused with a word, and a
    // legal one shows the same position to both.
    await alice.press('Start',
        with_: bob.key, values: [const GAtom('First game'), const GInt(5)]);
    await bob.yes();
    String? board(SpherePhone p, String title) => [
          for (final b in p.screen.buttons)
            if (b.title == title)
              for (final v in b.shown)
                if (ChessPosition.of(textOf(v.value)) != null) textOf(v.value)
        ].firstOrNull;
    await alice.until('her move', () => board(alice, 'Move') != null);
    await bob.until('the game', () => board(bob, 'Resign') != null);
    final first = board(alice, 'Move')!;
    await alice.press('Move',
        with_: first, values: [const ChessMove(12, 36).on(first)]);
    await alice.until('the word', () => alice.view.notice != null);
    expect(board(alice, 'Move'), first);
    await alice.press('Move',
        with_: first, values: [const ChessMove(12, 28).on(first)]);
    await bob.until('his move', () => board(bob, 'Move') != null);
    expect(board(bob, 'Move'), isNot(first));
    expect(ChessPosition.of(board(bob, 'Move')!)!.cells[28], 11);
    await alice.until('the same', () => board(alice, 'Resign') != first);
    expect(board(alice, 'Resign'), board(bob, 'Move'));

    // Alice's app is closed, and opened again.
    expect(await alice.host.save(), isTrue);
    final before = [for (final b in alice.screen.buttons) SphereView.keyOf(b)];
    (alice.net as AirNetwork).leave();
    alice.host.dispose();
    alice = phone('alice', of(aliceKeys));
    await alice.host.start();
    expect(alice.host.agent.firstStart, isFalse);
    await alice.until('the screen again', () => alice.view.screen != null);
    expect([for (final b in alice.screen.buttons) SphereView.keyOf(b)], before);
    expect(alice.view.placeOpen, isTrue);
    await alice.press('Message', with_: bob.key, values: [GAtom(picture)]);
    await bob.until('the second message',
        () => messagesOf(bob.screen, GAtom(alice.key)).length == 2);
    expect(messagesOf(bob.screen, GAtom(alice.key)).last.text, picture);

    // A group of the two, and a post of each, which both read.
    const chat = GAtom('Chat');
    await alice.press('Create name', values: [chat]);
    await alice.press('Join', with_: bob.key);
    await bob.yes();
    await alice.until('Bob in', () => alice.button('Remove', bob.key) != null);
    // Where the sphere has Roll Call, a post names those on the roll that its
    // author has, so each waits until both are there.
    for (final p in [alice, bob]) {
      await p.until(
          'the roll',
          () => p.screen.lists
              .where((l) => l.name == 'Roll')
              .every((l) => l.rows.length == 2));
    }
    await alice.press('Post own', with_: 'Chat', values: [const GAtom('Mine')]);
    await bob.press('Post', with_: 'Chat', values: [const GAtom('Yours')]);
    for (final p in [alice, bob]) {
      await p.until('both posts', () => messagesOf(p.screen, chat).length == 2);
      expect([for (final m in messagesOf(p.screen, chat)) m.text],
          unorderedEquals(['Mine', 'Yours']));
    }

    expect([...alice.errors, ...bob.errors], isEmpty);
    alice.host.dispose();
    bob.host.dispose();
  });

  test('a person enters a child, whose phone made its key', () async {
    AirKeyPair of(dynamic k) => (pub: k.pub, priv: k.priv);
    final alice = phone('alice2', of(generateKeyPair()));
    final carolKeys = generateKeyPair();
    var carol = phone('carol', of(carolKeys), isOperated);
    await Future.wait([
      for (final p in [alice, carol]) p.host.start()
    ]);
    await alice.until('the screen', () => alice.view.screen != null);
    await alice.view.undertake();
    await alice.until('undertaken', () => alice.screen.undertaken);
    await carol.until('the screen', () => carol.view.screen != null);
    expect(carol.view.isNew, isTrue);
    expect(carol.view.placeOpen, isTrue);

    await alice.view.place(open: true);
    await carol.until(
        'Alice near', () => carol.screen.near.contains(alice.key));
    await carol.view.choose(alice.key);
    await alice.until(
        'the new phone', () => alice.screen.newPhones.contains(carol.key));
    expect(carol.view.chosen, alice.key);

    expect(alice.button('Create child')!.fields.single.from, 'new_phone');
    await alice.press('Create child', values: [GAtom(carol.key)]);
    await alice.until('the child', () => alice.has('Children', carol.key));
    await carol.until('the agent', () => carol.view.child);
    expect(carol.view.isNew, isFalse);

    await carol.press('Child message',
        with_: alice.key, values: [const GAtom('I am here.')]);
    await alice.until('the message',
        () => messagesOf(alice.screen, GAtom(carol.key)).isNotEmpty);

    // The child's app is closed, and opened again.
    expect(await carol.host.save(), isTrue);
    (carol.net as AirNetwork).leave();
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

  // Create of a child and Create of a group are two acts of one title.
  test('a person creates a child, a child in care and a group', () async {
    final alice = phone('alice3', _keys());
    final carol = phone('carol3', _keys(), isOperated),
        dana = phone('dana3', _keys(), isOperated);
    final all = [alice, carol, dana];
    for (final p in all) {
      await p.host.start();
      await p.until('the screen', () => p.view.screen != null);
    }
    await alice.view.undertake();
    await alice.until('undertaken', () => alice.screen.undertaken);
    await alice.view.place(open: true);
    for (final (ward, act) in [
      (carol, 'Create child'),
      (dana, 'Create in care')
    ]) {
      await ward.until(
          'Alice near', () => ward.screen.near.contains(alice.key));
      await ward.view.choose(alice.key);
      await alice.until('the key of the ward',
          () => alice.screen.newPhones.contains(ward.key));
      await alice.press(act, values: [GAtom(ward.key)]);
      await alice.until('the child', () => alice.has('Children', ward.key));
      await ward.until('the agent', () => ward.view.child);
      expect(ward.has('Guardians', alice.key), isTrue);
    }
    await alice.until('the care', () => alice.has('In care', dana.key));
    expect(alice.has('In care', carol.key), isFalse);
    expect(alice.has('Groups', 'Chat'), isFalse);

    await alice.press('Create name', values: [const GAtom('Chat')]);
    await alice.until('the group', () => alice.has('Groups', 'Chat'));
    expect(alice.screen.lists.firstWhere((l) => l.name == 'Children').rows,
        hasLength(2));
    for (final p in all) {
      expect(p.errors, isEmpty);
      p.host.dispose();
    }
  });

  // The steps are those of a guardian, a pupil and an officer of a school; the
  // terms are those of the forms (sphere_form_test.dart).
  test(
      'a person founds a school, names it, and enrols a child, and the child '
      'sets quiet hours', () async {
    final alice = phone('alice2', _keys()), bob = phone('bob2', _keys());
    final wendy = phone('wendy2', _keys(), isOperated),
        school = phone('school', _keys(), isOperated);
    final all = [alice, bob, wendy, school];
    for (final p in all) {
      await p.host.start();
      await p.until('the screen', () => p.view.screen != null);
      // Each person says yes to each question.
      final asked = <String>{};
      p.view.addListener(() {
        for (final q in p.screen.questions) {
          if (asked.add(formatTerm(q.asked))) {
            Timer.run(() => p.view.answer(q, true));
          }
        }
      });
    }
    for (final p in [alice, bob]) {
      await p.view.undertake();
      await p.until('undertaken', () => p.screen.undertaken);
      await p.view.place(open: true);
    }
    await alice.until('Bob near', () => alice.screen.near.contains(bob.key));
    await alice.press('Acquaint', values: [GAtom(bob.key)]);
    await alice.until('contact', () => alice.has('Contacts', bob.key));
    for (final (ward, guardian) in [(wendy, alice), (school, bob)]) {
      await ward.until(
          'the guardian', () => ward.screen.near.contains(guardian.key));
      await ward.view.choose(guardian.key);
      await guardian.until('the key of the ward',
          () => guardian.screen.newPhones.contains(ward.key));
    }
    await alice.press('Create child', values: [GAtom(wendy.key)]);
    await alice.until('the child', () => alice.has('Children', wendy.key));

    expect(bob.button('Found')!.fields.first.from, 'new_phone');
    await bob.press('Found', values: [
      GAtom(school.key),
      officerBylaws('to teach'),
      const GAtom('head'),
    ]);
    // The button that shows each of [those].
    Future<void> among(
        SpherePhone p, String title, List<SpherePhone> those) async {
      SphereButton? b() => p.screen.buttons
          .where((b) =>
              b.title == title &&
              those.every((q) => b.shown.any((v) => textOf(v.value) == q.key)))
          .firstOrNull;
      await p.until('the button $title', () => b() != null);
      await p.view.press(b()!, const []);
    }

    // An officer proposes an act, and then takes it: the form offers the same
    // motion again.
    Future<void> motion(String title, String name, List<GTerm> values) async {
      await bob.until('the motion $name',
          () => bob.screen.motions.any((m) => m.name == name));
      final t = motionTerm(
          bob.screen.motions.firstWhere((m) => m.name == name), values);
      await bob.press('Propose', with_: school.key, values: [t]);
      expect(formatTerm(bob.view.standing.first), formatTerm(t));
      await school.until(
          'the proposal',
          () => school.screen.standing
              .any((s) => formatTerm(s) == formatTerm(t)));
      if (title.isNotEmpty) {
        await bob
            .press(title, with_: school.key, values: [bob.view.standing.first]);
      }
    }

    await motion('Write organisation', 'to_have_names',
        const [GAtom('The School'), GAtom('Our School')]);
    Future<void> named(SpherePhone p) => p.until('the name of the school',
        () => p.view.show(GAtom(school.key)).contains('School'));
    await named(bob);
    await among(bob, 'Organisation acquaint', [school, alice]);
    await named(alice);

    await among(alice, 'Child acquaint', [wendy, bob]);
    await bob.until('Wendy', () => bob.has('Contacts', wendy.key));
    await motion('', 'to_admit', [GAtom(wendy.key)]);
    await among(alice, 'Enrol', [wendy, bob, school]);
    await wendy.until(
        'the school', () => wendy.has('Takes part in', school.key));
    await named(wendy);

    final hours = hoursTerm(20 * 60, 7 * 60);
    await wendy.press('Set', values: [hours]);
    await wendy.until(
        'the quiet hours',
        () => wendy.screen.lists.any((l) =>
            l.name == 'Quiet hours' &&
            l.rows.any((r) => r.any((w) =>
                w.value != null &&
                wendy.view.show(w.value!) == '20:00 – 07:00'))));
    for (final p in all) {
      expect(p.errors, isEmpty);
      expect(p.view.notice, isNull);
      p.host.dispose();
    }
  });
}

AirKeyPair _keys() {
  final k = generateKeyPair();
  return (pub: k.pub, priv: k.priv);
}
