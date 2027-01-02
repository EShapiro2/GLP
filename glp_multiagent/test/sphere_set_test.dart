/// Prints what the persons of two days see in the Childhood Sphere App, for the
/// set of its screens in the paper on CSSN
/// (test/sphere_set_pictures_test.dart draws them):
///
///   SET_OUT=<directory> flutter test test/sphere_set_test.dart
///
/// `--plain-name 'a family'` or `'a class'` runs one of the two days.  Each takes
/// minutes, so they run only where SET_OUT is given.
@Timeout(Duration(minutes: 25))
library;

import 'dart:async';
import 'dart:convert';
import 'dart:io';
import 'dart:typed_data';

import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/glp_sources.dart';
import 'package:glp_multiagent/isolate_protocol.dart' show screenTermOf;
import 'package:glp_multiagent/sphere_host.dart';
import 'package:glp_multiagent/ui_runtime/term.dart';
import 'package:glp_runtime/multiagent/agent_state_store.dart';
import 'package:glp_runtime/multiagent/glp_network.dart' show PubKey;
import 'package:glp_runtime/multiagent/simulation_network.dart'
    show generateKeyPair;
import 'package:glp_runtime/multiagent/stored_program.dart';

import 'helpers/air.dart';
import 'helpers/sphere_phone.dart';

final String? _out = Platform.environment['SET_OUT'];

/// The phones of one day, and what each was told.
class _Day {
  final Directory dir = Directory.systemTemp.createTempSync('sphere');
  // A message waits until the two phones have a session, as in GNA's layer.
  final Air air = Air(sessionsByRecognition: true);
  late final Directory sphere;
  late final GlpPaths glp;
  late final StoredProgram compiled;
  final List<SpherePhone> all = [];
  final Map<String, Map<String, GTerm>> _last = {};
  final Set<String> _asked = {};
  bool _answers = true;

  Future<void> build() async {
    final built = await buildSphere(dir);
    sphere = built.sphere;
    glp = built.glp;
    compiled = built.compiled;
  }

  Future<SpherePhone> phone(String name, [String kind = isPerson]) async {
    final net = AirNetwork(_keys(name), air);
    final p = SpherePhone(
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
    all.add(p);
    final told = p.host.onUserOutput;
    p.host.onUserOutput = (t) {
      final s = screenTermOf(t);
      if (s is GStruct) (_last[name] ??= {})[s.functor] = s;
      told?.call(t);
    };
    await p.host.start();
    await p.until('the screen', () => p.view.screen != null);
    p.view.addListener(() {
      if (_answers) _yes(p);
    });
    return p;
  }

  void _yes(SpherePhone p) {
    for (final q in p.screen.questions) {
      if (_asked.add('${p.name} ${formatTerm(q.asked)}')) {
        Timer.run(() => p.view.answer(q, true));
      }
    }
  }

  /// Keeps what each phone was told last, under the name [moment].
  void save(String moment) {
    for (final p in all) {
      File('$_out/$moment-${p.name}.txt').writeAsStringSync([
        p.key,
        for (final t in _last[p.name]!.values) formatTerm(t),
        '',
      ].join('\n'));
    }
    print('saved $moment');
  }

  Future<void> press(SpherePhone p, String title, List<SpherePhone> those,
      {List<Object> values = const [],
      List<String> things = const [],
      Map<String, SpherePhone> places = const {}}) async {
    final names = [for (final q in those) q.key, ...things];
    SphereButton? b() => p.screen.buttons
        .where((b) =>
            isCalled(b, title) &&
            names.every((q) => b.shown.any((v) => textOf(v.value) == q)) &&
            b.shown.every((v) =>
                (places[v.name]?.key ?? textOf(v.value)) == textOf(v.value)))
        .firstOrNull;
    await p.until(
        'the button $title of ${[for (final q in those) q.name, ...things]}',
        () => b() != null);
    await p.view
        .press(b()!, [for (final v in values) v is GTerm ? v : GAtom('$v')]);
    print('${p.name} $title');
  }

  /// Does [act], keeps the moment when each of [those] has a question, and says
  /// yes on each phone.
  Future<void> asks(String moment, List<SpherePhone> those,
      Future<void> Function() act) async {
    _answers = false;
    await act();
    for (final p in those) {
      await p.until('a question', () => p.screen.questions.isNotEmpty);
    }
    save(moment);
    _answers = true;
    all.forEach(_yes);
  }

  Future<void> begin(SpherePhone p, String name) async {
    await p.view.undertake();
    await p.until('undertaken', () => p.screen.undertaken);
    // Not the act of the contract: after it Befriend stays half done (GUI T5
    // to vGLP T43, 2026-12-31 15:02 UTC).
    await p.view.send(const GAtom('open_place'));
    await press(p, 'Write', [], values: [name, name]);
    await p.until('the name', () => p.has('Public name', name));
  }

  Future<void> chosen(SpherePhone ward, SpherePhone guardian) async {
    await ward.until(
        'the guardian', () => ward.screen.near.contains(guardian.key));
    await ward.view.choose(guardian.key);
    await guardian.until('the key of the ward',
        () => guardian.screen.newPhones.contains(ward.key));
  }

  Future<void> child(SpherePhone ward, SpherePhone guardian, String name,
      {String? moment}) async {
    await chosen(ward, guardian);
    await press(guardian, 'Create child', [], values: [ward.key]);
    await guardian.until('the child', () => guardian.has('Children', ward.key));
    Future<void> write() =>
        press(guardian, 'Write child', [ward], values: [name, name]);
    await (moment == null ? write() : asks(moment, [ward], write));
    await ward.until('the name', () => ward.has('Public name', name));
  }

  Future<void> know(SpherePhone a, SpherePhone b) async {
    await a.until('${b.name} near', () => a.screen.near.contains(b.key));
    await press(a, 'Acquaint', [], values: [b.key]);
    await a.until('contact', () => a.has('Contacts', b.key));
    await b.until('contact', () => b.has('Contacts', a.key));
  }

  Future<void> childKnows(
      SpherePhone guardian, SpherePhone ward, SpherePhone who) async {
    await press(guardian, 'Child acquaint', [ward, who]);
    await who.until(ward.name, () => who.has('Contacts', ward.key));
  }

  void end() {
    for (final p in all) {
      expect(p.errors, isEmpty);
      p.host.dispose();
    }
    sphere.deleteSync(recursive: true);
    dir.deleteSync(recursive: true);
  }
}

void main() {
  final skip = _out == null ? 'SET_OUT names no directory' : false;
  setUpAll(() {
    SpherePhone.patience = const Duration(seconds: 90);
    if (_out != null) Directory(_out!).createSync(recursive: true);
  });

  test('a family', () async {
    final d = _Day();
    await d.build();
    final alice = await d.phone('alice');
    await Future<void>.delayed(const Duration(seconds: 2));
    d.save('a01-start');
    final bob = await d.phone('bob'), frank = await d.phone('frank');
    await d.begin(alice, 'Alice');
    await d.begin(bob, 'Bob');
    await d.begin(frank, 'Frank');
    for (final p in [bob, frank]) {
      await alice.until('near', () => alice.screen.near.contains(p.key));
    }
    d.save('a02-near');
    await d.know(alice, bob);
    await d.asks(
        'a03-befriend', [alice], () => d.press(bob, 'Befriend', [alice]));
    await alice.until('friend', () => alice.has('Friends', bob.key));

    final carol = await d.phone('carol', isOperated);
    for (final p in [alice, bob]) {
      await carol.until('near', () => carol.screen.near.contains(p.key));
    }
    d.save('a04-new-child');
    await d.chosen(carol, alice);
    d.save('a05-new-phone');
    await d.child(carol, alice, 'Carol', moment: 'a06-names');
    final dave = await d.phone('dave', isOperated),
        eve = await d.phone('eve', isOperated);
    await d.child(dave, bob, 'Dave');
    await d.child(eve, bob, 'Eve');

    await d.childKnows(alice, carol, bob);
    for (final c in [eve, dave]) {
      await d.childKnows(bob, c, alice);
      await d.press(alice, 'Children acquaint', [carol, c],
          places: {'Will': c, 'Bob': bob});
      await carol.until(c.name, () => carol.has('Contacts', c.key));
      await alice.until(
          'the child',
          () => alice.screen.buttons.any((b) =>
              b.title == 'Children befriend' &&
              b.shown.any((v) => textOf(v.value) == c.key)));
    }
    d.save('a07-befriend-form');
    await d.know(alice, frank);
    await d.childKnows(alice, carol, frank);
    // A guardian befriends a child with a friend of the guardian alone.
    await d.press(alice, 'Befriend', [frank]);
    await alice.until('friend', () => alice.has('Friends', frank.key));
    await alice.until(
        'the button Child befriend',
        () => alice.screen.buttons.any((b) =>
            b.title == 'Child befriend' &&
            b.shown.any((v) => textOf(v.value) == frank.key)));
    d.save('a08-before');
    // Frank has not answered yet when Bob asks.
    await d.asks('a08-home', [alice, frank], () async {
      await d.press(alice, 'Child befriend', [carol, frank]);
      await frank.until('a question', () => frank.screen.questions.isNotEmpty);
      await d.press(bob, 'Children befriend', [eve, carol],
          places: {'Will': carol, 'Bob': alice});
    });
    await carol.until('Frank', () => carol.has('Friends', frank.key));
    await carol.until('Eve', () => carol.has('Friends', eve.key));
    await eve.until('Carol', () => eve.has('Friends', carol.key));
    await carol.until(
        'the name of Eve', () => carol.view.names[eve.key] == 'Eve');
    await d.asks(
        'a09-child-home',
        [carol],
        () => d.press(alice, 'Children befriend', [carol, dave],
            places: {'Will': dave, 'Bob': bob}));
    await carol.until('Dave', () => carol.has('Friends', dave.key));
    await carol.until(
        'the name of Dave', () => carol.view.names[dave.key] == 'Dave');

    await d.press(carol, 'Child message', [eve],
        values: ['Are you coming to the park?']);
    await eve.until(
        'the message',
        () => eve.screen.lists
            .any((l) => l.name == 'Messages' && l.rows.isNotEmpty));
    for (final m in ['Yes, at four.', 'I will bring the ball.']) {
      await d.press(eve, 'Child message', [carol], values: [m]);
    }
    await d.press(alice, 'Message', [carol], values: ['Dinner is at six.']);
    await d
        .press(carol, 'Child message', [alice], values: ['I am in the park.']);
    for (final g in ['Kids chat', 'Study']) {
      await d.press(carol, 'Child create', [], values: [g]);
      await carol.until('group', () => carol.has('Groups', g));
    }
    for (final g in ['foxes.example', 'games.example', 'library.example']) {
      await d.press(carol, 'Allow', [], values: [g]);
      await carol.until('site', () => carol.has('Sites', g));
    }
    await d.press(carol, 'Set', [], values: [hoursTerm(20 * 60, 7 * 60)]);
    await d.press(carol, 'Set alarm', [], values: ['07:00']);
    await carol.until(
        'alarm',
        () => carol.screen.lists
            .any((l) => l.name == 'Alarms' && l.rows.isNotEmpty));
    await Future<void>.delayed(const Duration(seconds: 5));
    d.save('a10-day');
    // A report is to a person, so no child is offered, and each person is.
    expect({
      for (final b in carol.screen.buttons)
        if (b.title == 'Report') b.shown.single.value.toString()
    }, {
      for (final p in [alice, bob, frank]) GAtom(p.key).toString()
    });
    // No act offers a child where it asks for a person, or the other way.
    bool offers(String title, String variable, SpherePhone who) =>
        alice.screen.buttons.any((b) =>
            b.title == title &&
            b.shown
                .any((v) => v.name == variable && textOf(v.value) == who.key));
    for (final c in [carol, dave, eve]) {
      expect(offers('Befriend', 'Bob', c), isFalse);
      expect(offers('Child befriend', 'Bob', c), isFalse);
    }
    for (final p in [bob, frank]) {
      expect(offers('Children befriend', 'Will', p), isFalse);
    }
    await d.press(alice, 'Site disallow', [carol],
        values: ['games.example', 'It asks for your address and your photo.']);
    await carol.until(
        'the reason', () => carol.has('Reasons for sites', 'games.example'));
    await Future<void>.delayed(const Duration(seconds: 5));
    d.save('a11-reason');
    await d.press(carol, 'Report', [frank], values: ['Will is unkind to me.']);
    await frank.until(
        'the report',
        () => frank.screen.lists.any((l) => l.rows.any((r) => r.any((w) =>
            w.value != null &&
            textOf(w.value!).contains('Will is unkind to me.')))));
    d.end();
  }, skip: skip);

  test('a class', () async {
    final d = _Day();
    await d.build();
    final frank = await d.phone('frank'),
        alice = await d.phone('alice'),
        bob = await d.phone('bob');
    await d.begin(frank, 'Frank');
    await d.begin(alice, 'Alice');
    await d.begin(bob, 'Bob');
    await d.know(frank, alice);
    await d.know(frank, bob);
    final school = await d.phone('school', isOperated);
    await d.chosen(school, frank);
    await d.press(frank, 'Found', [],
        values: [school.key, officerBylaws('to teach'), 'Teacher']);
    final carol = await d.phone('carol', isOperated),
        dave = await d.phone('dave', isOperated);
    await d.child(carol, alice, 'Carol');
    await d.child(dave, bob, 'Dave');

    Future<void> motion(String title, String name, List<GTerm> values) async {
      await frank.until('the motion $name',
          () => frank.screen.motions.any((m) => m.name == name));
      final t = motionTerm(
          frank.screen.motions.firstWhere((m) => m.name == name), values);
      await d.press(frank, 'Propose', [school], values: [t]);
      await school.until(
          'the proposal',
          () => school.screen.standing
              .any((s) => formatTerm(s) == formatTerm(t)));
      if (title.isNotEmpty) {
        await d
            .press(frank, title, [school], values: [frank.view.standing.first]);
      }
    }

    await motion('Write organisation', 'to_have_names',
        const [GAtom('Our School'), GAtom('Our School')]);
    for (final c in ['Class 3B', 'Chess club']) {
      await d.press(frank, 'Open', [school], values: [c]);
      await frank.until('class', () => frank.has('Classes', c));
    }
    await d.asks('b01-teacher-home', [frank],
        () => d.press(alice, 'Child acquaint', [carol, frank]));
    await frank.until('Carol', () => frank.has('Contacts', carol.key));
    await d.childKnows(bob, dave, frank);
    for (final p in [alice, bob]) {
      await d.press(frank, 'Organisation acquaint', [school, p]);
    }
    for (final (ward, guardian) in [(carol, alice), (dave, bob)]) {
      await motion('', 'to_admit', [GAtom(ward.key)]);
      await d.press(guardian, 'Enrol', [ward, frank, school]);
      await ward.until(
          'the school', () => ward.has('Takes part in', school.key));
    }
    Future<void> admit(SpherePhone ward, SpherePhone guardian) async {
      await d.press(frank, 'Admit child', [ward],
          things: ['Class 3B'], places: {'Wendy': ward, 'Dave': guardian});
      await ward.until('pupil', () => ward.has('Pupil of', 'Class 3B'));
    }

    await admit(carol, alice);
    await admit(dave, bob);
    await d.press(frank, 'Set timetable', [],
        things: ['Class 3B'], values: ['Mon, Wed, Fri 9:00 - 12:00']);
    await d.press(frank, 'Assign', [],
        things: ['Class 3B'], values: ['Write five lines about your street.']);
    await frank.until('the task', () => frank.has('Assignments', 'Class 3B'));
    await dave.until('the button Hand in',
        () => dave.screen.buttons.any((b) => b.title == 'Hand in'));
    await carol.until('the button Hand in',
        () => carol.screen.buttons.any((b) => b.title == 'Hand in'));
    bool posted(SpherePhone p, String text) => p.screen.lists.any((l) =>
        l.name == 'Posts' &&
        l.rows.any(
            (r) => r.any((w) => w.value != null && textOf(w.value!) == text)));
    await d.press(frank, 'Post own', [],
        things: ['Class 3B'], values: ['Six is also good.']);
    for (final p in [carol, dave]) {
      await p.until('the post', () => posted(p, 'Six is also good.'));
    }
    await d.press(dave, 'Child class post', [],
        things: ['Class 3B'], values: ['I have seven!']);
    for (final p in [carol, frank]) {
      await p.until('the post', () => posted(p, 'I have seven!'));
    }
    d.save('b03-class');
    await d.press(carol, 'Hand in', [], things: [
      'Class 3B'
    ], values: [
      'My street has nine houses and one tree. A cat sleeps on our wall. '
          'The baker is at the corner. On Friday we smell the bread. I like my '
          'street.'
    ]);
    await frank.until('work', () => frank.has('Work', carol.key));
    await Future<void>.delayed(const Duration(seconds: 3));
    d.save('b04-work');
    d.end();
  }, skip: skip);

  // Carol, a child of Alice, and Dave, a child of Bob, become friends by their
  // own freedom, and Carol's phone introduces Dave to Alice.
  test('a friend by her own freedom', () async {
    final d = _Day();
    await d.build();
    final alice = await d.phone('alice'), bob = await d.phone('bob');
    await d.begin(alice, 'Alice');
    await d.begin(bob, 'Bob');
    await d.know(alice, bob);
    await d.press(bob, 'Befriend', [alice]);
    await alice.until('friend', () => alice.has('Friends', bob.key));
    final carol = await d.phone('carol', isOperated),
        dave = await d.phone('dave', isOperated);
    await d.child(carol, alice, 'Carol');
    await d.child(dave, bob, 'Dave');
    await d.childKnows(alice, carol, bob);
    await d.press(alice, 'Child befriend', [carol, bob]);
    await bob.until('friend', () => bob.has('Friends', carol.key));
    await d.press(bob, 'Create name', [], values: ['Park']);
    await d.press(bob, 'Guardian join', [dave], things: ['Park']);
    await d.press(bob, 'Child join', [carol], things: ['Park']);
    for (final (ward, guardian) in [(carol, alice), (dave, bob)]) {
      for (final f in ['acquaintances', 'friendships']) {
        final free = '${f[0].toUpperCase()}${f.substring(1)}';
        await d.press(guardian, 'Agree to freedom', [ward], values: [free]);
        await d.press(guardian, 'Grant $f', [ward]);
      }
    }
    await d.press(bob, 'Free acquaint', [carol, dave]);
    await carol.until('Dave', () => carol.has('Contacts', dave.key));
    expect(alice.has('Contacts', dave.key), isFalse);
    await d.press(carol, 'Free befriend', [dave]);
    await carol.until('Dave', () => carol.has('Friends', dave.key));
    await alice.until('Dave', () => alice.has('Contacts', dave.key));
    await Future<void>.delayed(const Duration(seconds: 5));
    d.save('c01-introduced');
    expect(alice.view.mayBe(carol.key, 'person'), isFalse);
    // By the contract the act Introduce friend does not say what Dave is, so
    // Befriend still offers him to Alice (GUI T5 to CSSN T25, 2027-01-02).
    // The act asks for a person, so it is never taken.
    if (alice.view.mayBe(dave.key, 'person')) {
      await d.press(alice, 'Befriend', [dave]);
      await alice.until(
          'the act waits',
          () =>
              alice.screen.waiting.isNotEmpty ||
              alice.screen.refused.isNotEmpty ||
              alice.view.notice != null);
      await Future<void>.delayed(const Duration(seconds: 10));
      expect(dave.screen.questions, isEmpty);
      expect(alice.has('Friends', dave.key), isFalse);
      expect(dave.has('Friends', alice.key), isFalse);
      d.save('c02-befriend');
    }
    d.end();
  }, skip: skip);
}

/// The keys of the phone of [name], the same in the two days.  The avatar takes
/// its colour from the key; of these persons each has a colour of their own.
AirKeyPair _keys(String name) {
  final f = File('$_out/keys-$name');
  if (!f.existsSync()) {
    final at =
        const ['alice', 'bob', 'carol', 'dave', 'eve', 'frank'].indexOf(name);
    while (true) {
      final k = generateKeyPair();
      if (at >= 0 && k.pub.hex.codeUnits.fold(0, (a, b) => a + b) % 7 != at) {
        continue;
      }
      f.writeAsStringSync(jsonEncode([k.pub.hex, k.priv]));
      break;
    }
  }
  final [pub, priv] = jsonDecode(f.readAsStringSync()) as List;
  return (
    pub: PubKey.fromHex(pub as String),
    priv: Uint8List.fromList((priv as List).cast<int>())
  );
}
