/// The program of a sphere on a phone (programs/vglp/cva/platform/sphere.sh and
/// sphere.glp.txt), run by four agents over a network: the figure of the CSSN
/// paper, Section 4, with Alice, Bob, and the phones of their children Carol
/// and Dave.  Each agent has a runtime and a heap of its own, and the network
/// carries bytes between keys, so every message is coded as on a phone.  Two
/// phones discover each other while both have their places open, as GNA's
/// "Trust levels" has it.
///
/// The persons press the buttons that the screens offer.  A child's phone has
/// its place open from the start, and its holder chooses the guardian; the
/// place is then closed.  Alice's app is closed and opened again in the
/// middle, and goes on.
@Timeout(Duration(minutes: 10))
library;

import 'dart:async';
import 'dart:convert' show utf8;
import 'dart:io';
import 'dart:typed_data';

import 'package:glp_runtime/multiagent/agent_runtime.dart';
import 'package:glp_runtime/multiagent/agent_state_store.dart';
import 'package:glp_runtime/multiagent/glp_network.dart';
import 'package:glp_runtime/multiagent/identity.dart' show PersonIdentity;
import 'package:glp_runtime/multiagent/simulation_network.dart'
    show generateKeyPair;
import 'package:glp_runtime/runtime/terms.dart';
import 'package:test/test.dart';

typedef _KeyPair = ({PubKey pub, Uint8List priv});

/// The phones that are in reach of each other: the bytes that they send, and
/// who meets whom.  A message to a phone that is off waits for it.
class _Room {
  final Map<String, _Net> at = {};
  final Set<String> met = {};

  /// The sessions, each a phone and the phone that it reaches.  With [unseen]
  /// a phone that went off is reached until [notice], as by the layer, which
  /// finds it only when it has no answer.
  final Set<(String, String)> sessions = {};
  bool unseen = false;
  final List<(String, void Function())> waiting = [];
  int carried = 0, bytes = 0;

  /// The bytes that went to each phone, and a change of those on the way.
  final Map<String, List<Uint8List>> went = {};
  Uint8List Function(PubKey to, Uint8List)? changes;

  /// Whether a message to [to] had [name], in clear or in a signed term, which
  /// is a string of hexadecimal digits.
  bool told(_Phone to, String name) {
    final hex = [
      for (final b in utf8.encode(name)) b.toRadixString(16).padLeft(2, '0')
    ].join();
    return (went[to.key] ?? const [])
        .map(latin1Text)
        .any((t) => t.contains(name) || t.toLowerCase().contains(hex));
  }

  /// The phones that cannot find each other without the address of the other,
  /// which a server gives them: each pair both ways.
  final Set<(String, String)> far = {};
  void part(_Net a, _Net b) {
    far.addAll([(a.pub.hex, b.pub.hex), (b.pub.hex, a.pub.hex)]);
    a.addresses.remove(b.pub.hex);
    b.addresses.remove(a.pub.hex);
    reached();
  }

  bool _found(_Net a, _Net b) =>
      !far.contains((a.pub.hex, b.pub.hex)) ||
      a.addresses[b.pub.hex] == b.address && b.addresses[a.pub.hex] == a.address;

  static String latin1Text(List<int> b) => String.fromCharCodes(b);

  String carry(PubKey from, PubKey to, Uint8List payload) {
    final n = carried++;
    bytes += payload.length;
    var copy = Uint8List.fromList(payload);
    copy = changes?.call(to, copy) ?? copy;
    (went[to.hex] ??= []).add(copy);
    void deliver() {
      final net = at[to.hex];
      if (net?.onMessageReceived == null || !_found(at[from.hex]!, net!)) {
        waiting.add((to.hex, deliver));
      } else {
        net.onMessageReceived!(from, copy, 'm$n', 's$n', Underlay.lan);
      }
    }

    Timer.run(deliver);
    return 's$n';
  }

  /// Two phones that are on have a session if one declares the other a peer or
  /// they are near each other.
  void reached() {
    for (final a in at.values) {
      for (final b in at.values) {
        if (identical(a, b)) continue;
        final s = (a.pub.hex, b.pub.hex);
        final up = a.isOn &&
            b.isOn &&
            _found(a, b) &&
            (a.known.contains(b.pub.hex) ||
                b.known.contains(a.pub.hex) ||
                ProximityUnderlay.values.any((u) =>
                    met.contains('${u.name} ${a.pub.hex} ${b.pub.hex}')));
        if (up && sessions.add(s)) {
          Timer.run(() => a.onPeerConnected?.call(b.pub, Underlay.lan, null));
        } else if (!up && !(unseen && a.isOn) && sessions.remove(s)) {
          Timer.run(() => a.onPeerDisconnected?.call(b.pub, Underlay.lan));
        }
      }
    }
  }

  void notice() {
    unseen = false;
    reached();
  }

  void joined(_Net n) {
    reached();
    final due = [for (final w in waiting) if (w.$1 == n.pub.hex) w.$2];
    waiting.removeWhere((w) => w.$1 == n.pub.hex);
    due.forEach(Timer.run);
  }

  /// Two phones whose places are open meet; when one closes, they part.
  void changed() {
    final all = at.values.toList();
    for (final a in all) {
      for (final b in all) {
        if (identical(a, b)) continue;
        for (final u in ProximityUnderlay.values) {
          final p = '${u.name} ${a.pub.hex} ${b.pub.hex}';
          final near = a.open.contains(u) && b.open.contains(u);
          if (near && met.add(p)) {
            Timer.run(() => a.onPeerDiscovered?.call(b.pub, u));
          } else if (!near && met.remove(p)) {
            Timer.run(() => a.onPeerLost?.call(b.pub, u));
          }
        }
      }
    }
    reached();
  }
}

class _Net extends GlpNetwork {
  final _KeyPair keys;
  final _Room room;
  final Set<ProximityUnderlay> open = {};
  final Set<String> known = {};

  /// Where the phone is, as a server sees it, and where it was told that the
  /// others are.
  String address = '';
  final Map<String, String> addresses = {};

  /// The agents that a message went to with no peer declared and none near.
  final List<String> strangers = [];
  _Net(this.keys, this.room) {
    room.at[pub.hex] = this;
  }
  PubKey get pub => keys.pub;
  bool get isOn => onMessageReceived != null;

  @override
  PubKey getIdentity() => pub;
  @override
  Future<String> send(PubKey pk, Uint8List payload) {
    if (!known.contains(pk.hex) &&
        !ProximityUnderlay.values.any(
            (u) => room.met.contains('${u.name} ${pub.hex} ${pk.hex}'))) {
      strangers.add(pk.hex);
    }
    return Future.value(room.carry(pub, pk, payload));
  }

  @override
  void acknowledge(String messageId) {}
  @override
  void putKnownPeer(PubKey pk) {
    if (known.add(pk.hex)) room.reached();
  }

  @override
  void removeKnownPeer(PubKey pk) => known.remove(pk.hex);
  @override
  bool isPeerReachable(PubKey pk) =>
      room.sessions.contains((pub.hex, pk.hex));
  @override
  List<Underlay> peerUnderlays(PubKey pk) => const [Underlay.lan];
  @override
  Uint8List sign(Uint8List message) =>
      PersonIdentity(keys.pub, keys.priv).sign(message);
  @override
  bool verify(PubKey signer, Uint8List message, Uint8List signature) =>
      PersonIdentity.verify(signer, message, signature);
  @override
  List<DiscoveredPeer> getPeers() => const [];
  @override
  void setTrustLevel(ProximityUnderlay underlay, TrustLevel level) {
    level == TrustLevel.open ? open.add(underlay) : open.remove(underlay);
    room.changed();
  }

  @override
  String? getPublicAddress() => null;
  @override
  String? networkIdentity() => null;
  @override
  void putPeerAddress(PubKey pk, String address) {
    addresses[pk.hex] = address;
    room.reached();
    room.at.values.toList().forEach(room.joined);
  }

  @override
  String? observedPeerAddress(PubKey pk) =>
      isPeerReachable(pk) ? room.at[pk.hex]!.address : null;
  @override
  void punchUdp(String address) {}
  @override
  void putRendezvousServer(PubKey pk, String address) {}
  @override
  void removeRendezvousServer(PubKey pk) {}
  @override
  Future<PlaceCentre?> declarePlace(
          String place, PlaceCentre? centre, double radiusMetres) =>
      Future.value(centre);
  @override
  Future<void> removePlace(String place) => Future.value();
}

// --- Terms --------------------------------------------------------------------

Term _list(List<Term> ts) =>
    ts.reversed.fold(ConstTerm(nil), (t, h) => StructTerm('.', [h, t]));
Term _s(String s) => ConstTerm(s);
List<Term> _items(Term t) => [
      for (var l = t; l is StructTerm && l.functor == '.'; l = l.args[1])
        l.args[0]
    ];
List<Term> _args(Term t) => t is StructTerm ? t.args : const [];

/// A value as text; two terms that are equal have one text.
String _text(Term t) => switch (t) {
      ConstTerm(:final value) => '$value',
      StructTerm(functor: '.') => '[${_items(t).map(_text).join(', ')}]',
      StructTerm(:final functor, :final args) =>
        '$functor(${args.map(_text).join(', ')})',
      _ => '$t',
    };

/// A phone, and the person who holds it, who says yes to every question.
class _Phone {
  final String name, kind;
  final _Net net;
  final String program;
  final AgentStateStore store = MemoryAgentStateStore();

  /// The rendezvous servers that the app is configured with.
  final List<_Phone> servers = [];
  late AgentRuntime agent;
  final Map<String, Term> told = {};
  final List<String> errors = [], notices = [], seen = [];
  final Set<String> _answered = {};
  final List<(String, bool Function(), Completer<void>)> _waits = [];
  Future<void> _acts = Future.value();

  /// How long each act took, until the program was at rest.
  final List<int> times = [];

  _Phone(this.name, this.kind, this.net, this.program);
  String get key => net.pub.hex;

  Future<void> start() async {
    told.clear();
    agent = AgentRuntime(
      agentId: name,
      program: program,
      rootSelfGlpPath: File('../programs/self.glp').absolute.path,
      keyPair: net.keys,
      network: net,
      stateStore: store,
    );
    agent.onUserOutput = _tells;
    agent.onOutput = (l) {
      if (l.startsWith('[ERROR]') || l.contains('ABORT')) errors.add(l);
    };
    final c = Stopwatch()..start();
    await agent.initialize();
    print('$name: started in ${c.elapsedMilliseconds} ms');
    net.room.joined(net);
    if (agent.firstStart) {
      await act(StructTerm('sphere', [
        _s(key),
        _s(kind),
        ConstTerm(nil),
        _list([
          for (final d in servers)
            StructTerm('rendezvous', [_s(d.key), _s(d.net.address)])
        ])
      ]));
    }
  }

  /// The app is closed: its state is kept, and nothing is delivered to it.
  Future<void> close() async {
    await _acts;
    expect(await agent.save(), isTrue);
    net.onMessageReceived = null;
    net.room.reached();
    agent.dispose();
  }

  Future<void> act(Term t) => _acts = _acts.then((_) async {
        final c = Stopwatch()..start();
        await agent.injectUserInput(t);
        times.add(c.elapsedMilliseconds);
      });

  void _tells(Term t) {
    final f = t is StructTerm ? t.functor : _text(t);
    told[f] = t;
    if (f == 'names') seen.addAll(names);
    if (f == 'name_taken' || f == 'no_value') notices.add(_text(t));
    if (f == 'screens') {
      for (final q in _items(_screen(6))) {
        final asked = _args(q)[0];
        if (_answered.add(_text(asked))) {
          unawaited(act(StructTerm('answers', [asked, _s('yes')])));
        }
      }
    }
    _waits.removeWhere((w) {
      if (!w.$2()) return false;
      w.$3.complete();
      return true;
    });
  }

  Term _screen(int i) => switch (told['screens']) {
        final Term t => _args(_args(t)[0])[i],
        _ => ConstTerm(nil),
      };
  bool get undertaken => _text(_screen(0)) == 'yes';
  List<String> menu(int i) => _args(_screen(11)).isEmpty
      ? const []
      : _items(_args(_screen(11))[i]).map(_text).toList();
  List<Term> get buttons => _items(_screen(2));

  /// The rows of the list [n].
  List<String> list(String n) => [
        for (final l in _items(_screen(10)))
          if (_text(_args(l)[1]) == n) ..._items(_args(l)[2]).map(_text)
      ];

  Future<void> until(String what, bool Function() test) {
    if (test()) return Future.value();
    final c = Completer<void>();
    _waits.add((what, test, c));
    return c.future.timeout(const Duration(seconds: 20),
        onTimeout: () => throw StateError('$name waits for $what; $errors; '
            'told ${told.keys}; buttons ${buttons.map(_text).toList()}; '
            'menus ${_text(_screen(11))}; waiting ${_text(_screen(3))}; '
            'lists ${_text(_screen(10))}'));
  }

  /// The button with the title [n] that shows the agents [with_], in turn, and
  /// then the values [and].
  Term? button(String n, List<_Phone> with_, [List<String> and = const []]) =>
      buttons
      .where((b) =>
          // `Create child`: of two acts of one title, the one with that field.
          (_text(_args(b)[2]) == n ||
              _items(_args(b)[4])
                  .any((f) => '${_text(_args(b)[2])} ${_text(_args(f)[0])}' == n)) &&
          _items(_args(b)[3]).map((v) => _text(_args(v)[1])).join(' ') ==
              [for (final p in with_) p.key, ...and].join(' '))
      .firstOrNull;
  Future<void> press(String n,
      {List<_Phone> with_ = const [],
      List<String> and = const [],
      List<Term> values = const []}) async {
    await until('$n with ${[for (final p in with_) p.name]}',
        () => button(n, with_, and) != null);
    final b = button(n, with_, and)!;
    await act(StructTerm('presses', [
      _args(b)[1],
      _list([for (final v in _items(_args(b)[3])) _args(v)[1]]),
      _list(values)
    ]));
  }

  /// The names by which the app shows agents, as text.
  List<String> get names => switch (told['names']) {
        final Term t => _items(_args(t)[0]).map(_text).toList(),
        _ => const [],
      };
  Future<void> named(String how, _Phone p, String name) => until(
      '$how ${p.name} $name', () => names.contains('$how(${p.key}, $name)'));

  bool knows(String l, _Phone p) => list(l).any((r) => r.contains(p.key));
}

void main() {
  test('the figure of CSSN on four phones, two of them of children', () async {
    final out = '../programs/vglp/cva/tmp.sphere_test_$pid';
    addTearDown(() {
      if (Directory(out).existsSync()) {
        Directory(out).deleteSync(recursive: true);
      }
    });
    final r = await Process.run('sh', [
      '../programs/vglp/cva/platform/sphere.sh',
      '../programs/spheres/childhood/sphere.txt',
      out,
    ]);
    if (r.exitCode != 0) throw StateError('${r.stdout}\n${r.stderr}');
    final room = _Room();
    _Phone phone(String n, String kind) {
      final k = generateKeyPair();
      return _Phone(n, kind, _Net((pub: k.pub, priv: k.priv), room), out);
    }

    final alice = phone('alice', 'is_person'), bob = phone('bob', 'is_person');
    final carol = phone('carol', 'is_operated'),
        dave = phone('dave', 'is_operated');
    final all = [alice, bob, carol, dave];
    for (final p in all) {
      await p.start();
    }

    // The persons undertake the contract; a child's phone asks for nothing.
    for (final p in [alice, bob]) {
      await p.until('the texts', () => p.told.containsKey('asks_to_undertake'));
      expect(p.undertaken, isFalse);
      await p.act(_s('undertakes'));
      await p.until('undertaken', () => p.undertaken);
      expect(p.net.open, isEmpty);
      await p.act(_s('open_place'));
    }
    for (final p in [carol, dave]) {
      expect(p.told.containsKey('asks_to_undertake'), isFalse);
      expect(p.net.open, isNotEmpty);
    }

    // Alice names Bob, and nobody else has that name in her app.
    await alice.until('three near', () => alice.menu(0).length == 3);
    await alice
        .act(StructTerm('names', [_s(bob.key), _s('Bob')]));
    await alice
        .act(StructTerm('names', [_s(carol.key), _s('Bob')]));
    expect(alice.notices, ['name_taken(Bob)']);
    await alice
        .act(StructTerm('names', [_s(carol.key), _s('Carol')]));

    await alice.press('Acquaint', values: [_s(bob.key)]);
    await bob.until('a contact', () => bob.knows('Contacts', alice));
    await alice.until('a contact', () => alice.knows('Contacts', bob));

    // The holder of a child's phone chooses the guardian, once.
    expect(alice.menu(2), isEmpty);
    await carol.act(StructTerm('chooses', [_s(alice.key)]));
    await carol.act(StructTerm('chooses', [_s(bob.key)]));
    await dave.act(StructTerm('chooses', [_s(bob.key)]));
    await alice.until('the new phone', () => alice.menu(2).contains(carol.key));
    expect(alice.menu(2), [carol.key]);
    await bob.until('the new phone', () => bob.menu(2).contains(dave.key));
    expect(bob.menu(2), [dave.key]);
    expect(carol.net.open, isEmpty);
    await alice.press('Create child', values: [_s(carol.key)]);
    await bob.press('Create child', values: [_s(dave.key)]);
    await alice.until('the menu empty', () => alice.menu(2).isEmpty);

    await alice.press('Befriend', with_: [bob]);
    await alice.until('a friend', () => alice.knows('Friends', bob));

    // Alice's app is closed, and opened again.
    await alice.close();
    await alice.start();
    expect(alice.agent.firstStart, isFalse);
    await alice.until('the screen again', () => alice.told.containsKey('screens'));
    expect(_text(alice.told['me']!), 'me(${alice.key}, is_person)');
    expect(alice.knows('Friends', bob), isTrue);

    await alice.press('Child acquaint', with_: [carol, bob]);
    await bob.press('Child acquaint', with_: [dave, alice]);
    await alice.press('Children acquaint', with_: [carol, dave, bob]);
    await alice.press('Children befriend', with_: [carol, dave, bob]);
    await carol.until('a friend', () => carol.knows('Friends', dave));
    await dave.until('a friend', () => dave.knows('Friends', carol));

    for (final p in all) {
      expect(p.errors, isEmpty, reason: p.name);
      expect(p.net.strangers, isEmpty,
          reason: '${p.name} declares each agent before it sends to it');
      final t = [...p.times]..sort();
      print('${p.name}: ${t.length} acts, median ${t[t.length ~/ 2]} ms, '
          'most ${t.last} ms');
    }
    print('${room.carried} messages, ${room.bytes} bytes');
    for (final p in all) {
      p.agent.dispose();
    }
  });

  test('persons whose phones are near encounter each other at one place',
      () async {
    final set = Directory('../programs/vglp/cva/tmp.sphere_places_$pid')
      ..createSync();
    addTearDown(() => set.deleteSync(recursive: true));
    File('../programs/tests/vglp/cvgi/encounters.term')
        .copySync('${set.path}/sphere.term');
    final program = '${set.path}/out';
    final r = await Process.run('sh', [
      '../programs/vglp/cva/platform/sphere.sh',
      '${set.path}/sphere.txt',
      program,
    ]);
    if (r.exitCode != 0) throw StateError('${r.stdout}\n${r.stderr}');
    final room = _Room();
    _Phone phone(String n) {
      final k = generateKeyPair();
      return _Phone(
          n, 'is_person', _Net((pub: k.pub, priv: k.priv), room), program);
    }

    final all = [phone('alice'), phone('bob'), phone('carol')];
    for (final p in all) {
      await p.start();
      await p.until('the texts', () => p.told.containsKey('asks_to_undertake'));
      await p.act(_s('undertakes'));
      await p.act(StructTerm(
          'position', [ConstTerm(32000000), ConstTerm(34800000)]));
    }
    // Alice and Bob are near each other, and Carol's place is closed.
    final [alice, bob, carol] = all;
    for (final p in all) {
      await p.press('Open place');
    }
    await alice.act(_s('open_place'));
    await bob.act(_s('open_place'));
    await alice.until('an encounter', () => alice.knows('Encountered', bob));
    await bob.until('an encounter', () => bob.knows('Encountered', alice));
    expect(alice.knows('Encountered', carol), isFalse);
    expect(carol.list('Encountered'), isEmpty);
    // Carol opens her place too, and the three are at the place of one of them.
    await carol.act(_s('open_place'));
    for (final p in [alice, bob]) {
      await carol.until('an encounter', () => carol.knows('Encountered', p));
      await p.until('an encounter', () => p.knows('Encountered', carol));
    }
    for (final p in all) {
      expect(p.errors, isEmpty, reason: p.name);
      expect(p.net.strangers, isEmpty, reason: p.name);
      p.agent.dispose();
    }
  });

  test('the names and the cards of persons and of a child', () async {
    final set = Directory('../programs/vglp/cva/tmp.sphere_names_$pid')
      ..createSync();
    addTearDown(() => set.deleteSync(recursive: true));
    File('../programs/tests/vglp/cvgi/names.term')
        .copySync('${set.path}/sphere.term');
    final program = '${set.path}/out';
    final r = await Process.run('sh', [
      '../programs/vglp/cva/platform/sphere.sh',
      '${set.path}/sphere.txt',
      program,
    ]);
    if (r.exitCode != 0) throw StateError('${r.stdout}\n${r.stderr}');
    final room = _Room();
    _Phone phone(String n, String kind) {
      final k = generateKeyPair();
      return _Phone(n, kind, _Net((pub: k.pub, priv: k.priv), room), program);
    }

    final alice = phone('alice', 'is_person'),
        bob = phone('bob', 'is_person'),
        mallory = phone('mallory', 'is_person'),
        wendy = phone('wendy', 'is_operated');
    final all = [alice, bob, mallory, wendy];
    List<Term> words(String a, String b) => [_s(a), _s(b)];
    for (final p in all) {
      await p.start();
    }
    for (final p in [alice, bob, mallory]) {
      await p.until('the texts', () => p.told.containsKey('asks_to_undertake'));
      await p.act(_s('undertakes'));
      await p.until('undertaken', () => p.undertaken);
      await p.act(_s('open_place'));
    }

    // The card of a person goes to the phones that are near, and a new one too.
    await alice.press('Write', values: words('Alicia', 'Ali'));
    for (final p in all) {
      await p.named('by_card', alice, 'Alicia');
    }
    await alice.press('Write', values: words('Alice', 'Ali'));
    for (final p in all) {
      await p.named('by_card', alice, 'Alice');
      expect(p.names, hasLength(1));
    }

    // Wendy gets a name.  Alice, who took part, gets the card, and the phones
    // that are near the phone of Wendy get no message with the name.
    await alice.until('all near', () => alice.menu(0).length == 3);
    await wendy.act(StructTerm('chooses', [_s(alice.key)]));
    await alice.until('the new phone', () => alice.menu(2).contains(wendy.key));
    await alice.press('Child', values: [_s(wendy.key)]);
    await alice.press('Write child',
        with_: [wendy], values: words('Wendolyn', 'Wen'));
    await alice.named('by_card', wendy, 'Wendolyn');
    await wendy.act(_s('open_place'));
    await mallory.until(
        'Wendy near', () => mallory.menu(0).contains(wendy.key));
    await bob.until('Wendy near', () => bob.menu(0).contains(wendy.key));
    await alice.press('Acquaint', values: [_s(bob.key)]);
    await alice.press('Acquaint', values: [_s(mallory.key)]);
    await mallory.until('a contact', () => mallory.knows('Contacts', alice));
    await alice.until('two contacts',
        () => alice.knows('Contacts', bob) && alice.knows('Contacts', mallory));

    // Bob, a teacher, sees the name when Alice asks that he knows Wendy.
    expect(room.told(bob, 'Wendolyn'), isFalse);
    await alice.press('Child acquaint', with_: [bob, wendy]);
    await bob.named('by_card', wendy, 'Wendolyn');
    await wendy.until('a contact', () => wendy.knows('Contacts', bob));

    // A changed name goes to those who had the one before.  A card that is
    // changed on the way is not taken.
    final lost = <String>[];
    final from = _Room.latin1Text(utf8.encode('Gwendolyn'));
    room.changes = (to, m) {
      final hex = [
        for (final b in utf8.encode(from)) b.toRadixString(16).padLeft(2, '0')
      ].join();
      final t = _Room.latin1Text(m), at = t.indexOf(hex);
      if (to.hex != bob.key || at < 0) return m;
      lost.add(to.hex);
      return m..[at + 1] = 'a'.codeUnitAt(0);
    };
    await alice.press('Write child',
        with_: [wendy], values: words('Gwendolyn', 'Wen'));
    await alice.named('by_card', wendy, 'Gwendolyn');
    expect(lost, isNotEmpty);
    room.changes = null;
    await alice.press('Write child',
        with_: [wendy], values: words('Wendy', 'Wen'));
    await alice.named('by_card', wendy, 'Wendy');
    await bob.named('by_card', wendy, 'Wendy');
    expect(bob.seen.where((n) => n.contains(wendy.key)).toSet(), {
      'by_card(${wendy.key}, Wendolyn)',
      'by_card(${wendy.key}, Wendy)',
    });

    // By the line "Shown as", the name that a person gave wins over the card.
    await alice.press('Show name', with_: [bob], and: ['Ali']);
    await bob.named('named', alice, 'Ali');
    expect(bob.names.where((n) => n.contains(alice.key)), hasLength(1));
    await mallory.named('by_card', alice, 'Alice');

    // Mallory was near Wendy, and knows Alice, her guardian.
    for (final n in ['Wendolyn', 'Gwendolyn', 'Wendy']) {
      expect(room.told(mallory, n), isFalse, reason: n);
      expect(room.told(alice, n), isTrue, reason: n);
    }
    expect(mallory.names.where((n) => n.contains(wendy.key)), isEmpty);
    for (final p in all) {
      expect(p.errors, isEmpty, reason: p.name);
      expect(p.net.strangers, isEmpty, reason: p.name);
      p.agent.dispose();
    }
  });

  test('a server gives two phones the address of each other by Reach', () async {
    final set = Directory('../programs/vglp/cva/tmp.sphere_reach_$pid')
      ..createSync();
    addTearDown(() => set.deleteSync(recursive: true));
    File('../programs/tests/vglp/cvgi/reach.term')
        .copySync('${set.path}/sphere.term');
    File('${set.path}/sphere.txt').writeAsStringSync('Reach\n');
    final r = await Process.run('sh', [
      '../programs/vglp/cva/platform/sphere.sh',
      '${set.path}/sphere.txt',
      '${set.path}/reach',
    ]);
    if (r.exitCode != 0) throw StateError('${r.stdout}\n${r.stderr}');
    final room = _Room();
    _Phone phone(String n) {
      final k = generateKeyPair();
      return _Phone(n, 'is_person', _Net((pub: k.pub, priv: k.priv), room),
          '${set.path}/reach')
        ..net.address = '$n:1';
    }

    final alice = phone('alice'), bob = phone('bob'), dave = phone('dave');
    final all = [alice, bob, dave];
    for (final p in [alice, bob]) {
      p.servers.add(dave);
    }
    for (final p in all) {
      await p.start();
      await p.act(_s('undertakes'));
      await p.until('undertaken', () => p.undertaken);
      await p.act(_s('open_place'));
    }
    for (final (p, q) in [(alice, bob), (alice, dave), (bob, dave)]) {
      await p.until('${q.name} near', () => p.menu(0).contains(q.key));
      await p.press('Acquaint', values: [_s(q.key)]);
      await p.until('contact', () => p.knows('Contacts', q));
      await q.until('contact', () => q.knows('Contacts', p));
    }
    await bob.press('Permit', with_: [alice, dave], values: [_s('perm')]);
    await alice.until('the permission', () => alice.knows('Permissions', bob));
    for (final p in all) {
      await p.act(_s('close_place'));
    }
    // The network tells this to no person, so the test looks for it.
    Future<void> found() async {
      for (var i = 0; i < 200; i++) {
        if (alice.net.isPeerReachable(bob.net.pub)) return;
        await Future<void>.delayed(const Duration(milliseconds: 100));
      }
      throw StateError('alice has ${alice.net.addresses}, bob '
          '${bob.net.addresses}');
    }

    int received() => dave.list('Received').length;

    // The phone of Alice loses that of Bob, and presents the permission by
    // itself; the server gives each the address of the other.
    room.part(alice.net, bob.net);
    expect(alice.net.isPeerReachable(bob.net.pub), isFalse);
    await dave.until('the permission', () => received() == 1);
    await found();
    expect(alice.net.addresses, {bob.key: 'bob:1'});
    expect(bob.net.addresses, {alice.key: 'alice:1'});

    // The phone of Bob is off when Alice asks.  The server gives the addresses
    // once it has both, which are then the new ones.
    await bob.close();
    room.part(alice.net, bob.net);
    await dave.until('the second', () => received() == 2);
    await dave._acts;
    expect(alice.net.addresses, isEmpty);
    bob.net.address = 'bob:2';
    await bob.start();
    await found();
    expect(alice.net.addresses, {bob.key: 'bob:2'});
    expect(received(), 2);
    for (final p in all) {
      expect(p.errors, isEmpty);
    }
    for (final p in all) {
      await p.close();
    }
  }, timeout: const Timeout(Duration(minutes: 5)));

  test('an updated app has the buttons and the texts of its new version',
      () async {
    final set = Directory('../programs/vglp/cva/tmp.sphere_new_$pid')
      ..createSync();
    addTearDown(() => set.deleteSync(recursive: true));
    final term =
        File('../programs/tests/vglp/cvgi/reach.term').readAsStringSync();
    // The second version comes to the place of the first, as on a phone, since
    // the place is in the names of the procedures.
    Future<String> version(String n, String text) async {
      Directory('${set.path}/$n').createSync();
      File('${set.path}/$n/sphere.term').writeAsStringSync(text);
      File('${set.path}/$n/sphere.txt').writeAsStringSync('Reach\n');
      final r = await Process.run('sh', [
        '../programs/vglp/cva/platform/sphere.sh',
        '${set.path}/$n/sphere.txt',
        '${set.path}/$n/reach',
      ]);
      if (r.exitCode != 0) throw StateError('${r.stdout}\n${r.stderr}');
      return '${set.path}/$n/reach';
    }

    final first = await version('one', term);
    final second = await version(
        'two',
        term
            .replaceAll('Acquaint', 'Meet')
            .replaceAll('a contract of the tests', 'a contract of two tests'));
    final room = _Room();
    _Phone phone(String n) {
      final k = generateKeyPair();
      return _Phone(
          n, 'is_person', _Net((pub: k.pub, priv: k.priv), room), first);
    }

    final alice = phone('alice'), bob = phone('bob');
    String texts() => _text(bob.told['asks_to_undertake']!);
    for (final p in [alice, bob]) {
      await p.start();
      await p.until('the texts', () => p.told.containsKey('asks_to_undertake'));
    }
    expect(texts(), contains('a contract of the tests'));
    await alice.act(_s('undertakes'));
    await alice.until('Acquaint', () => alice.button('Acquaint', []) != null);
    await alice.close();
    await bob.close();
    Directory(first).deleteSync(recursive: true);
    Directory(second).renameSync(first);
    for (final p in [alice, bob]) {
      await p.start();
      expect(p.agent.updated, isTrue, reason: '${p.agent.updateRefusal}');
    }
    await alice.until('Meet', () => alice.button('Meet', []) != null);
    expect(alice.button('Acquaint', []), isNull);
    await bob.until('new texts', () => texts().contains('two tests'));
    for (final p in [alice, bob]) {
      expect(p.errors, isEmpty);
      await p.close();
    }
  }, timeout: const Timeout(Duration(minutes: 5)));

  test('a phone that is off holds up no act that waits for another', () async {
    final set = Directory('../programs/vglp/cva/tmp.sphere_off_$pid')
      ..createSync();
    addTearDown(() => set.deleteSync(recursive: true));
    File('../programs/tests/vglp/cvgi/promises.term')
        .copySync('${set.path}/sphere.term');
    final program = '${set.path}/out';
    final r = await Process.run('sh', [
      '../programs/vglp/cva/platform/sphere.sh',
      '${set.path}/sphere.txt',
      program,
    ]);
    if (r.exitCode != 0) throw StateError('${r.stdout}\n${r.stderr}');
    final room = _Room();
    _Phone phone(String n) {
      final k = generateKeyPair();
      return _Phone(
          n, 'is_person', _Net((pub: k.pub, priv: k.priv), room), program);
    }

    final all = [phone('alice'), phone('bob'), phone('carol')];
    for (final p in all) {
      await p.start();
      await p.until('the texts', () => p.told.containsKey('asks_to_undertake'));
      await p.act(_s('undertakes'));
      await p.act(_s('open_place'));
    }
    final [alice, bob, carol] = all;
    await alice.until('two near', () => alice.menu(0).length == 2);
    for (final p in [bob, carol]) {
      await alice.press('Acquaint', values: [_s(p.key)]);
      await alice.until('a contact', () => alice.knows('Contacts', p));
      await p.until('a contact', () => p.knows('Contacts', alice));
    }

    // Alice promises, and the machine keeps the promise with Bob's phone.
    await alice.press('Promise', with_: [bob]);
    await bob.until('help', () => bob.knows('Helped', alice));
    await alice.until('no promise', () => !alice.knows('Promised', bob));

    // Bob's phone is off, and Alice's knows it.  The machine sends nothing to
    // it, and Alice may take her promise back and promise again.
    Future<void> rests() async {
      for (final p in all) {
        await p._acts;
      }
      await Future<void>.delayed(const Duration(milliseconds: 500));
    }

    await rests();
    await bob.close();
    await rests();
    final went = room.waiting.length;
    await alice.press('Promise', with_: [bob]);
    await alice.until('a promise', () => alice.knows('Promised', bob));
    await rests();
    expect(room.waiting.length, went, reason: 'nothing waits for Bob');
    await alice.press('Take back', with_: [bob]);
    await alice.until('no promise', () => !alice.knows('Promised', bob));
    await alice.press('Promise', with_: [carol]);
    await carol.until('help', () => carol.knows('Helped', alice));

    // Bob's phone is on again, and gets the help of a promise made before.
    await alice.press('Promise', with_: [bob]);
    await alice.until('a promise', () => alice.knows('Promised', bob));
    await bob.start();
    await alice.until('no promise', () => !alice.knows('Promised', bob));

    // Bob's phone stops, and Alice's does not know it yet.  The machine asks
    // Bob's phone, so Alice's act on the same promise waits, and her act with
    // Carol does not.
    await rests();
    room.unseen = true;
    await bob.close();
    final asked = room.waiting.length;
    await alice.press('Promise', with_: [bob]);
    await rests();
    expect(room.waiting.length, greaterThan(asked));
    await alice.press('Take back', with_: [bob]);
    await rests();
    expect(alice.knows('Promised', bob), isTrue);
    await alice.press('Promise', with_: [carol]);
    await alice.until('no promise', () => !alice.knows('Promised', carol));
    expect(alice.knows('Promised', bob), isTrue);

    // Then Alice's phone finds that it does not reach Bob's.  The machine
    // gives its act up, and Alice's act goes on.
    room.notice();
    await alice.until('no promise', () => !alice.knows('Promised', bob));
    await bob.start();
    await rests();
    expect(alice.knows('Promised', bob), isFalse);

    // The two phones are as before.
    await alice.press('Promise', with_: [bob]);
    await alice.until('a promise', () => alice.knows('Promised', bob));
    await alice.until('no promise', () => !alice.knows('Promised', bob));
    for (final p in all) {
      expect(p.errors, isEmpty, reason: p.name);
      expect(p.net.strangers, isEmpty, reason: p.name);
      p.agent.dispose();
    }
  });

  test('two phones prove that they have one contract before any act', () async {
    final set = Directory('../programs/vglp/cva/tmp.sphere_proof_$pid')
      ..createSync();
    addTearDown(() => set.deleteSync(recursive: true));
    File('../programs/tests/vglp/cvgi/names.term')
        .copySync('${set.path}/sphere.term');
    final program = '${set.path}/out', other = '${set.path}/other';
    final r = await Process.run('sh', [
      '../programs/vglp/cva/platform/sphere.sh',
      '${set.path}/sphere.txt',
      program,
    ]);
    if (r.exitCode != 0) throw StateError('${r.stdout}\n${r.stderr}');
    // The program of another contract: the same, but for the hash of its text.
    final c = await Process.run('cp', ['-r', program, other]);
    expect(c.exitCode, 0);
    final self = File('$other/self.glp');
    final text = self.readAsStringSync();
    final hash = RegExp(r"^contract_texts\(\['([0-9a-f]{64})'\]\)\.$",
        multiLine: true);
    expect(hash.allMatches(text), hasLength(1));
    self.writeAsStringSync(text.replaceFirst(
        hash, "contract_texts(['${'0' * 64}'])."));
    final room = _Room();
    _Phone phone(String n, String kind, String of) {
      final k = generateKeyPair();
      return _Phone(n, kind, _Net((pub: k.pub, priv: k.priv), room), of);
    }

    final alice = phone('alice', 'is_person', program),
        bob = phone('bob', 'is_person', program),
        eve = phone('eve', 'is_person', program),
        mallory = phone('mallory', 'is_person', other),
        wendy = phone('wendy', 'is_operated', program),
        trudy = phone('trudy', 'is_operated', other);
    final all = [alice, bob, eve, mallory, wendy, trudy];
    Set<String> others(_Phone p) => switch (p.told['other_contracts']) {
          final Term t => _items(_args(t)[0]).map(_text).toSet(),
          _ => const {},
        };
    for (final p in all) {
      await p.start();
    }
    Future<void> opens(_Phone p) async {
      await p.until('the texts', () => p.told.containsKey('asks_to_undertake'));
      await p.act(_s('undertakes'));
      await p.until('undertaken', () => p.undertaken);
      await p.act(_s('open_place'));
    }

    for (final p in [alice, bob, mallory]) {
      await opens(p);
    }
    // Alice and Bob have one contract, and acquaint.  Mallory's phone has
    // another: each of the two is told, and neither meets the other.
    await alice.until('Bob and Mallory near',
        () => alice.menu(0).toSet().containsAll({bob.key, mallory.key}));
    await alice.press('Acquaint', values: [_s(bob.key)]);
    await alice.until('a contact', () => alice.knows('Contacts', bob));
    await alice.press('Acquaint', values: [_s(mallory.key)]);
    await alice.until(
        'another contract', () => others(alice).contains(mallory.key));
    await mallory.until(
        'another contract', () => others(mallory).contains(alice.key));

    // The proof of Eve is changed on its way to Alice, so it is no proof.
    final signed = [
      for (final b in utf8.encode('undertaken'))
        b.toRadixString(16).padLeft(2, '0')
    ].join();
    var changed = 0;
    room.changes = (to, m) {
      final t = _Room.latin1Text(m), at = t.indexOf(signed);
      if (to.hex != alice.key || at < 0) return m;
      changed++;
      return m..[at + 1] = m[at + 1] == 0x34 ? 0x35 : 0x34;
    };
    await opens(eve);
    await eve.until('Alice near', () => eve.menu(0).contains(alice.key));
    await eve.press('Acquaint', values: [_s(alice.key)]);
    await bob.until('Eve near', () => bob.menu(0).contains(eve.key));
    await bob.press('Acquaint', values: [_s(eve.key)]);
    await bob.until('a contact', () => bob.knows('Contacts', eve));
    expect(changed, 1);
    room.changes = null;
    expect(alice.knows('Contacts', eve), isFalse);
    expect(others(alice), {mallory.key});
    expect(others(bob), isEmpty);

    // A new phone proves the contract that it has, and undertakes it by the
    // act by which it is entered.  One with another contract is not entered.
    for (final p in [wendy, trudy]) {
      await p.act(StructTerm('chooses', [_s(alice.key)]));
      await alice.until('the new phone', () => alice.menu(2).contains(p.key));
      await alice.press('Child', values: [_s(p.key)]);
    }
    await wendy.until('undertaken', () => wendy.list('Guardians').isNotEmpty ||
        _text(wendy._screen(1)).contains('guardian'));
    await alice.until('Trudy', () => others(alice).contains(trudy.key));
    await trudy.until('Alice', () => others(trudy).contains(alice.key));
    expect(_text(trudy._screen(1)).contains('guardian'), isFalse);
    expect(others(wendy), isEmpty);

    // The app of Alice is closed and opened again: the proofs were kept.
    await alice.close();
    await alice.start();
    await alice.until('others', () => others(alice).length == 2);
    room.went.clear();
    await alice.press('Write child',
        with_: [wendy], values: [_s('Wendy'), _s('Wen')]);
    await alice.named('by_card', wendy, 'Wendy');
    for (final p in [alice, wendy]) {
      expect(
          (room.went[p.key] ?? const [])
              .map(_Room.latin1Text)
              .any((t) => t.contains(signed)),
          isFalse,
          reason: '${p.name} has the proof already');
    }
    for (final p in all) {
      expect(p.errors, isEmpty, reason: p.name);
      expect(p.net.strangers, isEmpty, reason: p.name);
      p.agent.dispose();
    }
  });
}
