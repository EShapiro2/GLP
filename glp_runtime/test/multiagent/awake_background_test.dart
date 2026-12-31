/// An application that Android keeps awake in the background: its agent takes
/// events there, and the runtime saves the state after each, before the
/// messages of the event leave the agent and before the message it applied is
/// acknowledged to the layer ([AgentRuntime.keepAwake]).  So an end of the
/// application at any point of an event loses nothing: the agent goes on from
/// the state last saved, and the layer delivers the event's message again.
/// CGLP 64ab44d, Implementation Notes, "Persistence", When and Failure.
///
/// `l` opens a stream to `r` and writes on it each act of its person's; `r`
/// tells its person, at each element, all those it has read, the last first.  The layer here is the test's: it keeps a
/// message until the agent acknowledges it, as GNA's does (GNA, Section 2.9).
@Timeout(Duration(minutes: 5))
library;

import 'dart:async';
import 'dart:io';
import 'dart:math';
import 'dart:typed_data';

import 'package:test/test.dart';
import 'package:glp_runtime/multiagent/agent_runtime.dart';
import 'package:glp_runtime/multiagent/agent_state_store.dart';
import 'package:glp_runtime/multiagent/glp_network.dart' show PubKey;
import 'package:glp_runtime/multiagent/simulation_network.dart';
import 'package:glp_runtime/runtime/terms.dart';

const String _writer = r'''
LiMsg ::= link(Stream(Constant)).

exported procedure agent(Channel(Stream(Constant), Stream(Constant))?, Channel(Stream(NetIn(LiMsg)), Stream(NetMsg(LiMsg)))?).
agent(ch(In, []), ch(_, [msg(r, link(Xs?))])) :- write_each(In?, Xs).

procedure write_each(Stream(Constant)?, Stream(Constant)).
write_each([refresh | In], Xs?) :- write_each(In?, Xs).
write_each([A | In], [A? | Xs?]) :- ground(A?), A? =?\= refresh | write_each(In?, Xs).
write_each([], []).
''';

const String _reader = r'''
LiMsg ::= link(Stream(Constant)).
LiOut ::= read(List(Constant)).

exported procedure agent(Channel(Stream(Constant), Stream(LiOut))?, Channel(Stream(NetIn(LiMsg)), Stream(NetMsg(LiMsg)))?).
agent(ch(_, []), ch(N, [])) :- r_in(N?).

procedure r_in(Stream(NetIn(LiMsg))?).
r_in([msg(_, link(Xs)) | _]) :- read_each(Xs?, []).
r_in([pending_link(_, _) | N]) :- r_in(N?).
r_in([]).

procedure read_each(Stream(Constant)?, List(Constant)?).
read_each([X | Xs], Ys) :- ground(X?), ground(Ys?) | send_to_user([read([X? | Ys?])]), read_each(Xs?, [X? | Ys?]).
read_each([], _).
''';

/// The points of an event at which the test ends an application.
enum _At { beforeSave, afterSave, beforeSend, afterSend, beforeAcknowledge }

/// The layer: each message it keeps, until it is acknowledged.
typedef _Kept = ({String from, String to, Uint8List payload, String id});

class _App {
  final String name;
  final String program;
  final String root;
  final List<_Kept> layer;
  final MemoryAgentStateStore disk = MemoryAgentStateStore();
  final ({PubKey pub, Uint8List priv}) keys = generateKeyPair();
  final List<String> out = [];

  /// Whether the application ends at this point.
  bool Function(_At at) ends = (_) => false;
  late AgentRuntime agent;

  /// This run of the application: null once it has ended.
  Object? run;
  int starts = 0;
  static var _next = 0;

  /// The messages handed to the agent in this run.
  final Set<String> _delivered = {};

  _App(this.name, this.program, this.root, this.layer);

  bool get up => run != null;

  bool _ends(Object r, _At at) {
    if (run != r) return true;
    if (!ends(at)) return false;
    end();
    return true;
  }

  void end() {
    run = null;
    agent.dispose();
  }

  Future<void> start({bool awake = true}) async {
    final r = run = Object();
    starts++;
    _delivered.clear();
    agent = AgentRuntime(
      agentId: name,
      program: program,
      rootSelfGlpPath: root,
      keyPair: keys,
      stateStore: _Disk(this, r),
    );
    agent.onOutput = (line) {
      if (run == r) out.add(line);
    };
    agent.onSendMadMessage = (to, payload) async {
      if (_ends(r, _At.beforeSend)) return;
      layer.add((
        from: name,
        to: to,
        payload: Uint8List.fromList(payload),
        id: 'm${_next++}'
      ));
      _ends(r, _At.afterSend);
    };
    agent.onDelivered = (id) {
      if (_ends(r, _At.beforeAcknowledge)) return;
      layer.removeWhere((m) => m.id == id);
    };
    // The run may end in its first cycle: its start then never completes.
    await _orEnd(r, agent.initialize(awake: awake));
  }

  /// Completes with [f], or when the application has ended.
  Future<void> _orEnd(Object r, Future<void> f) async {
    var done = false;
    unawaited(f.then((_) => done = true, onError: (Object _) => done = true));
    while (!done && run == r) {
      await Future<void>.delayed(Duration.zero);
    }
  }

  /// The person's act; true where the application stands after it.
  Future<bool> act(String word) async {
    final r = run!;
    await _orEnd(r, agent.injectUserInput(ConstTerm(word)));
    return run == r;
  }

  /// Hand the agent one message the layer keeps for it, which it was not
  /// handed in this run; false where there is none.
  Future<bool> deliver(Random random) async {
    final mine = [
      for (final m in layer)
        if (m.to == name && !_delivered.contains(m.id)) m
    ];
    if (mine.isEmpty) return false;
    final m = mine[random.nextInt(mine.length)];
    _delivered.add(m.id);
    await _orEnd(
        run!, agent.onMadMessageReceived(m.from, m.payload, messageId: m.id));
    return true;
  }

  /// What the agent has read, by its last word to its person.
  List<String> get read {
    final told = out.lastWhere((l) => l.startsWith('< read('), orElse: () => '');
    if (told.isEmpty) return const [];
    return told
        .substring('< read(['.length, told.length - 2)
        .split(', ')
        .reversed
        .toList();
  }
}

/// The application's disk, which a run that has ended writes no more.
class _Disk implements AgentStateStore {
  final _App app;
  final Object run;
  _Disk(this.app, this.run);
  MemoryAgentStateStore get _d => app.disk;
  bool get _up => app.run == run;

  @override
  Future<void> save(Uint8List state) async {
    if (app._ends(run, _At.beforeSave)) return;
    await _d.save(state);
    app._ends(run, _At.afterSave);
  }

  @override
  Future<void> saveRunning(bool running) async {
    if (_up) await _d.saveRunning(running);
  }

  @override
  Future<void> saveIncarnation(int i) async {
    if (_up) await _d.saveIncarnation(i);
  }

  @override
  Future<void> saveKeyPair(AgentKeyPair k) async {
    if (_up) await _d.saveKeyPair(k);
  }

  @override
  Future<void> saveWithProgram(Uint8List s, Uint8List p) async {
    if (app._ends(run, _At.beforeSave)) return;
    await _d.saveWithProgram(s, p);
    app._ends(run, _At.afterSave);
  }

  @override
  Future<void> saveProgram(Uint8List p) async {
    if (_up) await _d.saveProgram(p);
  }

  @override
  Future<void> discard() async {
    if (_up) await _d.discard();
  }

  @override
  Future<Uint8List?> load() => _d.load();
  @override
  Future<bool> loadRunning() => _d.loadRunning();
  @override
  Future<int?> loadIncarnation() => _d.loadIncarnation();
  @override
  Future<AgentKeyPair?> loadKeyPair() => _d.loadKeyPair();
  @override
  Future<Uint8List?> loadProgram() => _d.loadProgram();
}

void main() {
  late Directory dir;
  late String root;
  late _App l, r;
  final layer = <_Kept>[];
  final random = Random(20261231);

  setUpAll(() {
    dir = Directory('../programs/tests').createTempSync('glp_awake_');
    File('${dir.path}/writer.glp').writeAsStringSync(_writer);
    File('${dir.path}/reader.glp').writeAsStringSync(_reader);
    root = File('../programs/self.glp').absolute.path;
  });
  tearDownAll(() => dir.deleteSync(recursive: true));

  setUp(() {
    layer.clear();
    l = _App('l', '${dir.path}/writer.glp', root, layer);
    r = _App('r', '${dir.path}/reader.glp', root, layer);
  });
  tearDown(() {
    for (final a in [l, r]) {
      if (a.up) a.end();
    }
  });

  /// Deliver every message, starting again each application that ends.
  Future<void> settle({bool awake = true}) async {
    while (true) {
      for (final a in [l, r]) {
        while (!a.up) {
          await a.start(awake: awake);
        }
      }
      if (!await l.deliver(random) && !await r.deliver(random)) {
        if (l.up && r.up) return;
      }
    }
  }

  test('on the screen, an application that ends during an event loses its '
      'state: the link of its agent is gone, and what the other writes does '
      'not reach it', () async {
    // The rule of IGLP, Definition "Restart after a Crash" (Udi, 2026-12-04).
    await l.start(awake: false);
    await r.start(awake: false);
    await settle(awake: false);
    await l.act('one');
    await settle(awake: false);
    expect(r.read, ['one']);
    // r goes to the background, where its state is saved, and comes back.
    expect(await r.agent.save(), isTrue);
    await r.agent.resume();
    // The next word ends it, before it acknowledges the message.
    r.ends = (at) => at == _At.beforeAcknowledge;
    await l.act('two');
    await r.deliver(random);
    expect(r.up, isFalse);
    r.ends = (_) => false;
    await settle(awake: false);
    expect(r.agent.restartedAfterCrash, isTrue);
    expect(r.disk.incarnation, 2);
    await l.act('three');
    await settle(awake: false);
    expect(r.read, isNot(contains('three')));
  });

  for (final at in _At.values) {
    test('awake in the background, an application that ends ${at.name} in an '
        'event goes on from its saved state, and the stream stays open',
        () async {
      await l.start();
      await r.start();
      await settle();
      await l.act('one');
      await settle();
      expect(r.read, ['one']);
      var ended = 0;
      for (final a in [l, r]) {
        a.ends = (x) => x == at && ended++ == 0;
        // An end before the save of the act's event undoes the act.
        final kept = await l.act('two-${a.name}');
        final other = a == l ? r : l;
        while (a.up &&
            (await a.deliver(random) || await other.deliver(random))) {}
        a.ends = (_) => false;
        expect(ended, 1, reason: '${a.name} ended');
        ended = 0;
        await settle();
        if (!kept && !r.read.contains('two-${a.name}')) {
          expect(at, _At.beforeSave);
        }
      }
      await l.act('three');
      await settle();
      expect(r.read.last, 'three');
      for (final a in [l, r]) {
        expect(a.agent.restartedAfterCrash, isFalse, reason: a.name);
        expect(a.disk.incarnation, 1, reason: a.name);
        expect(a.disk.running, isFalse, reason: a.name);
        expect(a.starts, greaterThan(1), reason: a.name);
      }
      expect(layer, isEmpty);
    });
  }

  test('awake in the background, ends at random points: each act that was '
      'kept reaches the other once, in order', () async {
    bool maybe(_At _) => random.nextInt(12) == 0;
    l.ends = maybe;
    r.ends = maybe;
    await settle();
    final certain = <String>[];
    // The acts since the last save kept: an end before the next undoes them.
    final waiting = <String>[];
    var start = l.starts;
    final all = <String>[];
    for (var i = 0; i < 60; i++) {
      final word = 'w$i';
      while (!l.up) {
        await l.start();
      }
      all.add(word);
      // Some saves fail, and the messages then wait for the next.
      if (random.nextInt(6) == 0) l.disk.failNextSaves = 1;
      if (random.nextInt(6) == 0) r.disk.failNextSaves = 1;
      if (l.starts != start) waiting.clear();
      start = l.starts;
      final saves = l.disk.saves;
      if (await l.act(word)) {
        waiting.add(word);
        if (l.disk.saves > saves) {
          certain.addAll(waiting);
          waiting.clear();
        }
      }
      if (random.nextInt(3) > 0) await settle();
    }
    l.ends = r.ends = (_) => false;
    l.disk.failNextSaves = r.disk.failNextSaves = 0;
    await settle();
    await l.act('last');
    all.add('last');
    await settle();
    final read = r.read;
    expect(read, all.where(read.contains).toList(), reason: 'in order, once');
    expect(read, containsAll(certain));
    for (final a in [l, r]) {
      expect(a.disk.incarnation, 1, reason: a.name);
      expect(a.starts, greaterThan(5), reason: a.name);
      expect(a.agent.ctx!.pendingReaderValueCount, 0, reason: a.name);
      expect(a.agent.ctx!.mp.totalLength, 0, reason: a.name);
    }
    expect(layer, isEmpty);
  });

  test('a save that fails awake in the background: no message leaves and none '
      'is acknowledged until a save is kept, by the next event', () async {
    await l.start();
    await r.start();
    await settle();
    r.disk.failNextSaves = 1;
    l.disk.failNextSaves = 1;
    await l.act('one');
    expect(layer, isEmpty, reason: 'the word waits for the save');
    await l.act('two');
    expect(layer.where((m) => m.to == 'r'), isNotEmpty);
    final waits = layer.where((m) => m.to == 'r').first;
    await r.deliver(random);
    expect(layer, contains(waits), reason: 'not acknowledged');
    await settle();
    await l.act('three');
    await settle();
    expect(r.read, ['one', 'two', 'three']);
    expect(layer, isEmpty);
  });

  test('the application goes from the screen to the background, awake, and '
      'back: the running mark is set on the screen alone', () async {
    await l.start(awake: false);
    await r.start(awake: false);
    await settle(awake: false);
    expect(r.disk.running, isTrue);
    expect(await r.agent.keepAwake(), isTrue);
    expect(r.disk.running, isFalse);
    await l.act('one');
    await settle(awake: false);
    expect(r.read, ['one']);
    expect(r.disk.running, isFalse);
    await r.agent.resume();
    expect(r.disk.running, isTrue);
    final saves = r.disk.saves;
    await l.act('two');
    await settle(awake: false);
    expect(r.read, ['one', 'two']);
    expect(r.disk.saves, saves, reason: 'no event saves on the screen');
    // Awake again, and then the phone keeps it awake no more.
    expect(await r.agent.keepAwake(), isTrue);
    expect(await r.agent.save(), isTrue);
    expect(r.agent.suspended, isTrue);
    expect(await r.agent.keepAwake(), isTrue);
    expect(r.agent.suspended, isFalse);
  });

  test('a phone starts the application in the background and keeps it awake: '
      'the agent that waited starts', () async {
    final store = MemoryAgentStateStore();
    final agent = AgentRuntime(
        agentId: 'r',
        program: '${dir.path}/reader.glp',
        rootSelfGlpPath: root,
        keyPair: generateKeyPair(),
        stateStore: store);
    await agent.initialize(inBackground: true);
    expect(store.saves, 0);
    expect(await agent.keepAwake(), isTrue);
    expect(store.saves, greaterThan(0));
    expect(store.running, isFalse);
    agent.dispose();
  });
}
