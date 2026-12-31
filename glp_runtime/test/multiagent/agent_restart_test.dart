/// An agent's local state survives the termination of its application (IGLP
/// d70ec2e, Definition "Restart": "the local state s_p of p at restart is its
/// local state at termination"; Implementation Notes, "Persistence": the
/// runtime keeps it by a store, "saving it when the application goes to the
/// background, which the platform announces before it may kill the
/// application, and at no other time"; "A message is handed to the layer, and
/// a delivered message acknowledged to the layer, in the cycle that makes or
/// applies it, and a restart resumes from the state the store holds").  The
/// host's call is [AgentRuntime.save], made here where the phone goes to the
/// background.
///
/// "A madGLP run therefore continues across a restart ...: a message the
/// layer delivers after a restart finds the entry its localization created, a
/// pending value is still pending, and a Send class that was enabled is
/// enabled still."  Two agents, `a` and `b`, each saving its state in a store
/// of its own: `a` cold-calls `b` with a reader, and once its person acts
/// assigns the reader's writer, so the value leaves `a` and is pending there
/// until `b` acknowledges it.  Both applications terminate while the layer
/// holds the value undelivered; both restart from their stores; the layer
/// delivers the value, which finds `b`'s entry and is applied, and `b`'s
/// acknowledgement releases `a`'s pending value.
///
/// The layer here is the test's: a queue of the messages sent, each with an
/// id, which survives the agents' termination as GNA's queue does (GNA,
/// "Networking Assumptions", Fair message delivery: "the queue survives the
/// termination of the application").
@Timeout.none
library;

import 'dart:async';
import 'dart:io';
import 'dart:typed_data';

import 'package:test/test.dart';
import 'package:glp_runtime/engine/glp_engine.dart';
import 'package:glp_runtime/multiagent/mad_helpers.dart';
import 'package:glp_runtime/multiagent/agent_runtime.dart';
import 'package:glp_runtime/multiagent/agent_state_store.dart';
import 'package:glp_runtime/multiagent/glp_network.dart' show PubKey;
import 'package:glp_runtime/multiagent/simulation_network.dart';
import 'package:glp_runtime/runtime/saved_state.dart';
import 'package:glp_runtime/runtime/terms.dart';
import 'package:glp_runtime/wire/artefact.dart';

/// `a` sends `b` a reader, and assigns its writer `hello` when its person
/// says `go`; `b` tells its person what the reader becomes.  Each is its
/// agent's one program, started from agent(ch(_?,_),ch(_?,_)), every agent's
/// initial goal (GLP-Spec maglp.tex, Definition "Multiagent GLP"; IGLP,
/// Implementation Notes, "Boot").
const String _playA = r'''
RsMsg ::= value(Constant).

exported procedure agent(Channel(Stream(Constant), Stream(Constant))?, Channel(Stream(NetIn(RsMsg)), Stream(NetMsg(RsMsg)))?).
agent(ch(In, []), ch(_, [msg(b, value(X?))])) :- relay(In?, X).

procedure relay(Stream(Constant)?, Constant).
relay([go | _], hello).
relay([], none).
''';

const String _playB = r'''
RsMsg ::= value(Constant).
RsOut ::= got(Constant).

exported procedure agent(Channel(Stream(Constant), Stream(RsOut))?, Channel(Stream(NetIn(RsMsg)), Stream(NetMsg(RsMsg)))?).
agent(ch(_, []), ch(N, [])) :- b_in(N?).

procedure b_in(Stream(NetIn(RsMsg))?).
b_in([msg(_, value(V)) | _]) :- show(V?).
b_in([pending_link(_, _) | In]) :- b_in(In?).
b_in([]).

procedure show(Constant?).
show(hello) :- send_to_user([got(hello)]).
''';

/// `c` cold-calls `b` and leaves sender/1 waiting on when_idle, which
/// cold-calls `b` again when it passes, and waiter/1, which waits on
/// sender/1's assignment and then on when_idle (when_idle_test.dart).
const String _idle = r'''
Go ::= go.

exported procedure agent(Channel(Stream(Constant), Stream(Constant))?, Channel(Stream(NetIn(Constant)), Stream(NetMsg(Constant)))?).
agent(ch(_, []), ch(_, [msg(b, ping) | Out?])) :- sender(X, Out), waiter(X?).

procedure sender(Go, Stream(NetMsg(Constant))).
sender(go, [msg(b, pong)]) :- when_idle | send_to_user([sender]).

procedure waiter(Go?).
waiter(go) :- when_idle | send_to_user([waiter]).
''';

/// `o` watches its own public address and local network: each stream begins
/// with the present value, none in the simulation (the GLP paper f265fec,
/// "Networking seam"; IGLP 07a2b00, "Simulation realisation").
const String _own = r'''
Shown ::= addr(PeerAddress) ; net(Network).

exported procedure agent(Channel(Stream(Constant), Stream(Shown))?, Channel(Stream(NetIn(Constant)), Stream(NetMsg(Constant)))?).
agent(ch(_, []), ch(_, [])) :- declare(public_address(A)), declare(network(N)), watch_a(A?), watch_n(N?).

procedure watch_a(Stream(PeerAddress)?).
watch_a([X | S]) :- ground(X?) | send_to_user([addr(X?)]), watch_a(S?).
watch_a([]).

procedure watch_n(Stream(Network)?).
watch_n([X | S]) :- ground(X?) | send_to_user([net(X?)]), watch_n(S?).
watch_n([]).
''';

/// `k` keeps four integers of magnitude 2^62 and more in a goal until its
/// person says `go`, passing over the `refresh` a restart puts on the
/// person's stream, and then shows them: a saved state holds every integer
/// (sGLP #12, 2026-11-12: an integer of magnitude 2^62 or more aborted the
/// writing of a state).
const String _big = r'''
Big ::= big(Integer, Integer, Integer, Integer).

exported procedure agent(Channel(Stream(Constant), Stream(Big))?, Channel(Stream(NetIn(Constant)), Stream(NetMsg(Constant)))?).
agent(ch(In, []), ch(_, [])) :- keep(In?, 4611686018427387904, 9223372036854775807, -4611686018427387905, -9223372036854775807).

procedure keep(Stream(Constant)?, Integer?, Integer?, Integer?, Integer?).
keep([go | _], A, B, C, D) :- send_to_user([big(A?, B?, C?, D?)]).
keep([refresh | In], A, B, C, D) :- keep(In?, A?, B?, C?, D?).
keep([], _, _, _, _).
''';

/// `t` shows its person each act of theirs and each message that comes, and
/// begins with the acts it is given at once.
const String _teller = r'''
Told ::= act(Constant) ; message(Constant).

exported procedure agent(Channel(Stream(Constant), Stream(Told))?, Channel(Stream(NetIn(Constant)), Stream(NetMsg(Constant)))?).
agent(ch(In, []), ch(N, [])) :- acts(In?), messages(N?).

procedure acts(Stream(Constant)?).
acts([A | In]) :- ground(A?) | send_to_user([act(A?)]), acts(In?).
acts([]).

procedure messages(Stream(NetIn(Constant))?).
messages([msg(_, C) | N]) :- ground(C?) | send_to_user([message(C?)]), messages(N?).
messages([pending_link(_, _) | N]) :- messages(N?).
messages([]).
''';

/// `s` sends `t` a message for each act of its person's.
const String _sender = r'''
exported procedure agent(Channel(Stream(Constant), Stream(Constant))?, Channel(Stream(NetIn(Constant)), Stream(NetMsg(Constant)))?).
agent(ch(In, []), ch(_, Out?)) :- send_each(In?, Out).

procedure send_each(Stream(Constant)?, Stream(NetMsg(Constant))).
send_each([A | In], [msg(t, A?) | Out?]) :- ground(A?) | send_each(In?, Out).
send_each([], []).
''';

/// `l` opens a stream to `r` by a cold call, and puts on it each act of its
/// person's; `r` tells its person each element of it.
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
LiOut ::= read(Constant).

exported procedure agent(Channel(Stream(Constant), Stream(LiOut))?, Channel(Stream(NetIn(LiMsg)), Stream(NetMsg(LiMsg)))?).
agent(ch(_, []), ch(N, [])) :- r_in(N?).

procedure r_in(Stream(NetIn(LiMsg))?).
r_in([msg(_, link(Xs)) | _]) :- read_each(Xs?).
r_in([pending_link(_, _) | N]) :- r_in(N?).
r_in([]).

procedure read_each(Stream(Constant)?).
read_each([X | Xs]) :- ground(X?) | send_to_user([read(X?)]), read_each(Xs?).
read_each([]).
''';

/// A store during whose reading, once the agent is set up and before its local
/// state stands, [duringStart] happens: at a restart from the saved state as
/// the compiled program is read, and after a crash as the incarnation is.
class _SlowStore extends MemoryAgentStateStore {
  Future<void> Function()? duringStart;

  Future<void> _happens() async {
    final happens = duringStart;
    duringStart = null;
    await happens?.call();
  }

  @override
  Future<Uint8List?> loadProgram() async {
    await _happens();
    return super.loadProgram();
  }

  @override
  Future<int?> loadIncarnation() async {
    await _happens();
    return super.loadIncarnation();
  }
}

/// A store that refuses to set the running mark while [refuses].
class _MarkRefused extends MemoryAgentStateStore {
  bool refuses = false;

  @override
  Future<void> saveRunning(bool running) async {
    if (refuses && running) throw StateError('the mark is refused');
    return super.saveRunning(running);
  }
}

/// A message the layer holds: its sender, its recipient, its payload and the
/// id the layer gave it.
typedef _Held = ({String from, String to, Uint8List payload, String id});

void main() {
  late String root;
  late Directory dir;
  late String playA;
  late String playB;
  late String idle;
  late String own;
  late String big;
  late String teller;
  late String sender;
  late String writer;
  late String reader;

  setUpAll(() {
    // Under the root, so the program's scope holds the root self.glp
    // (agent_runtime_test.dart).
    dir = Directory('../programs/tests').createTempSync('glp_agent_restart_');
    playA = '${dir.path}/play_a.glp';
    File(playA).writeAsStringSync(_playA);
    playB = '${dir.path}/play_b.glp';
    File(playB).writeAsStringSync(_playB);
    idle = '${dir.path}/idle.glp';
    File(idle).writeAsStringSync(_idle);
    own = '${dir.path}/own.glp';
    File(own).writeAsStringSync(_own);
    big = '${dir.path}/big.glp';
    File(big).writeAsStringSync(_big);
    teller = '${dir.path}/teller.glp';
    File(teller).writeAsStringSync(_teller);
    sender = '${dir.path}/sender.glp';
    File(sender).writeAsStringSync(_sender);
    writer = '${dir.path}/writer.glp';
    File(writer).writeAsStringSync(_writer);
    reader = '${dir.path}/reader.glp';
    File(reader).writeAsStringSync(_reader);
    root = File('../programs/self.glp').absolute.path;
  });
  tearDownAll(() => dir.deleteSync(recursive: true));

  /// The layer's queue, the messages each agent was told are delivered, and
  /// each agent's transcript.
  final queue = <_Held>[];
  final delivered = <String, List<String>>{};
  final out = <String, List<String>>{};
  var nextId = 0;

  setUp(() {
    queue.clear();
    delivered.clear();
    out.clear();
    nextId = 0;
  });

  AgentRuntime host(String id, String program, AgentStateStore store,
      ({PubKey pub, Uint8List priv}) kp) {
    final agent = AgentRuntime(
      agentId: id,
      program: program,
      rootSelfGlpPath: root,
      keyPair: kp,
      stateStore: store,
    );
    out.putIfAbsent(id, () => []);
    delivered.putIfAbsent(id, () => []);
    agent.onOutput = out[id]!.add;
    agent.onDelivered = delivered[id]!.add;
    agent.onSendMadMessage = (to, payload) async => queue.add((
          from: id,
          to: to,
          payload: Uint8List.fromList(payload),
          id: 'm${nextId++}',
        ));
    return agent;
  }

  /// Deliver every message the layer holds for [agent], named [name].
  Future<List<_Held>> deliverTo(String name, AgentRuntime agent) async {
    final mine = queue.where((m) => m.to == name).toList();
    queue.removeWhere((m) => m.to == name);
    for (final m in mine) {
      await agent.onMadMessageReceived(m.from, m.payload, messageId: m.id);
    }
    return mine;
  }

  test('an agent with an open link and a pending value is terminated and '
      'restarted; the message the layer delivers after restart finds its entry '
      'and is applied, and the pending value is acknowledged', () async {
    final kpA = generateKeyPair();
    final kpB = generateKeyPair();
    // a keeps its state in a file the application names, b in the memory
    // of the process that outlives it.
    final storeA = FileAgentStateStore('${dir.path}/a.state');
    final storeB = MemoryAgentStateStore();

    final a1 = host('a', playA, storeA, kpA);
    final b1 = host('b', playB, storeB, kpB);
    await a1.initialize();
    await b1.initialize();
    expect(File('${dir.path}/a.state').existsSync(), isFalse,
        reason: 'nothing is saved until the host calls save: the state is '
            'saved when the app goes to the background, and at no other time');
    expect(queue.map((m) => '${m.from}>${m.to}'), ['a>b'],
        reason: 'the cold call waits in the layer');

    // b applies the cold call: its localization creates the entry of a's
    // reader, _r(a, 1), and b's goal suspends on it.
    final coldCall = await deliverTo('b', b1);
    expect(b1.ctx!.wp.findByRemote(GlobalName.reader('a', 1)), isNotNull);
    expect(delivered['b'], [coldCall.single.id],
        reason: 'the layer is told the cold call is delivered in the cycle '
            'that applied it');

    // a's person acts: the writer is assigned, the value leaves a, and is
    // pending there until acknowledged.
    await a1.injectUserInput(ConstTerm('go'));
    expect(a1.ctx!.hasPendingReaderValue('a', 1), isTrue);
    final value = queue.where((m) => m.from == 'a' && m.to == 'b').toList();
    expect(value, hasLength(1), reason: 'the value waits in the layer');

    // Both applications go to the background, which saves each agent's
    // state, and terminate.  The layer keeps its queue.
    expect(await a1.save(), isTrue);
    expect(await b1.save(), isTrue);
    expect(File('${dir.path}/a.state').existsSync(), isTrue);
    a1.dispose();
    b1.dispose();
    final restartedFrom = out['b']!.length;

    // Both restart, each from its store, and go on from the state saved: no
    // entry goal is posted again.
    final a2 = host('a', playA, FileAgentStateStore('${dir.path}/a.state'),
        kpA);
    final b2 = host('b', playB, storeB, kpB);
    await a2.initialize();
    await b2.initialize();
    expect(out['a']!.where((l) => l.startsWith('[GOAL] Started')),
        hasLength(1),
        reason: 'the restarted agent posts no entry goal');
    expect(a2.ctx!.hasPendingReaderValue('a', 1), isTrue,
        reason: 'a pending value is still pending');
    expect(b2.ctx!.wp.findByRemote(GlobalName.reader('a', 1)), isNotNull,
        reason: 'the entry its localization created survives');

    // The layer delivers the value after the restart: it finds b's entry and
    // is applied, waking the goal suspended on the reader.
    final delivery = await deliverTo('b', b2);
    expect(delivery.single.id, value.single.id);
    expect(out['b']!.sublist(restartedFrom), contains('< got(hello)'));
    expect(b2.ctx!.wp.findByRemote(GlobalName.reader('a', 1)), isNull,
        reason: 'the entry is removed when its value is applied');
    expect(delivered['b'], contains(value.single.id));

    // b's acknowledgement reaches a, and releases its pending value.
    expect(queue.map((m) => '${m.from}>${m.to}'), ['b>a']);
    await deliverTo('a', a2);
    expect(a2.ctx!.hasPendingReaderValue('a', 1), isFalse,
        reason: 'the pending value is acknowledged');
  });

  // "A madGLP run therefore continues across a restart" (IGLP,
  // Implementation Notes, "Persistence"): GLP issue 206 has a phone, restarted
  // twice, from which nothing written on a channel opened before left.
  test('a stream opened before a restart carries what is written on it after '
      'one restart and after two, of either of its ends', () async {
    final kpL = generateKeyPair();
    final kpR = generateKeyPair();
    final storeL = MemoryAgentStateStore();
    final storeR = MemoryAgentStateStore();
    var l = host('l', writer, storeL, kpL);
    var r = host('r', reader, storeR, kpR);
    await l.initialize();
    await r.initialize();

    Future<void> carries(String word) async {
      await l.injectUserInput(ConstTerm(word));
      while (queue.isNotEmpty) {
        await deliverTo('r', r);
        await deliverTo('l', l);
      }
      expect(out['r'], contains('< read($word)'));
    }

    await carries('one');
    for (final word in ['two', 'three']) {
      expect(await l.save(), isTrue);
      l.dispose();
      l = host('l', writer, storeL, kpL);
      await l.initialize();
      await carries(word);
    }
    expect(await r.save(), isTrue);
    r.dispose();
    r = host('r', reader, storeR, kpR);
    await r.initialize();
    await carries('four');
    expect(out['r']!.where((x) => x.startsWith('< ')),
        [for (final w in ['one', 'two', 'three', 'four']) '< read($w)']);
    l.dispose();
    r.dispose();
  });

  test('a saved state holds an integer of any magnitude: the agent restarted '
      'from it shows the integers its goal kept', () async {
    final kp = generateKeyPair();
    final store = MemoryAgentStateStore();
    final k1 = host('k', big, store, kp);
    await k1.initialize();
    expect(await k1.save(), isTrue);
    k1.dispose();
    final restartedFrom = out['k']!.length;

    final k2 = host('k', big, store, kp);
    await k2.initialize();
    await k2.injectUserInput(ConstTerm('go'));
    expect(
        out['k']!.sublist(restartedFrom),
        contains('< big(4611686018427387904, 9223372036854775807, '
            '-4611686018427387905, -9223372036854775807)'));
  });

  test('a delivered message is acknowledged in the cycle that applies it, '
      'and nothing is saved in a cycle', () async {
    // IGLP d70ec2e, Implementation Notes, "Persistence": "A message is handed
    // to the layer, and a delivered message acknowledged to the layer, in the
    // cycle that makes or applies it"; the state is saved "when the
    // application goes to the background ... and at no other time".  Until
    // 2026-11-10 a message was acknowledged once a state holding it applied
    // was saved, and every cycle saved.
    final storeB = MemoryAgentStateStore();
    final a = host('a', playA, MemoryAgentStateStore(), generateKeyPair());
    final b = host('b', playB, storeB, generateKeyPair());
    await a.initialize();
    await b.initialize();

    final coldCall = await deliverTo('b', b);
    expect(b.ctx!.wp.findByRemote(GlobalName.reader('a', 1)), isNotNull);
    expect(delivered['b'], [coldCall.single.id]);
    expect(storeB.saves, 0, reason: 'no cycle saves');
  });

  test('a save asked for during a cycle is taken after it: the state saved '
      'is one between cycles', () async {
    final storeB = MemoryAgentStateStore();
    final kpB = generateKeyPair();
    final a = host('a', playA, MemoryAgentStateStore(), generateKeyPair());
    final b = host('b', playB, storeB, kpB);
    await a.initialize();
    await b.initialize();

    final coldCall = queue.single;
    queue.clear();
    final cycle =
        b.onMadMessageReceived('a', coldCall.payload, messageId: coldCall.id);
    // The cycle begins once the code that delivered the message has returned.
    await Future<void>.value();
    final saved = b.save();
    await cycle;
    expect(await saved, isTrue);
    expect(storeB.saves, 1);

    // The state saved holds the cold call applied.
    final b2 = host('b', playB, storeB, kpB);
    await b2.initialize();
    expect(b2.ctx!.wp.findByRemote(GlobalName.reader('a', 1)), isNotNull);
    expect(b2.ctx!.wp.serializerAppendedCount, 1);
  });

  test('the host saves at a graceful exit, between cycles, every Send of the '
      'last cycle handed over: a restart from it hands nothing over again and '
      'posts no entry goal; a crash erases the state, and the agent starts '
      'afresh', () async {
    // IGLP eb40e65, Graceful Exit, Crash and Restart: "A crash erases the
    // local state.  The agent restarts in its initial local state, under the
    // same key pair and in a new incarnation."
    final kpA = generateKeyPair();
    final storeA = MemoryAgentStateStore();
    final a1 = host('a', playA, storeA, kpA);
    final b = host('b', playB, MemoryAgentStateStore(), generateKeyPair());
    await a1.initialize();
    await b.initialize();
    // b applies the cold call, and its localization creates the entry of
    // a's reader, _r(a, 1).
    await deliverTo('b', b);
    expect(queue, isEmpty);
    expect(storeA.saves, 0);

    // a's person acts: the cycle assigns the writer and hands the value's
    // message to the layer, at once.
    await a1.injectUserInput(ConstTerm('go'));
    expect(queue.map((m) => '${m.from}>${m.to}'), ['a>b']);
    expect(a1.ctx!.mp.sendableLength, 0,
        reason: 'the cycle handed its Send over');

    // The app goes to the background, which saves, and terminates.
    expect(await a1.save(), isTrue);
    expect(storeA.saves, 1);
    a1.dispose();

    // a restarts from the state the store holds: the value is pending there,
    // nothing is handed over again, and no entry goal is posted.
    final a2 = host('a', playA, storeA, kpA);
    await a2.initialize();
    expect(queue.map((m) => '${m.from}>${m.to}'), ['a>b'],
        reason: 'the message is handed over once');
    expect(a2.ctx!.mp.sendableLength, 0);
    expect(a2.ctx!.hasPendingReaderValue('a', 1), isTrue,
        reason: 'the value is pending until b acknowledges it');
    expect(out['a']!.where((l) => l.startsWith('[GOAL] Started')),
        hasLength(1),
        reason: 'the restarted agent posts no entry goal');

    // The value reaches b and is applied; b's acknowledgement releases a's
    // pending value, and nothing more leaves a.
    await deliverTo('b', b);
    expect(out['b'], contains('< got(hello)'));
    expect(queue.map((m) => '${m.from}>${m.to}'), ['b>a']);
    await deliverTo('a', a2);
    expect(a2.ctx!.hasPendingReaderValue('a', 1), isFalse);
    expect(queue, isEmpty);

    // a crashes, with no save since: the running mark is set, so a restarts
    // in its initial local state, in the next incarnation (IGLP 3923073,
    // Definition "Restart after a Crash"), the state last saved discarded.
    a2.dispose();
    final a3 = host('a', playA, storeA, kpA);
    await a3.initialize();
    expect(a3.restartedAfterCrash, isTrue);
    expect(a3.firstStart, isTrue);
    expect(a3.ctx!.incarnation, 2);
    expect(a3.ctx!.hasPendingReaderValue('a', 1, incarnation: 1), isFalse,
        reason: 'nothing of the links of incarnation 1 remains');
    expect(out['a']!.where((l) => l.startsWith('[GOAL] Started')),
        hasLength(2), reason: 'the initial goal is posted again');
    expect(queue.map((m) => '${m.from}>${m.to}'), ['a>b'],
        reason: 'the fresh start cold-calls b again');
    expect(storeA.saves, 1, reason: 'nothing is saved at the restart');
  });

  test('over a store, a goal waiting on when_idle is re-tried after the '
      'hand-over, as with none, and no run is saved', () async {
    /// `c` over [store], its outputs and its Sends recorded in the order
    /// they happen, each Send with the number of saves kept before it.
    Future<List<String>> run(MemoryAgentStateStore store) async {
      final events = <String>[];
      final c = AgentRuntime(
        agentId: 'c',
        program: idle,
        rootSelfGlpPath: root,
        stateStore: store,
      );
      c.onOutput = (line) {
        if (line.startsWith('< ')) events.add('out ${line.substring(2)}');
      };
      c.onSendMadMessage =
          (to, payload) async => events.add('send $to after ${store.saves}');
      await c.initialize();
      return events;
    }

    // The boot's cycle: the cold call is handed over; sender/1 passes and
    // cold-calls b again, which is handed over; waiter/1 then passes.
    final store = MemoryAgentStateStore();
    expect(await run(store), [
      'send b after 0',
      'out sender',
      'send b after 0',
      'out waiter',
    ]);
    expect(store.saves, 0);
  });

  test('a save that fails is reported and leaves the running mark set; the '
      'agent runs on, and the next save keeps its state and clears the mark',
      () async {
    // IGLP eb40e65, Implementation Notes, "Persistence", Failure: "If a save
    // fails, the running mark stays set, so the next start follows a crash;
    // the runtime reports the failure."
    final storeB = MemoryAgentStateStore();
    final kpB = generateKeyPair();
    final a = host('a', playA, MemoryAgentStateStore(), generateKeyPair());
    final b = host('b', playB, storeB, kpB);
    final logs = <String>[];
    b.onLog = (_, m) => logs.add(m);
    await a.initialize();
    await b.initialize();
    expect(await b.save(), isTrue, reason: 'the state before the cold call');
    await b.resume();

    await deliverTo('b', b);
    expect(delivered['b'], hasLength(1),
        reason: 'acknowledged in the cycle, whatever the store');
    expect(b.ctx!.wp.findByRemote(GlobalName.reader('a', 1)), isNotNull);

    storeB.failNextSaves = 1;
    expect(await b.save(), isFalse);
    expect(logs.where((l) => l.startsWith('[ERROR]')), hasLength(1));
    expect(storeB.saves, 1, reason: 'the store keeps the state saved before');

    // The running mark stays set, the save having failed, so the next start
    // follows a crash (IGLP 3923073, Persistence, Failure): b starts afresh
    // and the state saved before is discarded.
    final early = host('b', playB, storeB, kpB);
    await early.initialize();
    expect(early.restartedAfterCrash, isTrue);
    expect(early.ctx!.wp.findByRemote(GlobalName.reader('a', 1)), isNull);
    expect(await storeB.load(), isNull);
    expect(storeB.saves, 1);
    early.dispose();

    // The agent runs on, once the application resumes, and the next save
    // keeps its state and clears the mark.
    await b.resume();
    await a.injectUserInput(ConstTerm('go'));
    await deliverTo('b', b);
    expect(out['b'], contains('< got(hello)'));
    expect(await b.save(), isTrue);
    expect(storeB.saves, 2);
    expect(storeB.running, isFalse);
    expect(logs.where((l) => l.startsWith('[ERROR]')), hasLength(1));
    b.dispose();

    final b2 = host('b', playB, storeB, kpB);
    await b2.initialize();
    expect(b2.restartedAfterCrash, isFalse);
    expect(b2.ctx!.wp.serializerAppendedCount, 1,
        reason: 'the state saved holds the cold call applied');
  });

  test('a resumption that comes before the save ends is taken when it ends: '
      'the agent takes the next act, and the running mark is set; a save '
      'asked for after it suspends the agent again', () async {
    // Audit issue 339, fault 1.
    final store = MemoryAgentStateStore();
    final t = host('t', teller, store, generateKeyPair());
    await t.initialize();
    final saved = t.save();
    final resumed = t.resume();
    final act = t.injectUserInput(ConstTerm('one'));
    expect(await saved, isTrue);
    await resumed;
    expect(t.suspended, isFalse);
    expect(store.running, isTrue);
    await act;
    expect(out['t'], contains('< act(one)'));

    final again = t.save();
    unawaited(t.resume());
    final last = t.save();
    expect(await again, isTrue);
    expect(await last, isTrue);
    await pumpEventQueue();
    expect(t.suspended, isTrue);
    expect(store.running, isFalse);
    expect(store.saves, 3);
  });

  test('a save is taken ahead of the events that wait: the acts of the '
      'person are kept with it, in order, and the messages are not applied, '
      'and are delivered again', () async {
    // Audit issue 339, fault 2.
    final store = MemoryAgentStateStore();
    final kp = generateKeyPair();
    final s = host('s', sender, MemoryAgentStateStore(), generateKeyPair());
    final t = host('t', teller, store, kp);
    await s.initialize();
    await t.initialize();
    for (var i = 0; i < 50; i++) {
      await s.injectUserInput(ConstTerm(i));
    }
    final messages = queue.where((m) => m.to == 't').toList();
    expect(messages, hasLength(50));

    var applied = 0;
    void count(Future<void> f) => unawaited(f.then((_) => applied++));
    count(t.injectUserInput(ConstTerm('one')));
    for (final m in messages) {
      count(t.onMadMessageReceived(m.from, m.payload, messageId: m.id));
    }
    count(t.injectUserInput(ConstTerm('two')));
    expect(await t.save(), isTrue);
    expect(applied, 0, reason: 'no event before the save in hand');
    expect(delivered['t'], isEmpty, reason: 'no message is acknowledged');
    expect(out['t']!.where((l) => l.startsWith('< ')), isEmpty);

    // The application ends, and a restart takes both acts, once each; the
    // layer delivers each message again, and it is applied once.
    out['t']!.clear();
    final t2 = host('t', teller, store, kp);
    await t2.initialize();
    expect(out['t']!.where((l) => l.startsWith('< ')),
        ['< act(one)', '< act(two)', '< act(refresh)']);
    await deliverTo('t', t2);
    expect(out['t']!.where((l) => l.startsWith('< message')),
        [for (var i = 0; i < 50; i++) '< message($i)']);
    expect(delivered['t'], [for (final m in messages) m.id]);

    // Where the application resumes instead, the agent takes the acts and
    // then the messages.
    out['t']!.clear();
    await t.resume();
    await pumpEventQueue();
    expect(applied, 52);
    expect(out['t']!.where((l) => l.startsWith('< ')), [
      '< act(one)',
      '< act(two)',
      for (var i = 0; i < 50; i++) '< message($i)',
    ]);
  });

  test('a save that fails leaves the running mark set, so the next start '
      'follows a crash: the state saved before it is discarded, and the agent '
      'starts afresh in the next incarnation', () async {
    // IGLP eb40e65, Implementation Notes, "Persistence", Failure: "If a save
    // fails, the running mark stays set, so the next start follows a crash".
    final storeB = MemoryAgentStateStore();
    final kpB = generateKeyPair();
    final a = host('a', playA, MemoryAgentStateStore(), generateKeyPair());
    final b1 = host('b', playB, storeB, kpB);
    await a.initialize();
    await b1.initialize();
    expect(await b1.save(), isTrue, reason: 'the state before the cold call');
    await b1.resume();
    await deliverTo('b', b1);
    expect(b1.ctx!.wp.serializerAppendedCount, 1);

    storeB.failNextSaves = 1;
    expect(await b1.save(), isFalse);
    b1.dispose(); // the application ends, its save failed

    final b2 = host('b', playB, storeB, kpB);
    await b2.initialize();
    expect(b2.restartedAfterCrash, isTrue);
    expect(b2.firstStart, isTrue);
    expect(b2.ctx!.incarnation, 2);
    expect(storeB.incarnation, 2);
    expect(b2.ctx!.wp.serializerAppendedCount, 0,
        reason: 'the state saved before the failed save is not restored');
    expect(storeB.saves, 1, reason: 'nothing is saved at the restart');
  });

  test('a store that refuses every save: each save asked for is reported, '
      'the agent runs on, and the event loop stays free', () async {
    // IGLP, Implementation Notes, "Event-driven execution": the host event
    // loop stays live, "so timers, I/O, and the UI stay live".
    final storeB = MemoryAgentStateStore();
    final a = host('a', playA, MemoryAgentStateStore(), generateKeyPair());
    final b = host('b', playB, storeB, generateKeyPair());
    final logs = <String>[];
    b.onLog = (_, m) => logs.add(m);
    await a.initialize();
    await b.initialize();
    storeB.failNextSaves = 1 << 30;

    final fired = Completer<void>();
    Timer(Duration.zero, fired.complete);
    final saving = b.save();
    await fired.future;
    expect(await saving, isFalse);
    expect(await b.save(), isFalse);
    expect(logs.where((l) => l.startsWith('[ERROR]')), hasLength(2),
        reason: 'each save asked for is reported once');

    // A save, kept or not, suspends the agent; the application resumes.
    await b.resume();
    await deliverTo('b', b);
    await a.injectUserInput(ConstTerm('go'));
    await deliverTo('b', b);
    expect(out['b'], contains('< got(hello)'),
        reason: 'the agent runs on its state in memory');
    expect(delivered['b'], hasLength(2));
    expect(storeB.saves, 0);
  }, timeout: const Timeout(Duration(minutes: 2)));

  test('a disposed agent takes no event and its save keeps nothing, and the '
      'next launch from its store is the one agent that writes it', () async {
    // IGLP, Implementation Notes, "Event-driven execution": "shutdown is the
    // embedding application's"; Definition "Restart" and "Persistence": one
    // agent and one store per launch.  Cloud #6, Code_inbox 2026-11-08 21:13
    // UTC: dispose did nothing, and two launches in one process wrote one
    // state file.
    final storeA = MemoryAgentStateStore();
    final kpA = generateKeyPair();
    final a = host('a', playA, storeA, kpA);
    final b = host('b', playB, MemoryAgentStateStore(), generateKeyPair());
    await a.initialize();
    await b.initialize();
    expect(await a.save(), isTrue);
    final logs = <String>[];
    a.onLog = (_, m) => logs.add(m);
    final saves = storeA.saves;
    final sent = queue.length;

    a.dispose();
    expect(a.disposed, isTrue);
    await a.injectUserInput(ConstTerm('go'));
    expect(await a.save(), isFalse, reason: 'no save after the dispose');
    expect(storeA.saves, saves);
    expect(queue.length, sent, reason: 'nothing handed to the layer');
    expect(out['a']!.where((l) => l == '> go'), isEmpty,
        reason: 'the channel to the person is closed');
    expect(logs.where((l) => l.contains('is not taken')), isNotEmpty);

    // The next launch from the same store goes on from it, and saves in it.
    final a2 = host('a', playA, storeA, kpA);
    await a2.initialize();
    expect(a2.firstStart, isFalse);
    await a2.injectUserInput(ConstTerm('go'));
    expect(await a2.save(), isTrue);
    expect(storeA.saves, greaterThan(saves));
    expect(a.disposed, isTrue);
  });

  test('the public-address and network declarations stand across a restart: '
      'the store keeps them, and each stream is given the new layer\'s present '
      'value again (the GLP paper f265fec, "Networking seam"; IGLP 07a2b00, '
      '"Persistence")', () async {
    final kp = generateKeyPair();
    final store = MemoryAgentStateStore();
    final o1 = host('o', own, store, kp);
    await o1.initialize();
    expect(out['o']!.where((l) => l.startsWith('< ')),
        ['< addr(none)', '< net(none)'],
        reason: 'the simulation\'s layer knows no address and no network');
    expect(o1.runtime!.seamDeclarations.standing.map((d) => d.kind.name),
        containsAll(['publicAddress', 'network']));
    expect(await o1.save(), isTrue);
    o1.dispose();

    final o2 = host('o', own, store, kp);
    await o2.initialize();
    expect(o2.runtime!.seamDeclarations.standing.map((d) => d.kind.name),
        containsAll(['publicAddress', 'network']),
        reason: 'the store keeps both standing');
    expect(o2.runtime!.publicAddressStreams.isDeclared('wan'), isTrue);
    expect(o2.runtime!.networkStreams.isDeclared('local'), isTrue);
    expect(out['o']!.where((l) => l.startsWith('< ')),
        ['< addr(none)', '< net(none)', '< addr(none)', '< net(none)'],
        reason: 'at the restart each standing stream is given the new '
            'layer\'s present value');
  });

  // A layer delivers again, as soon as the runtime listens to it, each message
  // kept from before the application ended (GNA, Section 2.9).
  for (final crashed in [false, true]) {
    test('a message delivered while the agent starts is applied once its '
        'local state stands, and only then acknowledged, '
        '${crashed ? 'after a crash' : 'after a graceful exit'}', () async {
      final kpS = generateKeyPair();
      final kpT = generateKeyPair();
      final store = _SlowStore();
      final s = host('s', sender, MemoryAgentStateStore(), kpS);
      final t1 = host('t', teller, store, kpT);
      await s.initialize();
      await t1.initialize();
      if (!crashed) expect(await t1.save(), isTrue);
      t1.dispose();
      await s.injectUserInput(ConstTerm('kept'));
      out['t']!.clear();

      final t2 = host('t', teller, store, kpT);
      late Future<void> applied;
      store.duringStart = () async {
        applied = deliverTo('t', t2);
        await Future<void>.delayed(Duration.zero);
        expect(delivered['t'], isEmpty,
            reason: 'the agent has no state to apply the message to');
      };
      await t2.initialize();
      await applied;
      expect(out['t']!.where((l) => l.startsWith('< message(')),
          ['< message(kept)']);
      expect(delivered['t'], hasLength(1));
    });
  }

  test('a save asked for while the agent restores its state is made once the '
      'state stands, and loses nothing of it', () async {
    final kpS = generateKeyPair();
    final kpT = generateKeyPair();
    final store = _SlowStore();
    final s = host('s', sender, MemoryAgentStateStore(), kpS);
    final t1 = host('t', teller, store, kpT);
    await s.initialize();
    await t1.initialize();
    expect(await t1.save(), isTrue);
    t1.dispose();

    final t2 = host('t', teller, store, kpT);
    late Future<bool> saved;
    store.duringStart = () async {
      saved = t2.save();
      await Future<void>.delayed(Duration.zero);
    };
    unawaited(t2.initialize());
    // The save suspends the agent, and the start ends once it resumes.
    while (store.duringStart != null) {
      await Future<void>.delayed(Duration.zero);
    }
    await Future<void>.delayed(Duration.zero);
    expect(await saved, isTrue);
    t2.dispose();

    final t3 = host('t', teller, store, kpT);
    await t3.initialize();
    expect(t3.restartedAfterCrash, isFalse);
    await s.injectUserInput(ConstTerm('later'));
    await deliverTo('t', t3);
    expect(out['t']!.where((l) => l.startsWith('< message(')),
        ['< message(later)']);
  });

  // "The agent takes no event while the application is in the background, also
  // when the phone starts it there" (IGLP 585c476, Implementation Notes,
  // "Persistence", When).
  test('an application started in the background: the agent takes no event and '
      'changes nothing in its store, so an end there is a graceful exit, and '
      'it goes on when the application comes to the screen', () async {
    final kpS = generateKeyPair();
    final kpT = generateKeyPair();
    final store = MemoryAgentStateStore();
    final s = host('s', sender, MemoryAgentStateStore(), kpS);
    final t1 = host('t', teller, store, kpT);
    await s.initialize();
    await t1.initialize();
    expect(await t1.save(), isTrue);
    t1.dispose();
    final saved = await store.load();
    await s.injectUserInput(ConstTerm('kept'));
    final held = queue.toList();
    out['t']!.clear();

    // Started in the background, with a message, and ended there.
    final t2 = host('t', teller, store, kpT);
    await t2.initialize(inBackground: true);
    unawaited(deliverTo('t', t2));
    await Future<void>.delayed(const Duration(milliseconds: 20));
    expect(delivered['t'], isEmpty);
    expect(await store.loadRunning(), isFalse);
    expect(await t2.save(), isTrue, reason: 'the store holds its state');
    expect(await store.load(), saved);
    t2.dispose();

    // Started in the background again, and brought to the screen.
    queue.addAll(held);
    final t3 = host('t', teller, store, kpT);
    await t3.initialize(inBackground: true);
    final applied = deliverTo('t', t3);
    await t3.resume();
    await applied;
    expect(t3.restartedAfterCrash, isFalse);
    expect(t3.firstStart, isFalse);
    expect(await store.loadRunning(), isTrue);
    expect(delivered['t'], hasLength(1));
    expect(out['t']!.where((l) => l.startsWith('< message(')),
        ['< message(kept)']);
    // And from there it is suspended and resumed as any other.
    expect(await t3.save(), isTrue);
    expect(await store.loadRunning(), isFalse);
    await t3.resume();
    expect(await store.loadRunning(), isTrue);
  });

  test('an application started in the background after a crash, or for the '
      'first time: its agent starts when it comes to the screen', () async {
    final kp = generateKeyPair();
    final store = MemoryAgentStateStore();
    final a1 = host('a', idle, store, kp);
    await a1.initialize(inBackground: true);
    expect(await a1.save(), isFalse, reason: 'there is no state yet');
    expect(a1.firstStart, isFalse);
    expect(await store.loadIncarnation(), isNull);
    await a1.resume();
    expect(a1.firstStart, isTrue);
    expect(await store.loadIncarnation(), 1);
    a1.dispose(); // a crash

    final a2 = host('a', idle, store, kp);
    await a2.initialize(inBackground: true);
    expect(await store.loadIncarnation(), 1);
    a2.dispose();

    final a3 = host('a', idle, store, kp);
    await a3.initialize(inBackground: true);
    await a3.resume();
    expect(a3.restartedAfterCrash, isTrue);
    expect(await store.loadIncarnation(), 2);
  });

  test('an application that comes to the screen while its agent reads the '
      'state starts it at once', () async {
    final kp = generateKeyPair();
    final store = _SlowStore();
    final t1 = host('t', teller, store, kp);
    await t1.initialize();
    expect(await t1.save(), isTrue);
    t1.dispose();

    final t2 = host('t', teller, store, kp);
    store.duringStart = t2.resume;
    await t2.initialize(inBackground: true);
    expect(await store.loadRunning(), isTrue);
    expect(t2.initialized, isTrue);
  });

  test('a start that cannot set the running mark is reported, and is made at '
      'the next resumption', () async {
    final kp = generateKeyPair();
    final store = _MarkRefused();
    final t1 = host('t', teller, store, kp);
    await t1.initialize();
    expect(await t1.save(), isTrue);
    t1.dispose();

    final t2 = host('t', teller, store, kp);
    await t2.initialize(inBackground: true);
    store.refuses = true;
    await expectLater(t2.resume(), throwsStateError);
    expect(out['t']!.last, startsWith('[ERROR] The agent does not start'));
    expect(t2.initialized, isFalse);
    store.refuses = false;
    await t2.resume();
    expect(t2.initialized, isTrue);
    expect(t2.restartedAfterCrash, isFalse);
  });

  test('a state holds the agent\'s program by its identity, and a state '
      'that holds the whole program, as one did until 2026-12-31, is read', () async {
    final kp = generateKeyPair();
    final store = MemoryAgentStateStore();
    final k1 = host('k', big, store, kp);
    await k1.initialize();
    expect(await k1.save(), isTrue);
    k1.dispose();
    final engine = GlpEngine(rootSelfGlpPath: root)..loadFile(big);
    final artefact = engine.appModule!.artefact as Artefact;
    final now = (await store.load())!;
    // The magic, the version, the code's identity, the name and the key; then
    // the modules, one, the agent's own.
    final head = 4 + 1 + 33 + 2 + 33;
    expect(now[4], savedStateVersion);
    expect(now.sublist(head, head + 3), [1, 2, 32]);
    expect(now.sublist(head + 3, head + 35), artefact.compiledIdentity);
    final whole = artefact.toBytes();
    expect(now.length, lessThan(whole.length + head));
    final length = <int>[];
    for (var n = whole.length; ; n >>= 7) {
      length.add(n < 0x80 ? n : (n & 0x7F) | 0x80);
      if (n < 0x80) break;
    }
    await store.save(Uint8List.fromList([
      ...now.sublist(0, head),
      1,
      1,
      ...length,
      ...whole,
      ...now.sublist(head + 35),
    ]));
    final restartedFrom = out['k']!.length;
    final k2 = host('k', big, store, kp);
    await k2.initialize();
    expect(k2.restartedAfterCrash, isFalse);
    await k2.injectUserInput(ConstTerm('go'));
    expect(out['k']!.sublist(restartedFrom).join('\n'),
        contains('4611686018427387904'));
  });

  test('a saved state is refused under another key', () async {
    final store = MemoryAgentStateStore();
    final a = host('a', playA, store, generateKeyPair());
    await a.initialize();
    expect(await a.save(), isTrue);
    final other = host('a', playA, store, generateKeyPair());
    await expectLater(other.initialize(), throwsStateError);
  });

  test('a saved state the runtime cannot read is a loss of the state: '
      'reported, and the agent starts as after a crash, in the next '
      'incarnation, under the key pair the store keeps; it does not throw',
      () async {
    // IGLP eb40e65, Implementation Notes, "Persistence", Failure: "If the
    // runtime cannot read or cannot restore the saved state, as one written
    // under an earlier format of the store, or under a program the store no
    // longer keeps, the state is lost: the runtime reports it and starts the
    // agent as after a crash."  Until 2026-12-05 the agent started afresh in
    // the incarnation it was in (IGLP d70ec2e).  Seen on the
    // directory server, whose state file was written under store version 1
    // (GLP #14, Code_inbox 2026-11-10 08:11 UTC, item 3).
    final store = MemoryAgentStateStore();
    AgentRuntime launch() {
      final agent = AgentRuntime(
          agentId: 'a', program: playA, rootSelfGlpPath: root, stateStore: store);
      agent.onOutput = out.putIfAbsent('a', () => []).add;
      agent.onSendMadMessage = (to, payload) async => queue.add((
            from: 'a',
            to: to,
            payload: Uint8List.fromList(payload),
            id: 'm${nextId++}',
          ));
      return agent;
    }

    final a1 = launch();
    await a1.initialize();
    expect(await a1.save(), isTrue);
    a1.dispose();
    final kept = (await store.loadKeyPair())!;

    // The state as an earlier format of the store wrote it: the magic, the
    // version byte 1, and what this runtime does not read.
    final old = Uint8List.fromList((await store.load())!);
    old[4] = 1;
    await store.save(old);

    final logs = <String>[];
    final a2 = launch();
    a2.onLog = (_, m) => logs.add(m);
    await a2.initialize();
    expect(a2.firstStart, isTrue, reason: 'the agent starts afresh');
    expect(a2.restartedAfterCrash, isTrue, reason: 'as after a crash');
    expect(a2.ctx!.incarnation, 2);
    expect(store.incarnation, 2, reason: 'written to the store at once');
    expect(logs.where((l) => l.startsWith('[ERROR] the saved state cannot be '
        'read, and is lost')), hasLength(1));
    expect(out['a']!.where((l) => l.startsWith('[GOAL] Started')),
        hasLength(2), reason: 'the entry goal is posted again');
    expect(queue.map((m) => '${m.from}>${m.to}'), ['a>b', 'a>b'],
        reason: 'the fresh start cold-calls b again');
    expect((await store.loadKeyPair())!.pub, kept.pub,
        reason: 'under the key pair the store keeps');
    // The agent runs, and its next save replaces the lost state.
    await a2.injectUserInput(ConstTerm('go'));
    expect(await a2.save(), isTrue);
    final a3 = launch();
    await a3.initialize();
    expect(a3.firstStart, isFalse);
    expect(a3.restartedAfterCrash, isFalse);
    expect(a3.ctx!.incarnation, 2);
    expect(a3.ctx!.hasPendingReaderValue('a', 1), isTrue);
  });
}
