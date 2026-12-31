/// Incarnations (IGLP db0a117, madglp-spec.tex, Definitions "Incarnation", "Global
/// Variable Name", "Requests and Acknowledgements", "madGLP Local State" and
/// the paragraph after it, "Retire", "madGLP Send Transaction", "Suspension,
/// Termination, Crash", "Restart", "Restart after a Crash"; the Persistence
/// items of appendix-implementation-notes.tex).  An agent p is in an incarnation
/// e_p, 1 at its first start and one more at every restart after a crash;
/// every global name carries its anchor's incarnation, `_w(p, e, i)`, `_r(p, e,
/// i)`, and every message its sender's; each link end records the other
/// end's incarnation; applying a message from p sets E_q(p), and q retires every
/// link end whose other end is at p and whose recorded incarnation of p is below
/// it; traffic for an end the receiver lost is answered gone(G), which
/// retires the sender's end.
///
/// The running mark (IGLP eb40e65, Persistence, When and Restart): set at
/// every start and every resumption, cleared by the save; a start that finds
/// it set follows a crash, which erases the local state: the runtime discards
/// the saved state, increments the incarnation and writes it to the store at
/// once, and starts the agent afresh under the key pair the store keeps; a
/// start that finds a saved state and the mark clear follows a graceful exit,
/// and keeps the incarnation and the links.
///
/// The host's calls are [AgentRuntime.save] at a graceful exit, on a phone
/// when the application goes to the background, and [AgentRuntime.resume]
/// at the resumption; an end of the application with no save since is a
/// crash.  Two agents, `a` and `b`: `a` cold-calls `b`
/// with a reader, and sends `b` a ping when its person says so.
@Timeout.none
library;

import 'dart:io';
import 'dart:typed_data';

import 'package:test/test.dart';
import 'package:glp_runtime/multiagent/mad_helpers.dart';
import 'package:glp_runtime/multiagent/agent_runtime.dart';
import 'package:glp_runtime/multiagent/agent_state_store.dart';
import 'package:glp_runtime/multiagent/glp_network.dart' show PubKey;
import 'package:glp_runtime/multiagent/simulation_network.dart';
import 'package:glp_runtime/runtime/terms.dart';
import 'package:glp_runtime/wire/codec.dart' show wireMsgKindGone;
import 'package:glp_runtime/wire/payload_codec.dart';

/// `a` sends `b` a reader at its start, assigns its writer `hello` when its
/// person says `go`, and cold-calls `b` with `ping` when its person says
/// `ping`; the `refresh` the runtime grants at a restart it passes over.
const String _playA = r'''
RsMsg ::= value(Constant) ; ping.

exported procedure agent(Channel(Stream(Constant), Stream(Constant))?, Channel(Stream(NetIn(RsMsg)), Stream(NetMsg(RsMsg)))?).
agent(ch(In, []), ch(_, [msg(b, value(X?)) | Out?])) :- relay(In?, X, Out).

procedure relay(Stream(Constant)?, Constant, Stream(NetMsg(RsMsg))).
relay([go | _], hello, []).
relay([ping | In], X?, [msg(b, ping) | Out?]) :- relay(In?, X, Out).
relay([refresh | In], X?, Out?) :- relay(In?, X, Out).
relay([], none, []).
''';

/// `b` tells its person what the reader becomes, `got(hello)`, or that it
/// is widowed: its writer, held by the link end `b` kept for it, occurs
/// nowhere once that end is retired (the GLP paper 07835e1,
/// appendix-guards.tex, the paragraph on link ends after the guard table).
const String _playB = r'''
RsMsg ::= value(Constant) ; ping.
RsOut ::= got(Constant) ; widowed.

exported procedure agent(Channel(Stream(Constant), Stream(RsOut))?, Channel(Stream(NetIn(RsMsg)), Stream(NetMsg(RsMsg)))?).
agent(ch(_, []), ch(N, [])) :- b_in(N?).

procedure b_in(Stream(NetIn(RsMsg))?).
b_in([msg(_, value(V)) | _]) :- show(V?).
b_in([msg(_, ping) | In]) :- b_in(In?).
b_in([pending_link(_, _) | In]) :- b_in(In?).
b_in([]).

procedure show(Constant?).
show(hello) :- send_to_user([got(hello)]).
show(V) :- widowed_reader(V?) | send_to_user([widowed]).
''';

/// `a` learns the incarnation of `b` from the message `b` sends at its start,
/// and exports a reader to `b` when its person says `offer`.
const String _playC = r'''
RsMsg ::= value(Constant) ; ping.

exported procedure agent(Channel(Stream(Constant), Stream(Constant))?, Channel(Stream(NetIn(RsMsg)), Stream(NetMsg(RsMsg)))?).
agent(ch(In, []), ch(_, Out?)) :- offer(In?, Out).

procedure offer(Stream(Constant)?, Stream(NetMsg(RsMsg))).
offer([offer | In], [msg(b, value(X?)) | Out?]) :- relay(In?, X, Out).
offer([], []).

procedure relay(Stream(Constant)?, Constant, Stream(NetMsg(RsMsg))).
relay([go | _], hello, []).
relay([ping | In], X?, [msg(b, ping) | Out?]) :- relay(In?, X, Out).
relay([], none, []).
''';

/// `b` as [_playB] has it, which cold-calls `a` with `ping` at its start.
final String _playD = _playB.replaceFirst(
    'agent(ch(_, []), ch(N, [])) :- b_in(N?).',
    'agent(ch(_, []), ch(N, [msg(a, ping)])) :- b_in(N?).');

/// A message the layer holds: its sender, its recipient, its payload and the
/// id the layer gave it.
typedef _Held = ({String from, String to, Uint8List payload, String id});

void main() {
  late String root;
  late Directory dir;
  late String playA;
  late String playB;
  late String playC;
  late String playD;

  setUpAll(() {
    dir = Directory('../programs/tests').createTempSync('glp_incarnations_');
    playA = '${dir.path}/play_a.glp';
    File(playA).writeAsStringSync(_playA);
    playB = '${dir.path}/play_b.glp';
    File(playB).writeAsStringSync(_playB);
    playC = '${dir.path}/play_c.glp';
    File(playC).writeAsStringSync(_playC);
    playD = '${dir.path}/play_d.glp';
    File(playD).writeAsStringSync(_playD);
    root = File('../programs/self.glp').absolute.path;
  });
  tearDownAll(() => dir.deleteSync(recursive: true));

  final queue = <_Held>[];
  final out = <String, List<String>>{};
  var nextId = 0;

  setUp(() {
    queue.clear();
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
    agent.onOutput = out[id]!.add;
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

  /// The application of [agent] goes to the background, which saves, and
  /// comes back, which sets the running mark again; then it terminates with
  /// no save: a crash.
  Future<void> crash(AgentRuntime agent) async {
    expect(await agent.save(), isTrue);
    await agent.resume();
    agent.dispose();
  }

  final rA1 = GlobalName.reader('a', 1); // _r(a, 1, 1)

  test('a start that finds the running mark set is a restart after a crash: '
      'the saved state is discarded, the next incarnation is written to the '
      'store at once, and the agent starts afresh; a second crash opens the '
      'next', () async {
    final storeA = MemoryAgentStateStore();
    final kpA = generateKeyPair();
    final a1 = host('a', playA, storeA, kpA);
    final b = host('b', playB, MemoryAgentStateStore(), generateKeyPair());
    await a1.initialize();
    expect(a1.ctx!.incarnation, 1, reason: 'the first start opens incarnation 1');
    expect(a1.restartedAfterCrash, isFalse);
    expect(storeA.incarnation, 1);
    expect(await storeA.loadRunning(), isTrue,
        reason: 'the mark is set at the start');
    await b.initialize();
    await deliverTo('b', b);
    expect(a1.ctx!.globalSendRegistry.pendingCount, 1,
        reason: 'the global_send goal of the reader sent is the link end');
    expect(await a1.save(), isTrue);
    expect(await storeA.loadRunning(), isFalse,
        reason: 'the save clears the mark');
    await a1.resume();
    expect(await storeA.loadRunning(), isTrue,
        reason: 'the resumption sets it again');
    final saves = storeA.saves;
    a1.dispose(); // no save: a crash
    queue.clear();

    final a2 = host('a', playA, storeA, kpA);
    await a2.initialize();
    expect(a2.restartedAfterCrash, isTrue);
    expect(a2.firstStart, isTrue, reason: 'the agent starts afresh');
    expect(a2.ctx!.incarnation, 2);
    expect(a2.firstStart, isTrue, reason: 'the agent starts afresh');
    expect(await storeA.load(), isNull, reason: 'the state is discarded');
    expect(await storeA.loadIncarnation(), 2,
        reason: 'the incarnation is written at once');
    expect(storeA.saves, saves, reason: 'no state is saved');
    expect(out['a'], contains(startsWith('[INIT] The agent restarts after a '
        'crash, afresh, in incarnation 2')));
    expect(out['a']!.where((l) => l.startsWith('[GOAL] Started')),
        hasLength(2), reason: 'the entry goal is posted again');

    // The fresh boot cold-calls b with a reader named in incarnation 2.
    final again = PayloadCodec.deserializeValuePayload(queue.single.payload);
    expect(again.senderIncarnation, 2);
    expect(extractGlobalNames(again.value).map((n) => '$n'),
        contains('_r(a, 2, 1)'));

    // A second crash, with no save since: incarnation 3.
    a2.dispose();
    final a3 = host('a', playA, storeA, kpA);
    await a3.initialize();
    expect(a3.restartedAfterCrash, isTrue);
    expect(a3.ctx!.incarnation, 3);
    expect(await storeA.loadIncarnation(), 3);
  });

  // Audit issue 322: a save, a resumption, and an end before the next save.
  // The next start restored the earlier save; IGLP 3923073, Persistence,
  // Restart, discards it.
  test('a file store: what was saved before a crash is not restored, and the '
      'incarnation and the key pair stand', () async {
    final path = '${dir.path}/agents/f.state';
    final kpA = generateKeyPair();
    final a1 = host('a', playA, FileAgentStateStore(path), kpA);
    await a1.initialize();
    await crash(a1);
    expect(File(path).existsSync(), isTrue, reason: 'the earlier save');

    final a2 = host('a', playA, FileAgentStateStore(path), kpA);
    await a2.initialize();
    expect(a2.firstStart, isTrue);
    expect(a2.ctx!.incarnation, 2);
    expect(File(path).existsSync(), isFalse);
    expect(await a2.save(), isTrue);
    a2.dispose();

    // A graceful exit: the state and the incarnation are kept.
    final a3 = host('a', playA, FileAgentStateStore(path), kpA);
    await a3.initialize();
    expect(a3.firstStart, isFalse);
    expect(a3.ctx!.incarnation, 2);
    expect(await FileAgentStateStore(path).loadIncarnation(), 2);
  });

  test('a store written before the store kept the incarnation: at a crash the '
      'incarnation is read from the saved state', () async {
    final storeA = MemoryAgentStateStore();
    final kpA = generateKeyPair();
    await crash(await () async {
      final a = host('a', playA, storeA, kpA);
      await a.initialize();
      return a;
    }());
    final a2 = host('a', playA, storeA, kpA);
    await a2.initialize();
    expect(await a2.save(), isTrue); // incarnation 2, in the state
    a2.dispose();

    final old = MemoryAgentStateStore()..running = true;
    await old.saveProgram((await storeA.loadProgram())!);
    await old.save((await storeA.load())!);
    expect(await old.loadIncarnation(), isNull);
    final a3 = host('a', playA, old, kpA);
    await a3.initialize();
    expect(a3.ctx!.incarnation, 3);
    expect(a3.firstStart, isTrue);
  });

  test('a restart after a crash is under the key pair the store keeps, its '
      'incarnation kept in the file beside the state; a crash before any save '
      'opens incarnation 2', () async {
    final path = '${dir.path}/crash_key/a.state';
    AgentRuntime launch() {
      final agent = AgentRuntime(
          agentId: 'a',
          program: playA,
          rootSelfGlpPath: root,
          stateStore: FileAgentStateStore(path));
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
    final key = a1.publicKey!;
    expect(File('$path.incarnation').readAsStringSync(), '1');
    a1.dispose(); // never saved: a crash

    final a2 = launch();
    await a2.initialize();
    expect(a2.restartedAfterCrash, isTrue);
    expect(a2.ctx!.incarnation, 2);
    expect(File('$path.incarnation').readAsStringSync(), '2');
    expect(a2.publicKey, key, reason: 'under the key pair the store keeps');
    expect(File(path).existsSync(), isFalse, reason: 'nothing is saved');

    // Saved, it exits gracefully: the next start keeps incarnation 2.
    expect(await a2.save(), isTrue);
    a2.dispose();
    final a3 = launch();
    await a3.initialize();
    expect(a3.restartedAfterCrash, isFalse);
    expect(a3.firstStart, isFalse);
    expect(a3.ctx!.incarnation, 2);
    expect(a3.publicKey, key);
    a3.dispose(); // after the start, no save: a crash
    final a4 = launch();
    await a4.initialize();
    expect(a4.ctx!.incarnation, 3);
    expect(File('$path.incarnation').readAsStringSync(), '3');
    expect(a4.publicKey, key);
  });

  test('a start that finds the running mark clear keeps the incarnation and the '
      'links, as a graceful restart does', () async {
    final storeA = MemoryAgentStateStore();
    final kpA = generateKeyPair();
    final a1 = host('a', playA, storeA, kpA);
    final b = host('b', playB, MemoryAgentStateStore(), generateKeyPair());
    await a1.initialize();
    await b.initialize();
    await deliverTo('b', b);
    expect(await a1.save(), isTrue);
    a1.dispose();

    final a2 = host('a', playA, storeA, kpA);
    await a2.initialize();
    expect(a2.restartedAfterCrash, isFalse);
    expect(a2.firstStart, isFalse, reason: 'it resumes from the saved state');
    expect(a2.ctx!.incarnation, 1);
    expect(storeA.incarnation, 1);
    expect(a2.ctx!.globalSendRegistry.pendingCount, 1,
        reason: 'the link end stands');
    await a2.injectUserInput(ConstTerm('go'));
    final value = await deliverTo('b', b);
    expect(value, hasLength(1));
    expect(PayloadCodec.senderIncarnationOf(value.single.payload), 1);
    expect(out['b'], contains('< got(hello)'));
    expect(b.ctx!.knownIncarnation('a'), 1);
  });

  test('the names and the messages carry the incarnation: the reader sent in '
      'incarnation 1 is _r(a, 1, 1), and a message sent after a crash restart '
      'carries incarnation 2', () async {
    final storeA = MemoryAgentStateStore();
    final kpA = generateKeyPair();
    final a1 = host('a', playA, storeA, kpA);
    await a1.initialize();
    final coldCall = queue.single;
    expect(PayloadCodec.senderIncarnationOf(coldCall.payload), 1);
    final (:name, :value, :serial, :senderIncarnation, :receiverIncarnation) =
        PayloadCodec.deserializeValuePayload(coldCall.payload);
    expect('$name', '_w(b, 0, 0)', reason: 'the serializer name has incarnation 0');
    expect(serial, isNotNull);
    expect(senderIncarnation, 1);
    expect(receiverIncarnation, 0, reason: 'a knows no incarnation of b');
    // The reader, and the serializer tail of the cold call, _w(b, 0, 0).
    final names = extractGlobalNames(value);
    expect(names.map((n) => '$n'), ['_r(a, 1, 1)', '_w(b, 0, 0)']);
    expect(names.map((n) => n.incarnation), [1, 0]);

    await crash(a1);
    final a2 = host('a', playA, storeA, kpA);
    await a2.initialize();
    queue.clear();
    await a2.injectUserInput(ConstTerm('ping'));
    final ping = queue.single;
    expect(PayloadCodec.senderIncarnationOf(ping.payload), 2);
    expect(PayloadCodec.deserializeValuePayload(ping.payload).serial,
        isNotNull, reason: 'a cold call carries a serial');
  });

  test('the peer learns the incarnation from the first message of the new one and '
      'retires its ends at the restarted agent; widowed_reader(X?) then succeeds on '
      'its waiting reader', () async {
    final storeA = MemoryAgentStateStore();
    final kpA = generateKeyPair();
    final a1 = host('a', playA, storeA, kpA);
    final b = host('b', playB, MemoryAgentStateStore(), generateKeyPair());
    await a1.initialize();
    await b.initialize();
    await deliverTo('b', b);
    expect(b.ctx!.knownIncarnation('a'), 1);
    expect(b.ctx!.wp.findByRemote(rA1), isNotNull,
        reason: 'b holds the end of the link, the entry of _r(a, 1, 1)');
    expect(out['b'], isNot(contains('< widowed')),
        reason: 'the reader\'s writer occurs in the link end: show/1 waits');

    await crash(a1);
    final a2 = host('a', playA, storeA, kpA);
    await a2.initialize();
    expect(a2.ctx!.incarnation, 2);
    expect(out['b'], isNot(contains('< widowed')),
        reason: 'b has heard nothing yet');

    // a's first message in incarnation 2 reaches b.
    await a2.injectUserInput(ConstTerm('ping'));
    await deliverTo('b', b);
    expect(b.ctx!.knownIncarnation('a'), 2);
    expect(b.ctx!.wp.findByRemote(rA1), isNull,
        reason: 'the end at a, recorded in incarnation 1, is retired');
    expect(b.ctx!.hasRetired(rA1), isTrue);
    expect(out['b'], contains('< widowed'),
        reason: 'the writer paired to the waiting reader occurs nowhere');
    expect(out['b'], isNot(contains('< got(hello)')));
  });

  /// `a` and `b` started, `a` having learnt `b`'s incarnation from its first
  /// message, and the reader `_r(a, 1, 1)` exported to `b`, which holds the end.
  Future<({AgentRuntime a, AgentRuntime b, MemoryAgentStateStore storeB,
      ({PubKey pub, Uint8List priv}) kpB})> offered() async {
    final storeB = MemoryAgentStateStore();
    final kpB = generateKeyPair();
    final a = host('a', playC, MemoryAgentStateStore(), generateKeyPair());
    final b = host('b', playD, storeB, kpB);
    await a.initialize();
    await b.initialize();
    await deliverTo('a', a);
    expect(a.ctx!.knownIncarnation('b'), 1);
    await a.injectUserInput(ConstTerm('offer'));
    final coldCall = queue.single;
    expect(PayloadCodec.receiverIncarnationOf(coldCall.payload), 1,
        reason: 'a cold call from a to b is addressed to E_a(b)');
    expect(a.ctx!.globalSendRegistry.all.single.otherIncarnation, 1,
        reason: 'the end records the incarnation of the holder that the '
            'message exporting the name was addressed to');
    await deliverTo('b', b);
    expect(b.ctx!.wp.findByRemote(rA1), isNotNull);
    return (a: a, b: b, storeB: storeB, kpB: kpB);
  }

  // IGLP 0e14c4a, Definition "madGLP Send Transaction": "Agent q applies no
  // value, request or acknowledgement addressed to an earlier incarnation of
  // q: it adds (gone(G), p) to M'_q for the name G of the message, and nothing
  // else changes at q."
  test('a value for an end the receiver lost is answered gone(G), which '
      'retires the sender\'s end: its pending value is dropped', () async {
    final (:a, b: b1, :storeB, :kpB) = await offered();

    // b crashes and restarts afresh: its end of the link is lost.
    await crash(b1);
    final b2 = host('b', playD, storeB, kpB);
    await b2.initialize();
    expect(b2.ctx!.incarnation, 2);
    expect(b2.ctx!.wp.findByRemote(rA1), isNull);
    queue.clear(); // b's message of incarnation 2 is still on its way

    // a, which has heard nothing of it, assigns the writer: the value leaves
    // a, addressed to b's incarnation 1, and is pending there.
    await a.injectUserInput(ConstTerm('go'));
    expect(a.ctx!.hasPendingReaderValue('a', 1), isTrue);
    expect(queue.map((m) => '${m.from}>${m.to}'), ['a>b']);
    expect(PayloadCodec.receiverIncarnationOf(queue.single.payload), 1);

    // b answers gone(_r(a, 1, 1)), addressed to the incarnation the value
    // carried, and applies nothing.
    await deliverTo('b', b2);
    expect(out['b'], isNot(contains('< got(hello)')));
    expect(b2.ctx!.earlyAssignmentCount, 0);
    final gone = queue.where((m) => m.from == 'b' && m.to == 'a').toList();
    expect(gone, hasLength(1));
    final link = PayloadCodec.decodeLinkPayload(gone.single.payload);
    expect(link.kind, wireMsgKindGone);
    expect(link.name, rA1);
    expect(link.senderIncarnation, 2);
    expect(link.receiverIncarnation, 1);

    // The gone retires a's end: the pending value goes, and a has learnt
    // b's incarnation.
    await deliverTo('a', a);
    expect(a.ctx!.hasPendingReaderValue('a', 1), isFalse);
    expect(a.ctx!.hasRetired(rA1), isTrue);
    expect(a.ctx!.knownIncarnation('b'), 2);
    expect(queue, isEmpty, reason: 'a gone is answered with nothing');
  });

  test('a message of the holder\'s new incarnation retires the end the anchor '
      'exported to the old one, before any value is sent', () async {
    final (:a, b: b1, :storeB, :kpB) = await offered();
    await crash(b1);
    final b2 = host('b', playD, storeB, kpB);
    await b2.initialize();
    await deliverTo('a', a);
    expect(a.ctx!.knownIncarnation('b'), 2);
    expect(a.ctx!.hasRetired(rA1), isTrue);
    expect(a.ctx!.globalSendRegistry.pendingCount, 0);
    await a.injectUserInput(ConstTerm('go'));
    expect(queue, isEmpty, reason: 'the link has ended');
  });

  test('a cold call addressed to an earlier incarnation of the receiver is not '
      'appended, and is answered gone, by which the sender learns the new '
      'incarnation', () async {
    final (:a, b: b1, :storeB, :kpB) = await offered();
    await crash(b1);
    final b2 = host('b', playD, storeB, kpB);
    await b2.initialize();
    queue.clear();

    await a.injectUserInput(ConstTerm('ping'));
    await deliverTo('b', b2);
    expect(b2.ctx!.wp.serializerAppendedCount, 0);
    final link = PayloadCodec.decodeLinkPayload(queue.single.payload);
    expect(link.kind, wireMsgKindGone);
    expect(link.name.isSerializer, isTrue);
    await deliverTo('a', a);
    expect(a.ctx!.knownIncarnation('b'), 2);

    // The next cold call is addressed to incarnation 2, and is applied.
    await a.injectUserInput(ConstTerm('ping'));
    expect(PayloadCodec.receiverIncarnationOf(queue.single.payload), 2);
    await deliverTo('b', b2);
    expect(b2.ctx!.wp.serializerAppendedCount, 1);
  });

  // IGLP 0e14c4a, Implementation Notes, "Early messages": "A value addressed
  // to no incarnation, its sender having known none of its receiver, is held
  // as early also at an end lost in a crash."
  test('a value addressed to no incarnation is held as early at an end lost in '
      'a crash', () async {
    final storeB = MemoryAgentStateStore();
    final kpB = generateKeyPair();
    final a = host('a', playA, MemoryAgentStateStore(), generateKeyPair());
    final b1 = host('b', playB, storeB, kpB);
    await a.initialize();
    await b1.initialize();
    expect(PayloadCodec.receiverIncarnationOf(queue.single.payload), 0);
    await deliverTo('b', b1);
    await crash(b1);
    final b2 = host('b', playB, storeB, kpB);
    await b2.initialize();
    await a.injectUserInput(ConstTerm('go'));
    expect(PayloadCodec.receiverIncarnationOf(queue.single.payload), 0);
    await deliverTo('b', b2);
    expect(b2.ctx!.earlyAssignmentCount, 1);
    expect(queue, isEmpty);
  });

  // IGLP 0e14c4a, "Requests and Acknowledgements": traffic "reaches an end the
  // agent lost if it names an earlier incarnation of the agent or is addressed
  // to one", and the agent answers gone(G) to its sender.
  test('a value, a request and an acknowledgement naming an earlier '
      'incarnation of the receiver are answered gone', () async {
    final storeA = MemoryAgentStateStore();
    final kpA = generateKeyPair();
    final a1 = host('a', playA, storeA, kpA);
    await a1.initialize();
    await crash(a1);
    final a2 = host('a', playA, storeA, kpA);
    await a2.initialize();
    queue.clear();
    final w = GlobalName.writer('a', 5);
    final sent = [
      PayloadCodec.createGlobalSendPayload(w, ConstTerm('x'),
          senderIncarnation: 3),
      PayloadCodec.createRequestPayload(rA1, senderIncarnation: 3),
      PayloadCodec.createAckPayload(rA1, senderIncarnation: 3),
    ];
    for (final (i, payload) in sent.indexed) {
      await a2.onMadMessageReceived('b', Uint8List.fromList(payload),
          messageId: 'g$i');
      final link = PayloadCodec.decodeLinkPayload(queue.removeLast().payload);
      expect(link.kind, wireMsgKindGone);
      expect(link.name, i == 0 ? w : rA1);
      expect(link.receiverIncarnation, 3);
    }
    expect(queue, isEmpty);
  });

  test('a serializer message is a repeat only by its (sender, incarnation, '
      'serial): the same serial of another incarnation of the sender is a new '
      'message', () async {
    final a = host('a', playA, MemoryAgentStateStore(), generateKeyPair());
    final b = host('b', playB, MemoryAgentStateStore(), generateKeyPair());
    await a.initialize();
    await b.initialize();
    await a.injectUserInput(ConstTerm('ping'));
    final ping = queue.last;
    expect(PayloadCodec.deserializeValuePayload(ping.payload).serial,
        isNotNull);
    queue.clear();
    final serial = PayloadCodec.deserializeValuePayload(ping.payload).serial!;

    // The ping of incarnation 1 is applied once.
    await b.onMadMessageReceived('a', ping.payload, messageId: 'p1');
    expect(b.ctx!.wp.serializerAppendedCount, 1);
    expect(b.ctx!.wp.serializerHasAppended('a', 1, serial), isTrue);
    await b.onMadMessageReceived('a', ping.payload, messageId: 'p1-again');
    expect(b.ctx!.wp.serializerAppendedCount, 1, reason: 'a repeat');

    // The same message under incarnation 2 of a: another triple, applied.
    final inIncarnation2 = PayloadCodec.withSenderIncarnation(ping.payload, 2);
    await b.onMadMessageReceived('a', inIncarnation2, messageId: 'p2');
    expect(b.ctx!.wp.serializerAppendedCount, 2);
    expect(b.ctx!.wp.serializerHasAppended('a', 2, serial), isTrue);
    expect(b.ctx!.knownIncarnation('a'), 2);

    // The message of incarnation 1 arriving again, after incarnation 2 is known, is
    // dropped, a message of an earlier incarnation of a (IGLP 75e7baa,
    // Definition "madGLP Send Transaction").
    await b.onMadMessageReceived('a', ping.payload, messageId: 'p1-late');
    expect(b.ctx!.wp.serializerAppendedCount, 2);
    expect(b.ctx!.wp.serializerHasAppended('a', 3, serial), isFalse);
  });

  // IGLP 75e7baa, Definition "madGLP Send Transaction": "Agent q drops m, and
  // nothing changes at q, in two cases.  One is p in B_q, q having retired p.
  // The other is that m carries an incarnation below E_q(p), m being a message
  // of an earlier incarnation of p."
  test('a message carrying an incarnation below the one known for its sender is '
      'dropped, nothing changing at the receiver and no gone sent', () async {
    final a = host('a', playA, MemoryAgentStateStore(), generateKeyPair());
    final b = host('b', playB, MemoryAgentStateStore(), generateKeyPair());
    await a.initialize();
    await b.initialize();
    await a.injectUserInput(ConstTerm('ping'));
    final first = queue.last.payload;
    await a.injectUserInput(ConstTerm('ping'));
    final second = queue.last.payload;
    queue.clear();

    // b learns incarnation 2 of a from the first ping, sent again under it.
    await b.onMadMessageReceived(
        'a', PayloadCodec.withSenderIncarnation(first, 2), messageId: 'p2');
    expect(b.ctx!.knownIncarnation('a'), 2);
    expect(b.ctx!.wp.serializerAppendedCount, 1);

    // The second ping, of incarnation 1, a new serial: dropped.
    final serial = PayloadCodec.deserializeValuePayload(second).serial!;
    await b.onMadMessageReceived('a', second, messageId: 'p1');
    expect(b.ctx!.wp.serializerAppendedCount, 1);
    expect(b.ctx!.wp.serializerHasAppended('a', 1, serial), isFalse);
    expect(b.ctx!.knownIncarnation('a'), 2);
    expect(queue, isEmpty, reason: 'a dropped message draws no gone');
  });

  // IGLP 75e7baa, Definition "Retire an Agent" and the paragraph after it.
  test('retiring an agent retires every link end at it and drops every later '
      'message from it, until it is declared a peer again; the retired agents '
      'are saved', () async {
    final storeB = MemoryAgentStateStore();
    final kpB = generateKeyPair();
    final a = host('a', playA, MemoryAgentStateStore(), generateKeyPair());
    final b1 = host('b', playB, storeB, kpB);
    await a.initialize();
    await b1.initialize();
    await deliverTo('b', b1);
    expect(b1.ctx!.wp.findByRemote(rA1), isNotNull);

    final retired = b1.ctx!.retireAgent('a');
    expect(retired, contains(rA1));
    expect(b1.ctx!.wp.findByRemote(rA1), isNull);
    expect(b1.ctx!.hasRetired(rA1), isTrue);
    expect(b1.ctx!.hasRetiredAgent('a'), isTrue);

    // A ping from a is dropped: nothing is appended and no gone is sent.
    final appended = b1.ctx!.wp.serializerAppendedCount;
    await a.injectUserInput(ConstTerm('ping'));
    await deliverTo('b', b1);
    expect(b1.ctx!.wp.serializerAppendedCount, appended);
    expect(queue, isEmpty);

    // Saved and restored, b still holds a among its retired agents.
    expect(await b1.save(), isTrue);
    b1.dispose();
    final b2 = host('b', playB, storeB, kpB);
    await b2.initialize();
    expect(b2.ctx!.hasRetiredAgent('a'), isTrue);

    // Declared a peer again, a is no longer retired: its next ping is
    // applied, and the end retired stays retired.
    b2.ctx!.readmitAgent('a');
    expect(b2.ctx!.hasRetiredAgent('a'), isFalse);
    await a.injectUserInput(ConstTerm('ping'));
    await deliverTo('b', b2);
    expect(b2.ctx!.wp.serializerAppendedCount, appended + 1);
    expect(b2.ctx!.hasRetired(rA1), isTrue);
  });
}
