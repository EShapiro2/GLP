/// when_idle (GLP-Spec appendix-guards.tex at e3a8d52, the time guards):
/// "when_idle suspends while the machine has a Reduce or a Communicate to
/// make, and succeeds when it has none."  The machine's idleness decides it:
/// its goal queue empty, the goal asking having been taken from it, and in
/// madGLP its outbox too (IGLP eadadcd, Implementation Notes, "The when_idle
/// Guard": "a queued outbound message is a Communicate still to make").  A
/// goal that suspends on it is re-tried whenever the machine is idle, one at
/// a time, the one that has waited longest first.
///
/// Fixture: programs/tests/typed/when_idle.glp; the madGLP agents' program
/// is [_mad] below, which each agent runs as its one program, a module file
/// (TGLP, def:program).
@Timeout.none
library;

import 'dart:async';
import 'dart:convert';
import 'dart:io';
import 'dart:typed_data';

import 'package:glp_runtime/engine/glp_engine.dart';
import 'package:glp_runtime/multiagent/agent_runtime.dart';
import 'package:glp_runtime/multiagent/isolate_manager.dart';
import 'package:glp_runtime/multiagent/mad_context.dart';
import 'package:glp_runtime/multiagent/message_queue.dart';
import 'package:glp_runtime/runtime/runtime.dart';
import 'package:glp_runtime/runtime/scheduler.dart' show ExecutionStatus;
import 'package:glp_runtime/runtime/terms.dart' show VarRef;
import 'package:test/test.dart';

import '../multiagent/boot_program.dart';

/// The madGLP agents.  a_init/2 cold-calls b and leaves report/0 waiting on
/// when_idle; c_init/2 cold-calls b and leaves sender/1 waiting on when_idle,
/// which cold-calls b again when it passes, and waiter/1, which waits on
/// sender/1's assignment and then on when_idle.  b_init/2 reads the first
/// message on its network input and sends nothing back.
/// The directory [_madFiles] are written in, for the length of the run.
late Directory _madDir;

/// [_mad] as a module file for each agent, a, b and c, with the agent/2 its
/// AgentRuntime starts it from, every agent's initial goal (GLP-Spec
/// maglp.tex, Definition "Multiagent GLP"; IGLP, Implementation Notes,
/// "Boot": "a deployed agent is spawned by its application with the same
/// initial goal"), calling that agent's a_init/2, b_init/2 or c_init/2.
final Map<String, String> _madFiles = {};

String _agentClause(String id) => '''
exported procedure agent(Channel(Stream(Constant), Stream(Constant))?, Channel(Stream(NetIn(Constant)), Stream(NetMsg(Constant)))?).
agent(ch(_, []), ch(N, Out?)) :- declare(trust(pan, open)), ${id}_init($id, N?, Out).
''';

const String _mad = r'''
Go ::= go.

procedure a_init(Constant?, Stream(NetIn(Constant))?, Stream(NetMsg(Constant))).
a_init(_, _, [msg(b, ping)]) :- report.

procedure report.
report :- when_idle | send_to_user([idle]).

procedure c_init(Constant?, Stream(NetIn(Constant))?, Stream(NetMsg(Constant))).
c_init(_, _, [msg(b, ping) | Out?]) :- sender(X, Out), waiter(X?).

procedure sender(Go, Stream(NetMsg(Constant))).
sender(go, [msg(b, pong)]) :- when_idle | send_to_user([sender]).

procedure waiter(Go?).
waiter(go) :- when_idle | send_to_user([waiter]).

procedure b_init(Constant?, Stream(NetIn(Constant))?, Stream(NetMsg(Constant))).
b_init(_, [msg(_, M) | _], []) :- send_to_user([got(M?)]).
b_init(_, _, []) :- otherwise | true.
''';

/// An agent of [_mad] started at [id]'s init, what it sends to its person and
/// its Sends recorded in [events] in the order they happen --- `out <line>`
/// and `send <destination>` --- and its messages kept in [sent], delivered to
/// no one unless the test delivers them.  No message reaches it from outside.
AgentRuntime _agent(String id, List<String> events,
    List<(String, Uint8List)> sent) {
  final agent = AgentRuntime(
    agentId: id,
    program: _madFiles[id]!,
    rootSelfGlpPath: File('../programs/self.glp').absolute.path,
  );
  agent.onOutput = (line) {
    if (line.startsWith('< ')) events.add('out ${line.substring(2)}');
  };
  agent.onSendMadMessage = (to, payload) async {
    events.add('send $to');
    sent.add((to, Uint8List.fromList(payload)));
  };
  return agent;
}

GlpEngine _engine() {
  final engine =
      GlpEngine(rootSelfGlpPath: File('../programs/self.glp').absolute.path);
  expect(
      engine.loadFile(
          File('../programs/tests/typed/when_idle.glp').absolute.path),
      isTrue);
  return engine;
}

/// The value a binding prints as: `idle` for `Const(idle)`.
String _v(Object? term) =>
    '$term'.replaceAllMapped(RegExp(r'^Const\((.*)\)$'), (m) => m[1]!);

/// Run [goal] with the scheduler's trace on, and the reductions it prints,
/// one line each, in the order of the run.
Future<(ExecutionResult, List<String>)> _traced(
    GlpEngine engine, String goal) async {
  final lines = <String>[];
  engine.debugTrace = true;
  final result = await runZoned(() => engine.runGoal(goal),
      zoneSpecification: ZoneSpecification(
          print: (self, parent, zone, line) => lines.add(line)));
  return (result, lines.where((l) => l.contains(' :- ')).toList());
}

void main() {
  setUpAll(() {
    // The program lies under the root, programs/ (TGLP modules.tex, "Scope
    // construction": "A program lies at or below the root"): its scope then
    // holds the root self.glp, and send_to_net/1 with it, in the check of the
    // linked program as in the module's.  Until
    // 2026-10-03 it was written to the system's temporary directory, outside the
    // root, and the single-file path checked the module alone.
    _madDir = Directory('../programs/tests').createTempSync('glp_when_idle_');
    for (final id in ['a', 'b', 'c']) {
      final file = '${_madDir.path}/agent_$id.glp';
      File(file).writeAsStringSync(_mad + _agentClause(id));
      _madFiles[id] = file;
    }
  });
  tearDownAll(() => _madDir.deleteSync(recursive: true));

  group('when_idle succeeds only when the machine has no Reduce to make', () {
    test('m/1 reduces after every other goal of its conjunction', () async {
      final r =
          await _engine().runGoal('m(X), count(1000, Z), probe(X?, Z?, O)');
      expect(r.status, ExecutionStatus.succeeded, reason: '${r.error}');
      expect(_v(r.bindings['X']), 'idle');
      expect(_v(r.bindings['Z']), '0');
      // probe/3, woken by X, finds count/2 at rest.
      expect(_v(r.bindings['O']), 'after');
    });

    test('the control: the same clause without the guard reduces at once',
        () async {
      final r =
          await _engine().runGoal('n(X), count(1000, Z), probe(X?, Z?, O)');
      expect(r.status, ExecutionStatus.succeeded, reason: '${r.error}');
      expect(_v(r.bindings['O']), 'before');
    });

    test('in the order of the run, m/1 is reduced after the last count/2',
        () async {
      final (r, reductions) =
          await _traced(_engine(), 'm(X), count(1000, Z), probe(X?, Z?, O)');
      expect(r.status, ExecutionStatus.succeeded, reason: '${r.error}');
      final counts = [
        for (var i = 0; i < reductions.length; i++)
          if (reductions[i].startsWith('count(')) i
      ];
      final ms = [
        for (var i = 0; i < reductions.length; i++)
          if (reductions[i].startsWith('m(')) i
      ];
      final probes = [
        for (var i = 0; i < reductions.length; i++)
          if (reductions[i].startsWith('probe(')) i
      ];
      expect(counts, hasLength(1001), reason: reductions.join('\n'));
      expect(ms, hasLength(1), reason: reductions.join('\n'));
      expect(probes, hasLength(1), reason: reductions.join('\n'));
      expect(ms.single, greaterThan(counts.last));
      expect(probes.single, greaterThan(ms.single));
    });

    test('alone in the machine, it succeeds at once', () async {
      final r = await _engine().runGoal('m(X)');
      expect(r.status, ExecutionStatus.succeeded, reason: '${r.error}');
      expect(_v(r.bindings['X']), 'idle');
    });

    test('placed after the work, it still waits for the work to rest',
        () async {
      final r =
          await _engine().runGoal('probe(X?, Z?, O), count(1000, Z), m(X)');
      expect(r.status, ExecutionStatus.succeeded, reason: '${r.error}');
      expect(_v(r.bindings['O']), 'after');
    });

    test('a goal with a later clause: alone, the clause of when_idle reduces '
        'it; with work beside it when_idle suspends, and the later clause does',
        () async {
      final alone = await _engine().runGoal('first(O)');
      expect(_v(alone.bindings['O']), 'idle', reason: '${alone.error}');
      final busy = await _engine().runGoal('first(O), count(1000, Z)');
      expect(_v(busy.bindings['O']), 'busy', reason: '${busy.error}');
    });

    // The GLP paper, appendix-guards.tex, d50e65e: "when_idle succeeds when
    // the machine has no Communicate to make, and no clause without when_idle
    // can reduce another goal of the machine; it suspends until then."
    test('of two goals with a later clause, the second clause reduces one',
        () async {
      final r = await _engine().runGoal('first(O), first(P)');
      expect(r.status, ExecutionStatus.succeeded, reason: '${r.error}');
      expect({_v(r.bindings['O']), _v(r.bindings['P'])}, {'busy', 'idle'});
    });

    test('two goals with only a clause of when_idle do not hold each other',
        () async {
      final r = await _engine().runGoal('m(X), m(Y)');
      expect(r.status, ExecutionStatus.succeeded, reason: '${r.error}');
      expect(_v(r.bindings['X']), 'idle');
      expect(_v(r.bindings['Y']), 'idle');
    });

    test('a goal whose wait has ended can be reduced, also before its timer '
        'is applied', () async {
      // setter/1 sets the clock to the time late/2 waits for.  Until
      // 2026-12-31 settled/2 was reduced first (before).
      final r = await _engine().runGoal('late(947000000000000, S), '
          'setter(947000000000000), settled(S?, O)');
      expect(r.status, ExecutionStatus.succeeded, reason: '${r.error}');
      expect(_v(r.bindings['O']), 'after');
    });

    test('a goal whose wait has not ended cannot', () async {
      final r = await _engine().runGoal('nap(300, S), settled(S?, O)');
      expect(r.status, ExecutionStatus.succeeded, reason: '${r.error}');
      expect(_v(r.bindings['O']), 'before');
    });

    test('a goal whose widowed_writer/1 now succeeds can be reduced',
        () async {
      // held/1 has the only occurrence of X?.  Until 2026-12-31 settled/2 was
      // reduced first (before), and first/1 by its first clause (idle).
      final r = await _engine()
          .runGoal('watch(X, S), held(X?), settled(S?, O)');
      expect(r.status, ExecutionStatus.succeeded, reason: '${r.error}');
      expect(_v(r.bindings['O']), 'after');
      final f = await _engine().runGoal('watch(X, S), held(X?), first(O)');
      expect(_v(f.bindings['O']), 'busy', reason: '${f.error}');
    });

    test('a goal whose widowed_writer/1 suspends cannot', () async {
      // probe/3 has X? and waits for it: nothing widows X.
      final r = await _engine()
          .runGoal('watch(X, S), probe(X?, Z?, P), settled(S?, O)');
      expect(r.status, ExecutionStatus.suspended, reason: '${r.error}');
      expect(_v(r.bindings['O']), 'before');
    });

    test('a goal suspended on a reader has no Reduce to make', () async {
      // probe/3 waits on X, and Z is never assigned: the queue empties with
      // probe/3 suspended, m/1 is re-tried and assigns X, and probe/3 finds
      // Z unassigned.
      final r = await _engine().runGoal('m(X), probe(X?, Z?, O)');
      expect(r.status, ExecutionStatus.succeeded, reason: '${r.error}');
      expect(_v(r.bindings['X']), 'idle');
      expect(_v(r.bindings['O']), 'before');
    });
  });

  // The GLP paper, appendix-term-matching.tex, d50e65e, and Definition Writers
  // and Readers Substitutions at a7a074d: a reader occurs again where a guard
  // implies that it is ground.
  group('a head with a repeated reader under ground/1', () {
    test('p(X, X?, X?) and q(X, f(X?, X?)) assign the value', () async {
      final p = await _engine().runGoal('p(5, Y, Z)');
      expect(p.status, ExecutionStatus.succeeded, reason: '${p.error}');
      expect(_v(p.bindings['Y']), '5');
      expect(_v(p.bindings['Z']), '5');
      final q = await _engine().runGoal('q(5, Z), same(Z?, S)');
      expect(q.status, ExecutionStatus.succeeded, reason: '${q.error}');
      expect(_v(q.bindings['S']), '5');
    });

    test('and wait for it, assigning nothing before', () async {
      final late = await _engine().runGoal('p(A?, Y, Z), count(3, A)');
      expect(late.status, ExecutionStatus.succeeded, reason: '${late.error}');
      expect(_v(late.bindings['Y']), '0');
      expect(_v(late.bindings['Z']), '0');
      final never = await _engine().runGoal('p(A?, Y, Z), q(B?, F)');
      expect(never.status, ExecutionStatus.suspended);
      for (final v in ['Y', 'Z', 'F']) {
        expect(never.bindings[v], anyOf(isNull, isA<VarRef>()), reason: v);
      }
    });
  });

  group('two goals waiting on when_idle', () {
    test('are re-tried one at a time, the one that waited longest first',
        () async {
      // m/1 and later/2 both wait.  Re-tried first, m/1 assigns X; later/2 is
      // re-tried only when the queue empties again, and finds X assigned.
      // Were both put back at once, m/1 would find later/2 in the queue and
      // wait again, and later/2 would find X unassigned.
      final r = await _engine().runGoal('m(X), later(X?, O), count(10, W)');
      expect(r.status, ExecutionStatus.succeeded, reason: '${r.error}');
      expect(_v(r.bindings['X']), 'idle');
      expect(_v(r.bindings['W']), '0');
      expect(_v(r.bindings['O']), 'after');
    });
  });

  group('in madGLP, a queued outbound message is a Communicate still to make',
      () {
    test(
        'a goal waiting on it does not pass while a message is in the '
        'outbox, and passes after the Sends with no message arriving',
        () async {
      // One event, a's start: the drain leaves report/0 waiting with the
      // cold call to b in the outbox, the flush sends it, and the drain after
      // the flush re-tries report/0, which passes.  Nothing reaches a.  It
      // passed before the flush when the queue alone decided, and after a's
      // next incoming message when nothing re-drained after the flush.
      final events = <String>[];
      final sent = <(String, Uint8List)>[];
      await _agent('a', events, sent).initialize();
      expect(events, ['send b', 'out idle']);

      // The message a sent is b's, and b reads it.
      final bEvents = <String>[];
      final b = _agent('b', bEvents, <(String, Uint8List)>[]);
      await b.initialize();
      expect(sent.map((s) => s.$1), ['b']);
      await b.onMadMessageReceived('a', sent.single.$2);
      expect(bEvents, ['out got(ping)']);
    });

    test(
        'goals waiting on it are re-tried one at a time, each after the '
        'messages before it are sent', () async {
      // sender/1 passes after the cold call is sent, and cold-calls b
      // again; waiter/1, woken by its assignment, waits on when_idle until
      // that second message is sent too, the same event's third drain.
      final events = <String>[];
      final sent = <(String, Uint8List)>[];
      await _agent('c', events, sent).initialize();
      expect(events, ['send b', 'out sender', 'send b', 'out waiter']);
    });

    test(
        'a held message is no Communicate to make: Send is not enabled for '
        'it until authorise_link/2 releases it', () {
      // IGLP, Definition madGLP Send: "enabled when (m, q) ∈ M_p is unsent
      // and not held".
      final rt = GlpRuntime();
      final ctx = MadContext(agentId: 'a', runtime: rt);
      rt.madContext = ctx;
      expect(rt.isIdle, isTrue);
      final held = OutboundMessage(
          destination: 'b',
          type: MessageType.assignment,
          payload: const [1],
          held: true);
      ctx.mp.add(held);
      expect(rt.isIdle, isTrue);
      ctx.mp.add(OutboundMessage(
          destination: 'b', type: MessageType.assignment, payload: const [2]));
      expect(rt.isIdle, isFalse);
      expect(ctx.mp.poll('b')!.payload, [2]);
      expect(rt.isIdle, isTrue);
      held.held = false; // released
      expect(rt.isIdle, isFalse);
    });

    test('in an agent isolate too: the goal passes after the Sends',
        () async {
      // a's start is the only event a has: b sends nothing back.
      // The boot carries its clause and its persons, and the agents' program
      // is a program directory (TGLP 6ce148a, "Entry and the absence of a
      // boot module").
      final config = bootWithProgram(
          'procedure boot.\nboot :- agent(ch(_?, _), ch(_?, _))@a, say(a, ch(_?, _))@a, agent(ch(_?, _), ch(_?, _))@b, say(b, ch(_?, _))@b.\nexported procedure say(Constant?, Channel(Stream(Constant), Stream(Constant))?).\nsay(P, ch(_, [P?])).\n',
          'exported procedure agent(Channel(Stream(Constant), Stream(Constant))?, Channel(Stream(NetIn(Constant)), Stream(NetMsg(Constant)))?).\nagent(ch(In, []), ch(N, Out?)) :- declare(trust(pan, open)), start(In?, N?, Out).\nprocedure start(Stream(Constant)?, Stream(NetIn(Constant))?, Stream(NetMsg(Constant))).\nstart([a | _], N, Out?) :- a_init(a, N?, Out).\nstart([b | _], N, Out?) :- b_init(b, N?, Out).\nstart(_, _, []) :- otherwise | true.\n$_mad');
      final manager = IsolateManager();
      try {
        await manager.boot(config);
        manager.start();
        await manager.settle();
        expect(manager.outputOf('a'), ['idle']);
        expect(manager.outputOf('b'), ['got(ping)']);
      } finally {
        await manager.shutdown();
      }
    }, timeout: Timeout.none);
  });

  group("the REPL's madGLP mode performs its Sends", () {
    // GLP #3 Cowork, 2026-10-02 08:40 UTC, H: the REPL's :mad mode made no
    // Sends, so a goal there waiting on when_idle waited for as long as a
    // message sat in the outbox, which was for good.  Fixture:
    // programs/tests/mad_repl_when_idle.glp, whose agent/2 cold-calls b and
    // leaves idle/1 waiting on when_idle.
    final fixture =
        File('../programs/tests/mad_repl_when_idle.glp').absolute.path;

    /// An engine in madGLP mode as agent a, the outbox wired to [channel] if
    /// one is given, with the fixture loaded.
    GlpEngine madEngine(void Function(String destination)? channel) {
      final engine = GlpEngine(
          rootSelfGlpPath: File('../programs/self.glp').absolute.path);
      engine.enableMadGLP(agentId: 'a');
      if (channel != null) {
        engine.madContext!.onMessageReady = (to, message) => channel(to);
      }
      expect(engine.loadFile(fixture), isTrue);
      return engine;
    }

    test(
        "a goal's run ends with the Sends, and the goal waiting on when_idle "
        'passes after them', () async {
      final sent = <String>[];
      final engine = madEngine(sent.add);
      final r = await engine.runGoal('agent(ch([], X), ch([], Out))');
      expect(r.status, ExecutionStatus.succeeded, reason: '${r.error}');
      expect('${r.bindings['X']}', '.(Const(idle),Const([]))');
      expect(sent, ['b']);
      expect(engine.madContext!.mp.isEmpty, isTrue);
    });

    test('with no channel to send on, the message stays and the goal waits',
        () async {
      final engine = madEngine(null);
      final r = await engine.runGoal('agent(ch([], X), ch([], Out))');
      expect(r.status, ExecutionStatus.suspended);
      expect(r.bindings['X'], isNull);
      expect(engine.madContext!.mp.hasSendable, isTrue);
    });

    test(
        'the REPL itself: :mad wires the outbox to its channel, where the '
        'message reaches no router and is reported, and then the goal passes',
        () async {
      final repl = await Process.start(
          Platform.resolvedExecutable, ['bin/glp_repl.dart']);
      repl.stdin.write(':mad a\n$fixture\nagent(ch([], X), ch([], Out)).\n:quit\n');
      await repl.stdin.close();
      final err = repl.stderr.transform(utf8.decoder).join();
      final out = await repl.stdout.transform(utf8.decoder).join();
      await repl.exitCode;
      final dropped =
          out.indexOf('[MAD a] message to b dropped: no router in the REPL');
      expect(dropped, isNonNegative, reason: '$out\n${await err}');
      expect(out.indexOf('X = [idle]'), greaterThan(dropped), reason: out);
      expect(out, contains('→ succeeds'));
    }, timeout: Timeout.none);
  });

  group('the declaration', () {
    test('when_idle takes no argument: when_idle/1 is not declared', () {
      final engine =
          GlpEngine(rootSelfGlpPath: File('../programs/self.glp').absolute.path);
      expect(
          () => engine.loadSource('''
procedure w(Integer).
w(X?) :- when_idle(1) | X = 1.
'''),
          throwsA(predicate(
              (e) => '$e'.contains('Undefined procedure: when_idle/1'))));
    });
  });
}
