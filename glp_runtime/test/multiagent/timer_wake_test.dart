/// A fired timer wakes its agent (GLP Task 5a, 2026-12-17): a goal that waits
/// on wait/1 or wait_until/1 in an agent that is otherwise idle is run when
/// its timer fires, with no other event, in the simulation's isolates
/// ([IsolateManager]) and in the host of one agent ([AgentRuntime], the phone
/// and the web app).  The fired timer is an event of the agent's own, its
/// cycle applying the firing, reducing and performing the Sends, as a
/// delivered message's does (IGLP, Implementation Notes, "Event-driven
/// execution", which lists the start, a delivered message, the person's act
/// and a place event; a fired timer is one more, a point for the paper's
/// owner).  Until 2026-12-17 the firing woke the goal and nothing ran it: the
/// goal waited in the queue for the agent's next event, and a boot settled
/// with it unrun.
///
/// Each wake test waits on the line the woken goal sends its person, through
/// a Completer the output callback completes, with no timeout: no clock
/// decides it.  The settle test names its horizon, as a play that depends on
/// timers does ([IsolateManager.settle]), its timers falling well inside and
/// well outside it.
///
/// A restart re-arms the timer of every restored goal that waits on one (GLP
/// Task 5a, requirement 5, Dan, 2026-12-17): from its deadline T, firing at
/// once where the agent's clock is at or past T at the restart, and
/// otherwise armed for the time left, T minus now; a wait whose timer fired
/// and whose firing was not yet applied when the state was saved, the app
/// suspended, is due, and fires at once.  Until 2026-12-17 a restored goal
/// waited on its timer's reader for ever.
@Timeout.none
library;

import 'dart:async';
import 'dart:io';
import 'dart:typed_data';

import 'package:glp_runtime/multiagent/agent_runtime.dart';
import 'package:glp_runtime/multiagent/agent_state_store.dart';
import 'package:glp_runtime/multiagent/glp_network.dart' show PubKey;
import 'package:glp_runtime/multiagent/isolate_manager.dart';
import 'package:glp_runtime/multiagent/simulation_network.dart'
    show generateKeyPair;
import 'package:glp_runtime/runtime/saved_state.dart' show savedStateVersion;
import 'package:glp_runtime/runtime/terms.dart' show ConstTerm, Term;
import 'package:test/test.dart';

import 'boot_program.dart';

/// The program of one agent that, for each (ms, line) of [waits], waits ms
/// milliseconds by wait/1 and then tells its person line: no message, no
/// peer and no act of the person reach it.
String _waits(List<(int, String)> waits) => '''
exported procedure agent(Channel(Stream(Constant), Stream(Constant))?, Channel(Stream(NetMsg(Constant)), Stream(NetMsg(Constant)))?).
agent(ch(_, []), ch(_, [])) :- ${[for (final (ms, line) in waits) 'after($ms, $line)'].join(', ')}.

procedure after(Integer?, Constant?).
after(D, X) :- wait(D?) | send_to_user([X?]).
''';

const _aliceAlone = '''
procedure boot.
boot :- agent(ch(_?, _), ch(_?, _))@alice.
''';

void main() {
  group('IsolateManager: a fired timer wakes its agent', () {
    late IsolateManager manager;

    setUp(() {
      manager = IsolateManager();
    });

    tearDown(() async {
      await manager.shutdown();
    });

    test('an agent alone, its goal waiting on a timer, acts when the timer '
        'fires, with no other event', () async {
      final config = bootWithProgram(_aliceAlone, _waits([(200, 'fired')]));
      final fired = Completer<void>();
      manager.onOutput = (agent, line) {
        if (agent == 'alice' && line == 'fired' && !fired.isCompleted) {
          fired.complete();
        }
      };
      await manager.boot(config);
      manager.start();
      await fired.future;
      // The firing was a unit of work the manager counted and the agent
      // finished: the boot settles, and nothing faulted.
      await manager.settle();
      expect(manager.faults, isEmpty);
      expect(manager.outputOf('alice'), ['fired']);
    }, timeout: Timeout.none);

    test('settle with a horizon waits for a timer due within it, and not for '
        'one due beyond it', () async {
      // The horizon is 60 s from the settle call, made as soon as the agents
      // are started; near's timer, 200 ms, falls well inside it, and far's,
      // 600 s, well outside, as a recurring renewal's later timers do: the
      // boot settles once near's has fired and its work is done, and far's
      // is never waited for.
      final config = bootWithProgram(
          _aliceAlone, _waits([(200, 'near'), (600000, 'far')]));
      await manager.boot(config);
      manager.start();
      await manager.settle(timers: const Duration(seconds: 60));
      expect(manager.faults, isEmpty);
      expect(manager.outputOf('alice'), ['near']);
    }, timeout: Timeout.none);
  });

  group('AgentRuntime: a fired timer wakes its agent', () {
    late Directory dir;
    late String program;

    setUpAll(() {
      // Under the root, programs/, so that its scope holds the root self.glp
      // (agent_runtime_test.dart, setUpAll).
      dir = Directory('../programs/tests').createTempSync('glp_timer_wake_');
      program = '${dir.path}/waits.glp';
      File(program).writeAsStringSync(_waits([(200, 'fired')]));
    });
    tearDownAll(() => dir.deleteSync(recursive: true));

    test('an agent whose goal waits on a timer acts when the timer fires, '
        'with no other event', () async {
      final agent = AgentRuntime(
        agentId: 'alice',
        program: program,
        rootSelfGlpPath: rootSelfGlp,
      );
      final fired = Completer<void>();
      final told = <Term>[];
      agent.onUserOutput = (term) {
        told.add(term);
        if (term is ConstTerm && term.value == 'fired' && !fired.isCompleted) {
          fired.complete();
        }
      };
      await agent.initialize();
      await fired.future;
      expect([for (final t in told) (t as ConstTerm).value], ['fired']);
      agent.dispose();
    }, timeout: Timeout.none);
  });

  group('AgentRuntime: a restart re-arms the timer a restored goal waits on',
      () {
    late Directory dir;
    late String root;
    final programs = <int, String>{};

    setUpAll(() {
      // Under the root, programs/, as agent_restart_test.dart's.
      dir = Directory('../programs/tests').createTempSync('glp_timer_rearm_');
      root = File('../programs/self.glp').absolute.path;
    });
    tearDownAll(() => dir.deleteSync(recursive: true));

    /// The program of an agent that, at its start, tells its person
    /// armed(T), T being [ms] milliseconds on, waits until T by wait_until/1,
    /// and then tells its person fired(T2), T2 the time it runs: one file per
    /// [ms], so that the agent restarted runs the code it was saved under.
    String program(int ms) => programs.putIfAbsent(ms, () {
          final path = '${dir.path}/rearm_$ms.glp';
          File(path).writeAsStringSync('''
exported procedure agent(Channel(Stream(Constant), Stream(Constant))?, Channel(Stream(NetMsg(Constant)), Stream(NetMsg(Constant)))?).
agent(ch(_, []), ch(_, [])) :- now(T), arm(T?).

procedure arm(Integer?).
arm(T) :- integer(T?) | T1 := T? + $ms, armed(T1?).
procedure armed(Integer?).
armed(T) :- integer(T?) | send_to_user([armed(T?)]), waiter(T?).

procedure waiter(Integer?).
waiter(T) :- wait_until(T?) | now(T2), send_to_user([fired(T2?)]).
''');
          return path;
        });

    /// alice over [store] under [kp], running [path], with the times she
    /// tells her person: the deadline she arms, and the time her waiter runs.
    ({AgentRuntime agent, Future<int> armed, Future<int> fired}) host(
        String path,
        MemoryAgentStateStore store,
        ({PubKey pub, Uint8List priv}) kp) {
      final agent = AgentRuntime(
        agentId: 'alice',
        program: path,
        rootSelfGlpPath: root,
        keyPair: kp,
        stateStore: store,
      );
      final armed = Completer<int>();
      final fired = Completer<int>();
      agent.onOutput = (line) {
        final m = RegExp(r'^< (armed|fired)\((-?[0-9]+)\)$').firstMatch(line);
        if (m == null) return;
        final told = m[1] == 'armed' ? armed : fired;
        if (!told.isCompleted) told.complete(int.parse(m[2]!));
      };
      return (agent: agent, armed: armed.future, fired: fired.future);
    }

    test('restarted before the deadline, the goal acts when the time left '
        'has passed, and not at once', () async {
      // The deadline is 10 s on: the save, the termination and the restart
      // fall well before it.
      final store = MemoryAgentStateStore();
      final kp = generateKeyPair();
      final first = host(program(10000), store, kp);
      await first.agent.initialize();
      final deadline = await first.armed;
      expect(await first.agent.save(), isTrue);
      first.agent.dispose();

      final second = host(program(10000), store, kp);
      await second.agent.initialize();
      final restartedAt = DateTime.now().millisecondsSinceEpoch;
      expect(restartedAt, lessThan(deadline),
          reason: 'the case under test: the restart comes before the deadline');
      final ran = await second.fired;
      expect(ran, greaterThanOrEqualTo(deadline),
          reason: 'the timer is armed for the time left, T minus now: the '
              'goal does not act before its deadline');
      second.agent.dispose();
    }, timeout: Timeout.none);

    test('restarted after the deadline, the timer fires at once, and the goal '
        'acts', () async {
      final store = MemoryAgentStateStore();
      final kp = generateKeyPair();
      final first = host(program(200), store, kp);
      await first.agent.initialize();
      final deadline = await first.armed;
      expect(await first.agent.save(), isTrue);
      first.agent.dispose();

      // The restart comes after the deadline: this waits for the clock to
      // pass it, and decides nothing.
      while (DateTime.now().millisecondsSinceEpoch <= deadline) {
        await Future<void>.delayed(const Duration(milliseconds: 20));
      }
      final second = host(program(200), store, kp);
      await second.agent.initialize();
      final ran = await second.fired;
      expect(ran, greaterThanOrEqualTo(deadline));
      second.agent.dispose();
    }, timeout: Timeout.none);

    test('a wait whose timer fired while the app was suspended, the firing '
        'not yet applied when the state was saved again, is due: the restart '
        'fires it at once', () async {
      // The deadline is 1 s on, after the first save.  The firing finds the
      // app suspended and waits for the resumption; a second save, at a
      // second announcement of termination, holds the wait with its timer
      // fired and its deadline cleared ([GlpRuntime.waitTimerFired]).
      final store = MemoryAgentStateStore();
      final kp = generateKeyPair();
      final first = host(program(1000), store, kp);
      await first.agent.initialize();
      final deadline = await first.armed;
      final fired = Completer<bool>();
      final sink = first.agent.runtime!.waitFiredSink!;
      first.agent.runtime!.waitFiredSink = (apply) {
        if (!fired.isCompleted) fired.complete(first.agent.suspended);
        sink(apply);
      };
      expect(await first.agent.save(), isTrue);
      expect(await fired.future, isTrue,
          reason: 'the case under test: the timer fires while the app is '
              'suspended');
      expect(await first.agent.save(), isTrue);
      expect(store.saves, 2);
      first.agent.dispose();

      final second = host(program(1000), store, kp);
      await second.agent.initialize();
      final ran = await second.fired;
      expect(ran, greaterThanOrEqualTo(deadline));
      second.agent.dispose();
    }, timeout: Timeout.none);

    test('a state of version 9, which kept no deadline, is read, and its wait '
        'is due at the restart', () async {
      // The version-9 bytes are the saved ones with the deadline taken out:
      // the byte that says there is one, and the deadline, the last of them
      // in the state, where the waits are written.  The agent has no message and
      // no link, which later versions write otherwise.
      final store = MemoryAgentStateStore();
      final kp = generateKeyPair();
      final first = host(program(600000), store, kp);
      await first.agent.initialize();
      final deadline = await first.armed;
      expect(await first.agent.save(), isTrue);
      first.agent.dispose();

      final saved = (await store.load())!;
      final kept = [1];
      for (var z = deadline << 1;; z >>= 7) {
        if (z < 0x80) {
          kept.add(z);
          break;
        }
        kept.add((z & 0x7F) | 0x80);
      }
      var at = saved.length - kept.length;
      while (at >= 0 &&
          !Iterable<int>.generate(kept.length)
              .every((i) => saved[at + i] == kept[i])) {
        at--;
      }
      expect(at, greaterThan(0), reason: 'the state keeps the deadline');
      final older = Uint8List.fromList(
          [...saved.take(at), ...saved.skip(at + kept.length)]);
      expect(older[4], savedStateVersion);
      older[4] = 9;
      await store.save(older);

      final second = host(program(600000), store, kp);
      var armedAgain = false;
      unawaited(second.armed.then((_) => armedAgain = true));
      await second.agent.initialize();
      expect(await second.fired, lessThan(deadline));
      expect(armedAgain, isFalse,
          reason: 'the state was read: the agent did not start afresh');
      second.agent.dispose();
    }, timeout: Timeout.none);
  });
}
