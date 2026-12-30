/// An agent's run (IGLP, Implementation Notes, "Event-driven execution"): "On
/// each event the agent binds what the event delivers, reduces until quiescent
/// ... and then performs its Sends", and it "yields to the host event loop, so
/// timers, I/O, and the UI stay live".  So a run takes as many goals as it
/// needs; the host has its turns in it; the agent's other events wait for its
/// end; and the host may save the agent, or end it, in it.  Until 2026-12-30 a
/// run stopped after 200,000 goals with its state half done, and the host had
/// no turn before that.
library;

import 'dart:async';
import 'dart:io';

import 'package:glp_runtime/multiagent/agent_runtime.dart';
import 'package:glp_runtime/multiagent/agent_state_store.dart';
import 'package:glp_runtime/multiagent/isolate_manager.dart';
import 'package:glp_runtime/multiagent/simulation_network.dart'
    show generateKeyPair;
import 'package:glp_runtime/runtime/terms.dart' show ConstTerm, Term;
import 'package:test/test.dart';

import 'boot_program.dart';

/// An agent that runs the goal [work] at its start and echoes its person.
String _program(String work) => '''
exported procedure agent(Channel(Stream(Constant), Stream(Constant))?, Channel(Stream(NetMsg(Constant)), Stream(NetMsg(Constant)))?).
agent(ch(In, []), ch(_, [])) :- $work, echo(In?).

procedure echo(Stream(Constant)?).
echo([X|Xs]) :- send_to_user([X?]), echo(Xs?).
echo([]).

procedure tick.
tick.

procedure count(Integer?).
count(N) :- N? > 0 | tick, M := N? - 1, count(M?).
count(0) :- send_to_user([done]).

procedure forever.
forever :- tick, forever.
''';

void main() {
  late Directory dir;
  late String root, counting, endless;

  setUpAll(() {
    // Under the root, programs/, so that its scope holds the root self.glp.
    dir = Directory('../programs/tests').createTempSync('glp_agent_run_');
    root = File('../programs/self.glp').absolute.path;
    counting = '${dir.path}/counting.glp';
    File(counting).writeAsStringSync(_program('count(150000)'));
    endless = '${dir.path}/endless.glp';
    File(endless).writeAsStringSync(_program('forever'));
  });
  tearDownAll(() => dir.deleteSync(recursive: true));

  final keys = generateKeyPair();

  /// An agent of [program] over [store], and what it tells its person.
  (AgentRuntime, List<Object?>) host(String program,
      [MemoryAgentStateStore? store]) {
    final told = <Object?>[];
    final agent = AgentRuntime(
        agentId: 'alice',
        program: program,
        rootSelfGlpPath: root,
        keyPair: keys,
        stateStore: store);
    agent.onUserOutput = (Term t) => told.add((t as ConstTerm).value);
    return (agent, told);
  }

  /// The host's next turn after [agent] has begun its run.
  Future<void> inRun(AgentRuntime agent) async {
    while (agent.runtime == null || agent.runtime!.gq.length == 0) {
      await Future<void>.delayed(const Duration(milliseconds: 1));
    }
  }

  test('of more than 200,000 goals ends, and the host has its turns in it',
      () async {
    final (agent, told) = host(counting);
    var turns = 0;
    final timer = Timer.periodic(const Duration(milliseconds: 5), (_) {
      if (agent.runtime != null && told.isEmpty) turns++;
    });
    await agent.initialize();
    timer.cancel();
    expect(told, ['done']);
    expect(agent.goalCount, greaterThan(200000));
    expect(turns, greaterThan(3));
    agent.dispose();
  });

  test('ends before the agent takes the act its person made in it', () async {
    final (agent, told) = host(counting);
    final start = agent.initialize();
    await inRun(agent);
    expect(told, isEmpty);
    final act = agent.injectUserInput(ConstTerm('hello'));
    await start;
    await act;
    expect(told, ['done', 'hello']);
    agent.dispose();
  });

  test('is saved in the middle, and goes on when the agent resumes', () async {
    final store = MemoryAgentStateStore();
    final (agent, told) = host(counting, store);
    final start = agent.initialize();
    await inRun(agent);
    expect(await agent.save(), isTrue);
    expect(agent.suspended, isTrue);
    final goals = agent.runtime!.gq.length;
    expect(goals, greaterThan(0), reason: 'the run is not at its end');
    await Future<void>.delayed(const Duration(milliseconds: 50));
    expect(agent.runtime!.gq.length, goals, reason: 'it stands');
    expect(told, isEmpty);
    await agent.resume();
    await start;
    expect(told, ['done']);
    agent.dispose();
  });

  test('is saved in the middle, and goes on when the agent is restarted',
      () async {
    final store = MemoryAgentStateStore();
    final (first, toldFirst) = host(counting, store);
    final start = first.initialize();
    await inRun(first);
    expect(await first.save(), isTrue);
    first.dispose();
    await start;
    expect(toldFirst, isEmpty);

    final (second, told) = host(counting, store);
    await second.initialize();
    // The restart asks the program for its screen again, by the act refresh.
    expect(told, ['done', 'refresh']);
    await second.injectUserInput(ConstTerm('hello'));
    expect(told, ['done', 'refresh', 'hello']);
    second.dispose();
  });

  test('that never quiesces ends with the agent', () async {
    final (agent, told) = host(endless);
    final start = agent.initialize();
    await inRun(agent);
    await Future<void>.delayed(const Duration(milliseconds: 100));
    agent.dispose();
    await start;
    expect(told, isEmpty);
  });

  test('of more than a million goals ends at an agent of the simulation',
      () async {
    final manager = IsolateManager();
    addTearDown(manager.shutdown);
    await manager.boot(bootWithProgram(
        'procedure boot.\nboot :- agent(ch(_?, _), ch(_?, _))@alice.\n',
        _program('count(400000)')));
    manager.start();
    await manager.settle();
    expect(manager.faults, isEmpty);
    expect(manager.outputOf('alice'), ['done']);
  }, timeout: const Timeout(Duration(minutes: 2)));
}
