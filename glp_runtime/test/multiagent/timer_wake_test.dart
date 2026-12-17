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
@Timeout.none
library;

import 'dart:async';
import 'dart:io';

import 'package:glp_runtime/multiagent/agent_runtime.dart';
import 'package:glp_runtime/multiagent/isolate_manager.dart';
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
      // The horizon is 60 s from the start; near's timer, 200 ms, falls well
      // inside it, and far's, 600 s, well outside, as a recurring renewal's
      // later timers do: the boot settles once near's has fired and its work
      // is done, and far's is never waited for.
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
}
