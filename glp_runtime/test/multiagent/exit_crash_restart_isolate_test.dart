/// The harness's graceful exit, crash and restart of an agent, under the
/// isolate simulation, the path of the REPL's `:boot`.
///
/// IGLP eb40e65, Implementation Notes, "Simulation realisation": "The
/// harness ends an agent's isolate by a graceful exit, saving its local state
/// in a store it keeps for the agent as Persistence specifies, or by a crash
/// (Definition Graceful Exit, Crash), and restarts the agent from that store
/// (Definitions Restart and Restart after a Crash).  A message to an agent
/// whose isolate has ended waits in the router's queue until the restart."
/// Definition "Restart": the local state at the restart after a graceful exit
/// is the local state at the exit.  Definition "Restart after a Crash": it
/// is the initial local state, in the next incarnation.  "Persistence",
/// Restart: the runtime declares to the new layer again every declaration
/// the saved state holds; What is saved: the compiled program the agent
/// runs, which a restart after a graceful exit runs, compiling nothing (GLP
/// T20, 2026-12-05).  And the sentence GLP T20 added on 2026-12-05, sent for
/// Udi's approval: "Ending an agent's isolate disconnects it from its peers,
/// as cutting its adjacency and removing its pairs from the WAN relation
/// would, and its restart connects it again."
///
/// Alice counts the pokes that reach her, telling her person each count,
/// and says `up` when she boots.  Carol, dave and erin each poke her once at
/// their start, each pair held by the harness until its phase, so each poke
/// reaches her in a phase the harness has settled.  Alice and bob are a pair
/// of the WAN relation, and bob tells his person what his reachable
/// declaration is given; carol, adjacent to alice and open as she is, tells
/// hers what her nearby declaration is given.
@Timeout.none
library;

import 'dart:io';

import 'package:test/test.dart';
import 'package:glp_runtime/multiagent/isolate_manager.dart';

import 'boot_program.dart';

const _boot = '''
procedure boot.
boot :- agent(ch(_?, _), ch(_?, _))@alice, say(alice, ch(_?, _))@alice, agent(ch(_?, _), ch(_?, _))@bob, say(bob, ch(_?, _))@bob, agent(ch(_?, _), ch(_?, _))@carol, say(carol, ch(_?, _))@carol, agent(ch(_?, _), ch(_?, _))@dave, say(dave, ch(_?, _))@dave, agent(ch(_?, _), ch(_?, _))@erin, say(erin, ch(_?, _))@erin.
exported procedure say(Constant?, Channel(Stream(Constant), Stream(Constant))?).
say(P, ch(_, [P?])).
''';

const _program = '''
RsMsg ::= poke.

exported procedure agent(Channel(Stream(Constant), Stream(Constant))?, Channel(Stream(NetIn(RsMsg)), Stream(NetMsg(RsMsg)))?).
agent(ch(In, []), ch(N, Out?)) :- start(In?, N?, Out).

procedure start(Stream(Constant)?, Stream(NetIn(RsMsg))?, Stream(NetMsg(RsMsg))).
start([alice | _], N, []) :- declare(trust(pan, open)), send_to_user([up]), count(0, N?).
start([bob | _], _, []) :- declare(reachable(S)), watch(S?).
start([carol | _], _, [msg(alice, poke)]) :- declare(trust(pan, open)), declare(nearby(pan, S)), near(S?).
start([P | _], _, Out?) :- otherwise | poke(P?, Out).
start([], _, []).

procedure poke(Constant?, Stream(NetMsg(RsMsg))).
poke(bob, []).
poke(_, [msg(alice, poke)]) :- otherwise | true.

procedure count(Integer?, Stream(NetIn(RsMsg))?).
count(K, [msg(_, poke) | In]) :- integer(K?) | K1 := K? + 1, step(K1?, In?).
count(K, [_ | In]) :- otherwise | count(K?, In?).
count(_, []).

procedure step(Integer?, Stream(NetIn(RsMsg))?).
step(K, In) :- integer(K?) | send_to_user([K?]), count(K?, In?).

procedure watch(Stream(Reach)?).
watch([R | S]) :- ground(R?) | send_to_user([R?]), watch(S?).
watch([]).

procedure near(Stream(Presence)?).
near([P | S]) :- ground(P?) | send_to_user([P?]), near(S?).
near([]).
''';

void main() {
  late IsolateManager manager;

  setUp(() => manager = IsolateManager());
  tearDown(() async => manager.shutdown());

  test('a graceful exit keeps the state across the restart, a crash restarts '
      'the agent afresh in the next incarnation, and a message to an ended '
      'agent waits until the restart', () async {
    final config = bootWithProgram(_boot, _program);

    await manager.boot(config);
    for (final poker in ['carol', 'dave', 'erin']) {
      manager.holdDelivery(poker, 'alice');
    }
    // Bob's one session is then that of the WAN pair: his stream has the
    // agents connected over any underlay (IGLP 7a3a34b; audit issue 305).
    for (final other in ['alice', 'carol', 'dave', 'erin']) {
      manager.cut('bob', other);
    }
    manager.start();
    await manager.settle();
    manager.addWan('alice', 'bob');
    await manager.settle();
    expect(manager.outputOf('alice'), ['up']);
    expect(manager.outputOf('bob'), ['connected(alice)']);

    expect(manager.outputOf('carol'), ['seen(alice)']);
    manager.releaseDelivery('carol', 'alice');
    await manager.settle();
    expect(manager.outputOf('alice'), ['up', '1']);

    // A graceful exit: the state and the compiled program saved, the running
    // mark cleared; alice disconnected from her peers, as a cut and the
    // removal of her WAN pair would.
    await manager.exit('alice');
    await manager.settle();
    expect(manager.isEnded('alice'), isTrue);
    final store = manager.storeOf('alice')!;
    expect(store.saves, 1);
    expect(store.programSaves, 1);
    expect(store.running, isFalse);
    expect(manager.outputOf('bob'), ['connected(alice)', 'lost(alice)'],
        reason: 'a WAN pair: lost, as at its removal');
    expect(manager.outputOf('carol'), ['seen(alice)', 'gone(alice)'],
        reason: 'adjacent: gone, as at a cut');

    // Dave's poke, released while alice has ended, waits for her.
    manager.releaseDelivery('dave', 'alice');
    await manager.settle();
    expect(manager.outputOf('alice'), ['up', '1']);

    // The program's source made unloadable: the restart after the graceful
    // exit runs the compiled program the store keeps, and compiles nothing.
    final source = File('${config.programDir}/self.glp');
    final text = source.readAsStringSync();
    source.writeAsStringSync('this is no GLP program');
    await manager.restart('alice');
    await manager.settle();
    source.writeAsStringSync(text);
    expect(manager.isEnded('alice'), isFalse);
    expect(manager.outputOf('alice'), ['up', '1', '2'],
        reason: 'the count goes on from the state saved at the exit, alice '
            'not booted again, and the waiting poke delivered');
    expect(store.running, isTrue, reason: 'set at the start');
    expect(store.incarnation, isNull, reason: 'still incarnation 1');
    expect(manager.outputOf('bob'),
        ['connected(alice)', 'lost(alice)', 'connected(alice)'],
        reason: 'connected again, as at the addition of the pair');
    expect(manager.outputOf('carol'),
        ['seen(alice)', 'gone(alice)', 'seen(alice)'],
        reason: 'seen again, alice\'s trust declared again to her new layer');

    // A crash: no save, the running mark stays set; the restart boots alice
    // afresh in incarnation 2, compiling her program as at the boot, under
    // her trust declaration made again by her program.
    await manager.crash('alice');
    await manager.settle();
    expect(store.saves, 1);
    expect(store.running, isTrue);
    expect(manager.outputOf('bob').last, 'lost(alice)');
    expect(manager.outputOf('carol').last, 'gone(alice)');
    manager.releaseDelivery('erin', 'alice');
    await manager.settle();
    await manager.restart('alice');
    await manager.settle();
    expect(store.incarnation, 2);
    expect(manager.outputOf('alice'), ['up', '1', '2', 'up', '1'],
        reason: 'booted afresh from her initial state, and the poke that '
            'waited delivered');
    expect(manager.outputOf('bob').last, 'connected(alice)');
    expect(manager.outputOf('carol'), [
      'seen(alice)', 'gone(alice)', 'seen(alice)', 'gone(alice)',
      'seen(alice)'
    ]);

    expect(manager.faults, isEmpty);
  }, timeout: Timeout.none);

  test('an agent is ended once, and restarted only once ended', () async {
    final config = bootWithProgram(_boot, _program);
    await manager.boot(config);
    manager.start();
    await manager.settle();
    await expectLater(manager.restart('alice'), throwsStateError);
    await manager.crash('alice');
    await expectLater(manager.exit('alice'), throwsStateError);
    await expectLater(manager.crash('alice'), throwsStateError);
    await expectLater(manager.exit('zed'), throwsArgumentError);
    await manager.restart('alice');
    await manager.settle();
    expect(manager.faults, isEmpty);
  }, timeout: Timeout.none);
}
