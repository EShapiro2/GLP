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
/// the saved state holds.  "The router reports each connection and
/// disconnection to the agents": the ended agent's sessions end with its
/// layer, and its sessions are connected again at the restart.
///
/// Alice counts the pokes that reach her, telling her person each count,
/// and says `up` when she boots.  Carol, dave and erin each poke her once at
/// their start, each pair held by the harness until its phase, so each poke
/// reaches her in a phase the harness has settled.  Alice and bob are a pair
/// of the WAN relation, and bob tells his person what his reachable
/// declaration is given.
@Timeout.none
library;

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

exported procedure agent(Channel(Stream(Constant), Stream(Constant))?, Channel(Stream(NetMsg(RsMsg)), Stream(NetMsg(RsMsg)))?).
agent(ch(In, []), ch(N, [])) :- start(In?, N?).

procedure start(Stream(Constant)?, Stream(NetMsg(RsMsg))?).
start([alice | _], N) :- declare(trust(pan, open)), send_to_user([up]), count(0, N?).
start([bob | _], _) :- declare(reachable(S)), watch(S?).
start([P | _], _) :- otherwise | poke(P?).
start([], _).

procedure poke(Constant?).
poke(bob).
poke(_) :- otherwise | send_to_net([msg(alice, poke)]).

procedure count(Integer?, Stream(NetMsg(RsMsg))?).
count(K, [msg(_, poke) | In]) :- integer(K?) | K1 := K? + 1, step(K1?, In?).
count(K, [_ | In]) :- otherwise | count(K?, In?).
count(_, []).

procedure step(Integer?, Stream(NetMsg(RsMsg))?).
step(K, In) :- integer(K?) | send_to_user([K?]), count(K?, In?).

procedure watch(Stream(Reach)?).
watch([R | S]) :- ground(R?) | send_to_user([R?]), watch(S?).
watch([]).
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
    manager.start();
    await manager.settle();
    manager.addWan('alice', 'bob');
    await manager.settle();
    expect(manager.outputOf('alice'), ['up']);
    expect(manager.outputOf('bob'), ['connected(alice)']);

    manager.releaseDelivery('carol', 'alice');
    await manager.settle();
    expect(manager.outputOf('alice'), ['up', '1']);

    // A graceful exit: the state saved, the running mark cleared.
    await manager.exit('alice');
    await manager.settle();
    expect(manager.isEnded('alice'), isTrue);
    final store = manager.storeOf('alice')!;
    expect(store.saves, 1);
    expect(store.running, isFalse);
    expect(manager.outputOf('bob'), ['connected(alice)', 'lost(alice)'],
        reason: "alice's session over the WAN ends with her layer");

    // Dave's poke, released while alice has ended, waits for her.
    manager.releaseDelivery('dave', 'alice');
    await manager.settle();
    expect(manager.outputOf('alice'), ['up', '1']);

    await manager.restart('alice');
    await manager.settle();
    expect(manager.isEnded('alice'), isFalse);
    expect(manager.outputOf('alice'), ['up', '1', '2'],
        reason: 'the count goes on from the state saved at the exit, alice '
            'not booted again, and the waiting poke delivered');
    expect(store.running, isTrue, reason: 'set at the start');
    expect(store.incarnation, isNull, reason: 'still incarnation 1');
    expect(manager.outputOf('bob'),
        ['connected(alice)', 'lost(alice)', 'connected(alice)']);

    // A crash: no save, the running mark stays set; the restart boots alice
    // afresh in incarnation 2, under her trust declaration made again by her
    // program.
    await manager.crash('alice');
    await manager.settle();
    expect(store.saves, 1);
    expect(store.running, isTrue);
    manager.releaseDelivery('erin', 'alice');
    await manager.settle();
    await manager.restart('alice');
    await manager.settle();
    expect(store.incarnation, 2);
    expect(manager.outputOf('alice'), ['up', '1', '2', 'up', '1'],
        reason: 'booted afresh from her initial state, and the poke that '
            'waited delivered');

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
