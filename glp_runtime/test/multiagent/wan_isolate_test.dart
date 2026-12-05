/// The simulation's WAN relation under the isolate simulation, the path of
/// the REPL's `:boot`: the harness adds pairs to the router's WAN relation
/// and removes them, the router reports each addition as a connection over
/// the WAN and each removal as a disconnection, and so a reachable
/// declaration's stream is given connected(K) and lost(K), and
/// peer_address/2 answers by the relation.
///
/// IGLP, Implementation Notes, "Simulation realisation", as Udi approved it
/// on 2026-12-04 06:46 UTC: "The router also owns a WAN relation, empty by
/// default, to which the harness adds a pair and from which it removes one,
/// apart from the adjacency.  Adding a pair connects its two agents over the
/// WAN, and removing it disconnects them.  A reachable declaration's stream
/// is given connected(K) for each WAN peer of the declaring agent at the
/// declaration and at each addition.  It is given lost(K) at each removal.
/// peer_address(P, A) assigns A address(S), S the readable name standing for
/// P, where the agent and P are a pair of the WAN relation, and none
/// otherwise; punch_udp/1 does nothing."  "the reported underlay is the WAN
/// for a connection of the WAN relation, and the PAN otherwise."
///
/// Alice declares reachable(S) when carol's poke reaches her, which the
/// harness holds until the alice--bob pair is in the relation, so the
/// declaration is given connected(bob) at once.  At each reach alice tells
/// her person the reach and what peer_address/2 answers for bob and for
/// carol, after a punch_udp/1, each in a phase the harness has settled, on no
/// clock.
@Timeout.none
library;

import 'package:test/test.dart';
import 'package:glp_runtime/multiagent/isolate_manager.dart';

import 'boot_program.dart';

const _boot = '''
procedure boot.
boot :- agent(ch(_?, _), ch(_?, _))@alice, say(alice, ch(_?, _))@alice, agent(ch(_?, _), ch(_?, _))@bob, say(bob, ch(_?, _))@bob, agent(ch(_?, _), ch(_?, _))@carol, say(carol, ch(_?, _))@carol.
exported procedure say(Constant?, Channel(Stream(Constant), Stream(Constant))?).
say(P, ch(_, [P?])).
''';

/// The agents' program, a program directory's self.glp (boot_program.dart).
const _program = '''
WnMsg ::= poke.
WanNote ::= note(Reach, PeerAddress, PeerAddress).

exported procedure agent(Channel(Stream(Constant), Stream(Constant))?, Channel(Stream(NetMsg(WnMsg)), Stream(NetMsg(WnMsg)))?).
agent(ch(In, []), ch(N, [])) :- start(In?, N?).

procedure start(Stream(Constant)?, Stream(NetMsg(WnMsg))?).
start([alice | _], N) :- declare(trust(pan, open)), wait(N?).
start([bob | _], _).
start([carol | _], _) :- send_to_net([msg(alice, poke)]).
start([], _).

procedure wait(Stream(NetMsg(WnMsg))?).
wait([msg(_, poke) | _]) :- declare(reachable(S)), watch(S?).
wait([_ | N]) :- otherwise | wait(N?).
wait([]).

procedure watch(Stream(Reach)?).
watch([R | S]) :- ground(R?) | peer_address(bob, B), peer_address(carol, C), punch_udp('203.0.113.7:41234'), send_to_user([note(R?, B?, C?)]), watch(S?).
watch([]).
''';

void main() {
  late IsolateManager manager;

  setUp(() => manager = IsolateManager());
  tearDown(() async => manager.shutdown());

  test('a reachable declaration is given connected(K) for each WAN peer at '
      'the declaration and at each addition, lost(K) at each removal, and '
      'peer_address answers address(S) for a WAN peer and none otherwise',
      () async {
    final config = bootWithProgram(_boot, _program);

    await manager.boot(config);
    manager.holdDelivery('carol', 'alice');
    manager.start();
    await manager.settle();
    expect(manager.outputOf('alice'), isEmpty,
        reason: 'the WAN relation is empty by default, and alice has not '
            'declared');

    manager.addWan('alice', 'bob');
    await manager.settle();
    expect(manager.outputOf('alice'), isEmpty,
        reason: 'alice has no reachable declaration yet');

    manager.releaseDelivery('carol', 'alice');
    await manager.settle();
    expect(manager.outputOf('alice'),
        ['note(connected(bob), address(bob), none)'],
        reason: 'connected for each WAN peer at the declaration');

    manager.addWan('carol', 'alice');
    await manager.settle();
    expect(manager.outputOf('alice').skip(1),
        ['note(connected(carol), address(bob), address(carol))'],
        reason: 'connected at each addition');

    manager.removeWan('alice', 'bob');
    await manager.settle();
    expect(manager.outputOf('alice').skip(2),
        ['note(lost(bob), none, address(carol))'],
        reason: 'lost at each removal, and peer_address none after it');

    manager.addWan('bob', 'carol');
    await manager.settle();
    expect(manager.outputOf('alice'), hasLength(3),
        reason: "a pair of two other agents is no reach of alice's");

    manager.addWan('alice', 'bob');
    await manager.settle();
    expect(manager.outputOf('alice').skip(3),
        ['note(connected(bob), address(bob), address(carol))'],
        reason: 'a pair removed and added again is connected again');

    expect(manager.isWan('alice', 'bob'), isTrue);
    expect(manager.faults, isEmpty,
        reason: 'punch_udp/1 does nothing, and nothing aborts');
  }, timeout: Timeout.none);
}
