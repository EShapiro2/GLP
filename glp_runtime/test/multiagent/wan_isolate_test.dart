/// The simulation's WAN relation under the isolate simulation, the path of
/// the REPL's `:boot`: the harness adds pairs to the router's WAN relation
/// and removes them, the router reports each addition as a connection over
/// the WAN and each removal as a disconnection, and so a reachable
/// declaration's stream is given connected(K) and lost(K), and
/// peer_address/2 answers by the relation.
///
/// IGLP, Implementation Notes, "Simulation realisation": "The router also owns
/// a WAN relation, separate from the adjacency relation and empty by default
/// ... Adding a pair connects its two agents over the WAN, and removing it
/// disconnects them.  ...  peer_address(P, A) assigns A address(S), S the
/// readable name standing for P, if the agent and P are a pair of the WAN
/// relation, and none otherwise; punch_udp/1 does nothing."  The stream has
/// the agents "the layer connects to, over any underlay", connected at the
/// first session and lost at the end of the last (IGLP 7a3a34b, the paragraph
/// after Definition "Seam Predicates"; audit issue 305): the PAN, on which the
/// harness cuts and restores a pair, and the WAN.
///
/// Alice declares reachable(S) when carol's poke reaches her, which the
/// harness holds until the alice--bob pair is in the relation, so the
/// declaration is given connected(bob) at once, and connected(carol), who is
/// adjacent.  At each reach alice tells her person the reach and what
/// peer_address/2 answers for bob and for carol, after a punch_udp/1, each in
/// a phase the harness has settled, on no clock.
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

exported procedure agent(Channel(Stream(Constant), Stream(Constant))?, Channel(Stream(NetIn(WnMsg)), Stream(NetMsg(WnMsg)))?).
agent(ch(In, []), ch(N, Out?)) :- start(In?, N?, Out).

procedure start(Stream(Constant)?, Stream(NetIn(WnMsg))?, Stream(NetMsg(WnMsg))).
start([alice | _], N, []) :- declare(trust(pan, open)), wait(N?).
start([bob | _], _, []).
start([carol | _], _, [msg(alice, poke)]).
start([], _, []).

procedure wait(Stream(NetIn(WnMsg))?).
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

  test('a reachable declaration is given connected(K) at the first session '
      'with K, over the PAN or the WAN, lost(K) at the end of the last, and '
      'peer_address answers address(S) for a WAN peer and none otherwise',
      () async {
    final config = bootWithProgram(_boot, _program);

    await manager.boot(config);
    manager.cut('alice', 'bob');
    manager.holdDelivery('carol', 'alice');
    manager.start();
    await manager.settle();
    expect(manager.outputOf('alice'), isEmpty,
        reason: 'alice has not declared');

    manager.addWan('alice', 'bob');
    await manager.settle();
    expect(manager.outputOf('alice'), isEmpty,
        reason: 'alice has no reachable declaration yet');

    var told = 0;
    void next(List<String> notes, String reason) {
      expect(manager.outputOf('alice').skip(told), notes, reason: reason);
      told += notes.length;
    }

    manager.releaseDelivery('carol', 'alice');
    await manager.settle();
    next([
      'note(connected(carol), address(bob), none)',
      'note(connected(bob), address(bob), none)',
    ], 'connected for the PAN peer and for the WAN peer at the declaration');

    manager.addWan('carol', 'alice');
    await manager.settle();
    next([], 'a second session with carol is no reach');

    manager.removeWan('alice', 'bob');
    await manager.settle();
    next(['note(lost(bob), none, address(carol))'],
        "lost at the removal, bob's one session, and peer_address none");

    manager.cut('alice', 'carol');
    await manager.settle();
    next([], 'carol has a session over the WAN yet');

    manager.addWan('bob', 'carol');
    await manager.settle();
    next([], "a pair of two other agents is no reach of alice's");

    manager.addWan('alice', 'bob');
    await manager.settle();
    next(['note(connected(bob), address(bob), address(carol))'],
        'a pair removed and added again is connected again');

    manager.removeWan('alice', 'carol');
    await manager.settle();
    next(['note(lost(carol), address(bob), none)'],
        'the last session with carol ended');

    manager.restore('alice', 'carol');
    await manager.settle();
    next(['note(connected(carol), address(bob), none)'],
        'adjacent again, connected again');

    expect(manager.isWan('alice', 'bob'), isTrue);
    expect(manager.faults, isEmpty,
        reason: 'punch_udp/1 does nothing, and nothing aborts');
  }, timeout: Timeout.none);
}
