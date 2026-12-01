/// Live-UI probe for the social-graph scenario: drives the exact path the app
/// uses (AgentRuntime, the program statically linked, agent/2, the person's
/// acts injected as ground terms) with the canonical compiled pair
/// programs/social/graph (agent.glp + ui/mediator.glp) booted by
/// play_ui_boot.glp, one smartphone per person, each agent under the
/// operating system (core/self.glp, scripted_os/5; GSA paper, Appendix "The
/// Operating System", "The channel to a person one knows").
///
/// Three runtimes, bob, alice and charlie, in the simulation, over one
/// directory, the test the router: it carries each message to the runtime
/// its destination names, in a later turn of the event loop, and reports each
/// runtime connected to each other attested with the app every host is given
/// installed, as the simulation's router reports every peer attested with the
/// app the harness names (IGLP, Implementation Notes, "Simulation
/// realisation"), so self_app/2 and peer_app/2 give it and the operating
/// system adopts the channels.
///
/// The probe is bob's person: its first act tells the agent its key and the
/// keys of the two peers the person knows, alice's and charlie's (IGLP,
/// Implementation Notes, "Boot": "An agent learns the keys of its peers from
/// its person"); alice's and charlie's persons tell theirs their part and
/// bob's key.  It then reads Bob's UserNotify lines (the inbox cards and the
/// screen) and answers with UserCmds (the taps): accept both friend offers,
/// receive the actors' messages and Charlie's unfriend, then end the
/// friendship with Alice.
library;

import 'dart:async';
import 'dart:io';
import 'dart:typed_data';

import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/isolate_protocol.dart';
import 'package:glp_multiagent/ui_runtime/term.dart';
import 'package:glp_runtime/multiagent/agent_runtime.dart';
import 'package:glp_runtime/multiagent/glp_network.dart'
    show Application, Underlay;
import 'package:glp_runtime/multiagent/simulation_network.dart'
    show ConnectivityEvent, NetworkDirectory;

/// The app every host is given installed and the router attests.
const Application _app =
    Application(developer: 'TEAM', name: 'app.grassroots', version: 1);

void main() {
  test('social-graph live-UI scenario over the canonical compiled pair',
      () async {
    final repo = Directory('../programs').existsSync()
        ? Directory('../programs').absolute.path
        : '/Users/udi/Grassroots/GLP/programs';

    final directory = NetworkDirectory();
    final agents = <String, AgentRuntime>{};
    final lines = <String>[];
    final waits = <(String, Completer<void>)>[];

    AgentRuntime phone(String id) {
      final a = AgentRuntime(
        agentId: id,
        rootSelfGlpPath: '$repo/self.glp',
        program: '$repo/social/graph',
        directory: directory,
        installedApp: _app,
      );
      if (id == 'bob') {
        a.onOutput = (line) {
          lines.add(line);
          _woken(lines, waits);
        };
      }
      a.onLog = (_, __) {};
      // The router: each message to the runtime its destination names, in a
      // later turn of the event loop, as a layer delivers.
      a.onSendMadMessage = (to, payload) async {
        final copy = Uint8List.fromList(payload);
        Timer.run(() => unawaited(agents[to.toLowerCase()]
            ?.onMadMessageReceived(id, copy)
            .catchError((Object _) {})));
      };
      agents[id] = a;
      return a;
    }

    final bob = phone('bob');
    final alice = phone('alice');
    final charlie = phone('charlie');
    for (final a in agents.values) {
      await a.initialize();
      expect(a.initialized, isTrue);
    }
    // Each runtime is reported connected to each other, attested.
    for (final a in agents.entries) {
      for (final b in agents.keys) {
        if (b == a.key) continue;
        a.value.onConnectivityEvent(
            directory.pkOf(b)!, Underlay.pan, ConnectivityEvent.connected,
            application: _app);
      }
    }

    // A person's act, written as the term the screen grants and read by the
    // screen's own ground-term reader (ui_runtime/term.dart): the agent is
    // handed a term, never text.
    Future<void> act(AgentRuntime a, String term) =>
        a.injectUserInput(runtimeTermOf(tryParseTerm(term)!));

    // Until bob's screen holds [text]: on the event of a line to bob's
    // person, with no clock.
    Future<void> until(String text) {
      if (lines.join('\n').contains(text)) return Future.value();
      final c = Completer<void>();
      waits.add((text, c));
      return c.future;
    }

    // The persons' first acts: bob's key and the keys of the peers he knows,
    // the first playing Alice's part and the second Charlie's; each actor's
    // part, its key and bob's.
    await act(bob, 'told(bob, [alice, charlie])');
    await act(alice, 'actor(alice, alice, [bob])');
    await act(charlie, 'actor(charlie, charlie, [bob])');

    // Both actors asked Bob to befriend them, over the channel the operating
    // system made between them: two friend-offer cards.
    await until('befriend(alice, req(');
    await until('befriend(charlie, req(');
    String reqOf(String who) {
      final m = RegExp('befriend\\($who, (req\\(\\d+\\))\\)')
          .firstMatch(lines.join('\n'));
      expect(m, isNotNull, reason: 'no befriend card from $who in: $lines');
      return m!.group(1)!;
    }

    final aliceReq = reqOf('alice');
    final charlieReq = reqOf('charlie');

    // Accept Alice: friendship forms, and Alice messages Bob.
    await act(bob, 'decision(yes, alice, $aliceReq)');
    await until('connected(alice)');
    await until('received(alice, hello)');

    // Bob messages Alice; she answers.
    await act(bob, 'send(alice, thanks)');
    await until('received(alice, so_nice_to_hear_from_you_bob)');

    // Accept Charlie: friendship forms, Charlie messages Bob and then
    // unfriends him — the Integrate-unfriend path reaches the screen.
    await act(bob, 'decision(yes, charlie, $charlieReq)');
    await until('connected(charlie)');
    await until('received(charlie, hi)');
    await until('unfriended(charlie)');

    // End friend from the compose form: the mediator passes unfriend/1
    // through, and the initiator's own screen drops the friend.
    await act(bob, 'unfriend(alice)');
    await until('unfriended(alice)');
    expect(lines.where((l) => l.contains('[ERROR]')), isEmpty);

    for (final a in agents.values) {
      a.dispose();
    }
  }, timeout: const Timeout(Duration(minutes: 5)));
}

/// Each wait whose text bob's screen now holds is woken.
void _woken(List<String> lines, List<(String, Completer<void>)> waits) {
  final all = lines.join('\n');
  waits.removeWhere((w) {
    if (!all.contains(w.$1)) return false;
    w.$2.complete();
    return true;
  });
}
