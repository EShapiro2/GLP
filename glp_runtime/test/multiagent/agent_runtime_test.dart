/// Characterization + migration tests for AgentRuntime's madGLP message path
/// (Issue 8). Two AgentRuntimes are booted headless; one sends, the other
/// receives, and the surfaced callbacks (onSendMadMessage, onMadMessageReceived,
/// onOutput) are asserted. These pin the behavior across the GlpNetwork
/// migration: the external (to/from + opaque payload) contract is unchanged.

import 'dart:io';
import 'dart:typed_data';

import 'package:test/test.dart';
import 'package:glp_runtime/multiagent/agent_runtime.dart';
import 'package:glp_runtime/multiagent/glp_network.dart';
import 'package:glp_runtime/multiagent/simulation_network.dart';
import 'package:glp_runtime/runtime/terms.dart' show ConstTerm, StructTerm;

/// A minimal 2-agent play: agent `a` cold-calls `b` with `ping`; `b` receives
/// it on its network input and emits `got(ping)` to its user output.  Each
/// agent runs it as its one program, a module file (TGLP, def:program),
/// started from agent(ch(_?,_),ch(_?,_)), every agent's initial goal (GLP-Spec
/// maglp.tex, Definition "Multiagent GLP"; IGLP, Implementation Notes,
/// "Boot"), its person telling it its role: a's, call(B), with the key of the
/// peer it calls (IGLP 670d36a, Remark "Agent Names": a readable name is a
/// variable standing for a key).
const String _play = r'''
PlayIn  ::= call(Key) ; answer.
PlayOut ::= got(Constant).

exported procedure agent(Channel(Stream(PlayIn), Stream(PlayOut))?, Channel(Stream(NetIn(Constant)), Stream(NetMsg(Constant)))?).
agent(ch(In, []), ch(N, Out?)) :- start(In?, N?, Out).

procedure start(Stream(PlayIn)?, Stream(NetIn(Constant))?, Stream(NetMsg(Constant))).
start([call(B) | _], _, [msg(B?, ping)]).
start([answer | _], [msg(_, M) | _], []) :- send_to_user([got(M?)]).
start([answer | In], [pending_link(_, _) | N], Out?) :- start([answer | In?], N?, Out).
start([], _, []).
''';

void main() {
  group('AgentRuntime madGLP message path (Issue 8)', () {
    late String root;
    late Directory dir;
    late String play;
    setUpAll(() {
      // The program lies under the root, programs/ (TGLP modules.tex, "Scope
      // construction": "A program lies at or below the root"): its scope then
      // holds the root self.glp, and send_to_net/1 with it, in the check of the
      // linked program as in the module's.  Until
      // 2026-10-03 it was written to the system's temporary directory, outside the
      // root, and the single-file path checked the module alone.
      dir = Directory('../programs/tests').createTempSync('glp_agent_runtime_');
      play = '${dir.path}/play.glp';
      File(play).writeAsStringSync(_play);
    });
    tearDownAll(() => dir.deleteSync(recursive: true));
    setUp(() {
      root = File('../programs/self.glp').absolute.path;
    });

    /// Boot agents `a` and `b`, route messages between them until quiescent,
    /// and return the captured user-output lines per agent.
    Future<Map<String, List<String>>> runColdCall() async {
      final out = <String, List<String>>{'a': [], 'b': []};
      final pending = <String, List<(String, Uint8List)>>{};

      AgentRuntime mk(String id) {
        final a = AgentRuntime(
          agentId: id,
          program: play,
          rootSelfGlpPath: root,
        );
        a.onOutput = (line) => out[id]!.add(line);
        a.onSendMadMessage = (to, payload) async => pending
            .putIfAbsent(to, () => [])
            .add((id, Uint8List.fromList(payload)));
        return a;
      }

      final a = mk('a');
      final b = mk('b');
      final agents = {'a': a, 'b': b};

      await a.initialize();
      await b.initialize();
      // Each person tells the agent its role, a's the key of b.
      await a.injectUserInput(StructTerm('call', [ConstTerm('b')]));
      await b.injectUserInput(ConstTerm('answer'));

      var rounds = 0;
      while (pending.isNotEmpty && rounds < 20) {
        rounds++;
        final snapshot =
            Map<String, List<(String, Uint8List)>>.from(pending);
        pending.clear();
        for (final entry in snapshot.entries) {
          final dest = agents[entry.key];
          if (dest == null) continue;
          for (final (from, payload) in entry.value) {
            await dest.onMadMessageReceived(from, payload);
          }
        }
      }
      return out;
    }

    test('a cold-calls b; b receives and surfaces the value', () async {
      final out = await runColdCall();
      // The user output line is the `< ` prefixed form from _output.
      expect(out['b']!.any((l) => l.contains('got(ping)')), isTrue,
          reason: 'b should receive ping and emit got(ping); got ${out['b']}');
    });

    test('router connectivity events are forwarded to client callbacks',
        () async {
      final agent = AgentRuntime(
        agentId: 'a',
        program: play,
        rootSelfGlpPath: root,
      );
      final events = <String>[];
      final pk = generateKeyPair().pub;
      agent.onPeerDiscovered = (p, u) => events.add('discovered:$u');
      agent.onPeerConnected = (p, u, identity) =>
          events.add('connected:$u:$identity');
      agent.onPeerDisconnected = (p, u) => events.add('disconnected:$u');

      agent.onConnectivityEvent(pk, Underlay.pan, ConnectivityEvent.discovered);
      agent.onConnectivityEvent(pk, Underlay.pan, ConnectivityEvent.connected);
      agent.onConnectivityEvent(
          pk, Underlay.pan, ConnectivityEvent.disconnected);

      // The callbacks carry GNA's parameters: discovery the proximity
      // underlay, a connection the underlay and the attested identity --- the
      // app the harness names, here none --- and a disconnection the underlay.
      expect(events, [
        'discovered:ProximityUnderlay.pan',
        'connected:Underlay.pan:null',
        'disconnected:Underlay.pan'
      ]);
    });

    test('a connected peer\'s session is attested with the app the harness '
        'names, for peer_app/2; a disconnected one has none; a restored one '
        'is attested again', () async {
      // GLP-Spec appendix-guards, "Networking seam" (5fab8ac); IGLP 4a9ad28,
      // "Simulation realisation": the router "reports every peer attested
      // with the app the harness names, its developer, name and version".
      const app =
          Application(developer: 'TEAM', name: 'app.grassroots', version: 7);
      final agent = AgentRuntime(
        agentId: 'a',
        program: play,
        rootSelfGlpPath: root,
      );
      await agent.initialize();
      final pk = generateKeyPair().pub;
      final reported = <Application?>[];
      agent.onPeerConnected = (p, u, application) => reported.add(application);
      expect(agent.ctx!.peerSession(pk), isNull);
      agent.onConnectivityEvent(pk, Underlay.pan, ConnectivityEvent.connected,
          application: app);
      expect(agent.ctx!.peerSession(pk), isNotNull);
      expect(agent.ctx!.peerSession(pk)!.application, app);
      agent.onConnectivityEvent(
          pk, Underlay.pan, ConnectivityEvent.disconnected);
      expect(agent.ctx!.peerSession(pk), isNull);
      agent.onConnectivityEvent(pk, Underlay.pan, ConnectivityEvent.connected,
          application: app);
      expect(agent.ctx!.peerSession(pk)!.application, app);
      expect(reported, [app, app],
          reason: 'the host is handed the app as the layer hands it');
    });

    test('where the harness names no app, a connected peer\'s session is '
        'unattested', () async {
      final agent = AgentRuntime(
        agentId: 'a',
        program: play,
        rootSelfGlpPath: root,
      );
      await agent.initialize();
      final pk = generateKeyPair().pub;
      agent.onConnectivityEvent(pk, Underlay.pan, ConnectivityEvent.connected);
      expect(agent.ctx!.peerSession(pk), isNotNull);
      expect(agent.ctx!.peerSession(pk)!.application, isNull);
    });
  });
}
