/// The tester's harness on the networking layer, as the tester's build and
/// its test run it: one agent over a given network, running
/// `programs/phones/harness` (Phones') in place of the Grassroots App's
/// `programs/social/graph/core`, its first act `tester(Me, Known, Services)`
/// (programs/phones/harness/self.glp).  The harness stands outside the
/// released app (GSA T11, 2026-12-01 00:45 UTC, on EShapiro2/GLP#225: "a boot
/// or a test of Phones' that drives the operating system's seam calls, with
/// no change to home, the notices or programs/self.glp"): it makes the
/// operating system's declarations at its start, and each act of the tester
/// is one seam call, what it finds told the tester as a term on the person
/// channel ([testerNoticeText]).
///
/// The host is the app's own [SuperAppHost], given the harness's directory
/// and first act; nothing of it is drawn by the bridge, the harness drawing
/// no construct, and the tester's screen is main_tester.dart's.
library;

import 'package:glp_runtime/multiagent/agent_state_store.dart';
import 'package:glp_runtime/multiagent/glp_network.dart';
import 'package:glp_runtime/runtime/terms.dart' as rt;

import 'isolate_protocol.dart' show runtimeTermOf, screenTermOf;
import 'superapp_host.dart';
import 'ui_runtime/manifest.dart';
import 'ui_runtime/term.dart';

/// The entry the tester's first act names (programs/phones/harness/self.glp,
/// TesterStart).
const String testerEntry = 'tester';

/// The harness draws no construct: an empty manifest.
const Manifest testerManifest =
    Manifest(title: 'Tester', panels: [], activity: []);

/// The tester's first act, `tester(Me, Known, Services)`: [me] the agent's
/// key, [known] the keys of the peers declared to the layer at the start,
/// [services] the rendezvous servers and the directory the app is
/// configured with ([readServices]).
rt.Term testerFirstAct(
        String me, List<String> known, List<Service> services) =>
    runtimeTermOf(GStruct(testerEntry, [
      GAtom(me),
      GList([for (final k in known) GAtom(k)]),
      GList([
        for (final s in services)
          GStruct(s.kind.name, [GAtom(s.key), GAtom(s.address)]),
      ]),
    ]));

/// The tester's acts after the first (programs/phones/harness/self.glp,
/// TesterAct), each a ground term for [SuperAppHost.act].
abstract final class TesterActs {
  static rt.Term _act(String f, List<GTerm> args) =>
      runtimeTermOf(args.isEmpty ? GAtom(f) : GStruct(f, args));

  /// `forget(K)`: `retire(peer(K))`.
  static rt.Term forget(String key) => _act('forget', [GAtom(key)]);

  /// `remember(K)`: `declare(peer(K))`.
  static rt.Term remember(String key) => _act('remember', [GAtom(key)]);

  /// `peer_address(K)`: `peer_address(K, A)`.
  static rt.Term peerAddress(String key) =>
      _act('peer_address', [GAtom(key)]);

  /// `peer_app(K)`: `peer_app(K, A)`.
  static rt.Term peerApp(String key) => _act('peer_app', [GAtom(key)]);

  /// `my_address`: `declare(public_address(S))` and `declare(network(N))`
  /// again.
  static rt.Term myAddress() => _act('my_address', const []);

  /// `remove_rendezvous(K)`: `remove(rendezvous(K))`.
  static rt.Term removeRendezvous(String key) =>
      _act('remove_rendezvous', [GAtom(key)]);

  /// `declare_place(P, R)`: `declare(place(P, R, E))`.
  static rt.Term declarePlace(String place, int radiusMetres) =>
      _act('declare_place', [GAtom(place), GInt(radiusMetres)]);

  /// `remove_place(P)`: `remove(place(P))`.
  static rt.Term removePlace(String place) =>
      _act('remove_place', [GAtom(place)]);
}

/// A notice of the harness's, as text: the term as the screen formats it.
String testerNoticeText(rt.Term term) => formatTerm(screenTermOf(term));

/// The host of the harness at [program], `programs/phones/harness`
/// ([GlpPaths.testerDir]), over [network], its first act naming [known] and
/// [services].
SuperAppHost testerHost({
  required String agentId,
  required String program,
  required String rootSelfGlpPath,
  required GlpNetwork network,
  List<String> known = const [],
  List<Service> services = const [],
  AgentStateStore? stateStore,
  Application? installedApp,
}) =>
    SuperAppHost(
      agentId: agentId,
      program: program,
      rootSelfGlpPath: rootSelfGlpPath,
      network: network,
      manifest: testerManifest,
      entry: testerEntry,
      services: services,
      firstAct: (me) => testerFirstAct(me, known, services),
      stateStore: stateStore,
      installedApp: installedApp,
    );
