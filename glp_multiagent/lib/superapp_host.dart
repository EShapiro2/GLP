/// The Grassroots App on a phone: one agent, its person live, its network the
/// layer it is given.
///
/// The runtime spawns the agent with every agent's initial goal,
/// `agent(ch(_?,_),ch(_?,_))`, which `programs/social/graph/core`'s agent/2
/// answers (GSA paper, Appendix "The Operating System", "Boot": "The runtime
/// posts to the Grassroots App the initial goal of every agent ... the
/// person's first act names the entry, with the person's key and the keys of
/// the persons the person knows, none at a first start"; IGLP, Implementation
/// Notes, "Boot": "a deployed agent is spawned by its application with the
/// same initial goal and its key made the same way, the person being the
/// person.  At the agent's first start the application sends on the person
/// channel the act that starts its program, with the agent's own key and the
/// keys of the peers the person knows, none at a first start"; GSA paper,
/// Appendix "The Operating System", "Boot", 963fcbf: "and the rendezvous
/// servers the app is configured with, each by key and address").  The act
/// is `superapp(Me, [], Services)`, Services the list of
/// `rendezvous(Key, Address)` and `directory(Key, Address)` the host is
/// given ([services]; GSA paper, Appendix "Boot", 1d430b6: "the services the
/// app is configured with, its rendezvous servers and its directory, each by
/// key and address"), read from `services.json` beside the program
/// ([readServices]), which core's agent/2 starts as superapp/5: the social
/// graph with the operating system's Nearby, its invitation links and its
/// listing with the directory around it (place.glp, os_phone/8; links.glp)
/// and home, the Grassroots App's own person interface, on the person
/// channel.  Another entry, `superapp_ui`, the
/// demonstration in one heap, has no network and takes `superapp_ui(Me, [])`.
///
/// The agent runs over the [GlpNetwork] it is given ([AgentRuntime]; IGLP,
/// Implementation Notes, "Networking Seam", One interface: "transport
/// integration is a backend swap"): on a phone GNA's glue over the layer, PAN,
/// LAN and WAN (phone_network.dart); in a test a network in one process.  It runs
/// in the isolate that holds the layer, since the layer's transports are the
/// platform's and answer in the isolate that registered them.
///
/// The agent's local state survives the termination of the app, kept by the
/// store the app gives it ([stateStore]; IGLP, Definition "Restart" and
/// Implementation Notes, "Persistence": "the runtime keeps it by a store the
/// host gives it ... and a restart resumes from the state the store holds").
/// At a restart the app sends no first act: the agent goes on from the state
/// the store holds, and the runtime grants refresh in the person's place, on
/// which the dispatcher has every construct draw again what it last drew, so
/// the screen is drawn from the restored state (IGLP 7a25ff8, the paragraph
/// after Definition "Restart"; vGLP d433f71, Section 6.3).  Until 2026-11-08
/// the app gave none, and every launch was a first start.  An update of the
/// app is a restart under a new version of the program: the state is restored
/// under it when every procedure a goal of the resolvent calls is defined in
/// it with the same type identity, and otherwise the update is refused and
/// the agent restarts under the version it terminated under, which the store
/// keeps (IGLP 61f3283, madglp-spec.tex, Termination and Restart;
/// Implementation Notes, "Persistence"), the host holding the refusal
/// ([updateRefusal]) for the app to say so.
///
/// The person sees what the program draws and nothing else (GSA paper,
/// Appendix "The Operating System", "The person"): each term the program sends
/// the person by send_to_user/1 is handed whole to the [UiRuntime], whose
/// bridge draws the constructs of home's questions as the default widget of
/// each question's type and the agent's notices as the thread of construct 0;
/// the person's grants on them go back to the agent as the person's acts.
library;

import 'dart:async';
import 'dart:convert';
import 'dart:io';

import 'package:glp_runtime/multiagent/agent_runtime.dart';
import 'package:glp_runtime/multiagent/agent_state_store.dart';
import 'package:glp_runtime/multiagent/glp_network.dart';
import 'package:glp_runtime/runtime/terms.dart' as rt;

import 'isolate_protocol.dart' show runtimeTermOf, screenTermOf;
import 'ui_runtime/manifest.dart';
import 'ui_runtime/runtime.dart';
import 'ui_runtime/term.dart' show GAtom, GStruct, GTerm;

/// The entry the person's first act names on a phone: superapp/5 of
/// `programs/social/graph/core` (core's CoreAct
/// `superapp(Key, List(Key), List(Service))`).
const String superappEntry = 'superapp';

/// One agent of the Grassroots App, its person live, over a given network.
class SuperAppHost {
  /// The agent's handle in the log; over the network the agent is named by
  /// its key ([AgentRuntime.name]).
  final String agentId;

  /// The program the agent runs, `programs/social/graph/core`.
  final String program;

  /// The root `programs/self.glp`.
  final String rootSelfGlpPath;

  /// The network the agent runs over.
  final GlpNetwork network;


  /// The entry the person's first act names ([superappEntry]).
  final String entry;

  /// The services the app is configured with, which the first act of
  /// [superappEntry] names (GSA paper, Appendix "The Operating System",
  /// "Boot"): each a rendezvous server or the directory, by its key, 64
  /// lowercase hex characters, and its address, `ip:port` ([readServices]).
  final List<Service> services;

  /// The person's first act at the agent's first start, given the agent's
  /// key; null, and it is the act that starts the Grassroots App,
  /// `superapp(Me, [])`.  A scripted build's is its scripted person's,
  /// `sg_init(Me, Mode, Ks)` (scripted_person.dart).
  final rt.Term Function(String key)? firstAct;

  /// The image of the program's display declarations.
  final Manifest manifest;

  /// The person's screen: the bridge, and what the agent tells the person.
  /// The person's grants on it go to the agent, each an act of the person.
  late final UiRuntime ui = UiRuntime(
      manifest: manifest,
      onSend: (cmd) {
        onAct?.call(cmd);
        act(runtimeTermOf(cmd));
      });

  /// The screen of each installed mini-app the agent has drawn on, by its name: what the
  /// mini-app draws on its person channel, which the super-app shows under its name, and the
  /// person's grants on it, which go to the agent under that name, `app(App, Input)`.
  final Map<String, UiRuntime> apps = {};

  /// Told when a mini-app's screen is made, on its install, and when it changes.
  void Function()? onAppsChange;

  /// The screen of the mini-app [name], made on its first draw.
  UiRuntime appScreen(String name) => apps.putIfAbsent(name, () {
        final screen = UiRuntime(
            manifest: Manifest(title: name, panels: [Panel(id: name, name: name, constructs: true)], activity: const []),
            onSend: (cmd) => act(runtimeTermOf(GStruct('app', [GAtom(name), cmd]))));
        screen.onChange = () => onAppsChange?.call();
        onAppsChange?.call();
        return screen;
      });

  /// The person opens her mini-app [app], an instance begun with her alone where none runs
  /// (programs/social/graph/core/self.glp, AppAct); installing it and inviting a friend to it are
  /// home's request and card (home.vglp).
  Future<void> activate(String app) => act(runtimeTermOf(GStruct('activate', [GAtom(app)])));

  /// Each act of the person on the screen, as the bridge sends it, before it
  /// is handed to the agent; null, and none is told.  A debuggable build
  /// reports it (lib/debuglog/app_reporting.dart).
  void Function(GTerm cmd)? onAct;

  /// Each term the agent sends its person, as [UiRuntime.handle] is handed
  /// it ([AgentRuntime.onUserOutput]); null, and none is told.  A debuggable
  /// build reports it (lib/debuglog/app_reporting.dart).
  void Function(rt.Term term)? onUserOutput;

  /// The store that keeps the agent's local state across the termination of
  /// the app; null, and every start is a first start.
  final AgentStateStore? stateStore;

  /// The app installed on the device, as the platform names it
  /// ([installedApp] of app_identity.dart), which the runtime keeps with the
  /// program and self_app/2 assigns; null where the platform names none.
  final Application? installedApp;

  /// How the person starts afresh where the agent's saved state is of an
  /// earlier form ([SavedStateOfEarlierForm]): on a phone, clearing the
  /// app's data; in a browser, opening the page with `?new` (main_web.dart).
  final String freshStart;

  /// Whether the agent's state is also saved after each event cycle that
  /// changed it, besides [save] ([AgentRuntime.saveOnChange]; audit issue
  /// udi-shapiro/Grassroots-Audit#322, pending Udi for IGLP).  True, the
  /// default, on the phone.  The web app names it (main_web.dart), which is
  /// Dan's call (review I1 of 6b83b9511): its store writes the whole state
  /// to localStorage inside the cycle.
  final bool saveOnChange;

  /// The agent.
  final AgentRuntime agent;

  /// The agent's transcript, line by line ([AgentRuntime.onOutput]).
  void Function(String line)? onOutput;

  /// The agent's trace ([AgentRuntime.onLog]); null, and the agent runs
  /// untraced.
  void Function(String tag, String message)? onLog;

  /// Where the start refused an update of the app, the refusal: the agent
  /// runs the version it terminated under, which the store keeps (IGLP
  /// 61f3283, Termination and Restart).  Null where none was refused.
  UpdateRefusal? get updateRefusal => agent.updateRefusal;

  /// The person's acts not yet handed to the agent, in order: an act is an
  /// event of the agent, and its events are taken one at a time.
  Future<void> _acts = Future.value();

  SuperAppHost({
    required this.agentId,
    required this.program,
    required this.rootSelfGlpPath,
    required this.network,
    required this.manifest,
    this.entry = superappEntry,
    this.services = const [],
    this.firstAct,
    this.stateStore,
    this.installedApp,
    this.freshStart = phoneFreshStart,
    this.saveOnChange = true,
  }) : agent = AgentRuntime(
          agentId: agentId,
          program: program,
          rootSelfGlpPath: rootSelfGlpPath,
          network: network,
          stateStore: stateStore,
          installedApp: installedApp,
          // Since 2026-12-19 (Dan, "ALWAYS BREAK FAST"): a refused update is
          // fatal, and the agent never runs the version it terminated under
          // ([start]).
          refusedUpdateFatal: true,
          // Since 2026-12-20: the agent's state is also saved after each
          // event cycle that changed it, besides the save when the app goes
          // to the background ([save]), so that a kill or a crash keeps what
          // the last changing cycle did.  This implements audit issue
          // udi-shapiro/Grassroots-Audit#322, pending Udi's ruling on it for
          // IGLP, Implementation Notes, "Persistence" (Dan, 2026-12-20;
          // device run 13: a kill 50 ms after Home lost both friendships).
          // Since fix round 1 of 6b83b9511: the host's switch, true by
          // default, which the web app names ([saveOnChange]).
          saveOnChange: saveOnChange,
        );

  /// The agent's key, as 64 lowercase hex characters: its name, the layer's
  /// (GNA, decision 39: the layer holds the key pair; the host holds no
  /// private key).
  String get key => network.getIdentity().hex;

  /// Start the agent: compile the program, post the initial goal, and, at
  /// the agent's first start, send on the person channel the act that starts
  /// the Grassroots App, `superapp(Me, [], Services)`; at a restart, go on from the
  /// state the [stateStore] holds, the runtime granting refresh in the
  /// person's place ([AgentRuntime.initialize]).  The person's grants go to
  /// the agent as they come, each an act of the person.  A restart under a
  /// new version of the program restores the state under it or refuses the
  /// update ([updateRefusal]).  A saved state the runtime cannot read is a
  /// loss of the state, reported in the transcript, and the agent starts
  /// afresh, as at a first start (IGLP d70ec2e, Implementation Notes,
  /// "Persistence"); a state of another agent throws.
  Future<void> start() async {
    agent.onUserOutput = (term) {
      onUserOutput?.call(term);
      final t = screenTermOf(term);
      // A draw of an installed mini-app's, under its name, app(App, Draw), goes to its screen
      // (programs/social/graph/core/self.glp, app_screens/1); everything else is home's.
      if (t case GStruct(functor: 'app', args: [GAtom(:final name), final draw])) {
        appScreen(name).handle(draw);
      } else if (t case GStruct(functor: 'opened', args: [GAtom(:final name)])) {
        // A mini-app installed: its screen, empty until the mini-app draws on it.
        appScreen(name);
      } else {
        ui.handle(t);
      }
    };
    agent.onOutput = (line) => onOutput?.call(line);
    // Since 2026-12-19: the layer's sessions with each person, per underlay,
    // for the network part of each person's link status on Home, until
    // reachable(S) covers every underlay (ui_runtime/peer_sessions.dart;
    // udi-shapiro/Grassroots-Audit#305).
    agent.onPeerConnected =
        (pk, underlay, _) => ui.sessions.connected(pk.hex, underlay.name);
    agent.onPeerDisconnected =
        (pk, underlay) => ui.sessions.disconnected(pk.hex, underlay.name);
    final log = onLog;
    if (log != null) agent.onLog = log;
    // Since 2026-12-19 (Dan, "ALWAYS BREAK FAST": fail loudly, never
    // silently): an agent state saved in an earlier form, whose update the
    // runtime refuses, is fatal, and the start throws, naming the fresh
    // start, before any goal of it is reduced; the app shows it in place of
    // the screen.  Until then the agent ran the version it terminated under,
    // and the person was told nothing.  Was: await agent.initialize();
    try {
      await agent.initialize();
    } on UpdateRefused catch (e) {
      throw SavedStateOfEarlierForm(e.refusal, freshStart);
    }
    if (agent.firstStart) {
      await act(firstAct?.call(key) ??
          rt.StructTerm(entry, [
            rt.ConstTerm(key),
            rt.ConstTerm(rt.nil),
            if (entry == superappEntry) _services(),
          ]));
    }
  }

  /// The person's act [term], a ground term, handed to the agent after the
  /// acts before it.
  Future<void> act(rt.Term term) =>
      _acts = _acts.then((_) => agent.injectUserInput(term));

  /// Completes once every act of the person so far has been taken by the
  /// agent, each its event cycle complete.
  Future<void> get idle => _acts;

  /// Save the agent's local state in the [stateStore]: the app calls it when
  /// it goes to the background, which the platform announces before it may
  /// kill the app, and at no other time (IGLP d70ec2e, Implementation Notes,
  /// "Persistence"; [AgentRuntime.save]).  True where the state is kept;
  /// false where the save failed, the store keeping the state saved before
  /// it, or there is no store.  Since 2026-12-20 the state is also saved
  /// after each event cycle that changed it ([AgentRuntime.saveOnChange];
  /// audit issue udi-shapiro/Grassroots-Audit#322, pending Udi for IGLP),
  /// and this save waits for such a save running.
  Future<bool> save() => agent.save();

  /// The app resumed from the background: the agent takes events again, and
  /// the running mark is set ([AgentRuntime.resume]; IGLP db0a117,
  /// Implementation Notes, "Persistence", When).
  Future<void> resume() => agent.resume();

  /// End this launch of the agent ([AgentRuntime.dispose]).  Completes once
  /// a save running after a change has ended, so that no write lands after
  /// the host has let the store go (fix round 1 of 6b83b9511, review M1).
  Future<void> dispose() => agent.dispose();

  /// [services] as the list term the first act carries, each
  /// `rendezvous(Key, Address)` or `directory(Key, Address)`.
  rt.Term _services() {
    rt.Term list = rt.ConstTerm(rt.nil);
    for (final s in services.reversed) {
      list = rt.StructTerm('.', [
        rt.StructTerm(s.kind.name, [rt.ConstTerm(s.key), rt.ConstTerm(s.address)]),
        list,
      ]);
    }
    return list;
  }
}

/// The fresh start on a phone: the app's data cleared.
const String phoneFreshStart = "clear the app's data";

/// The agent's state saved in an earlier form, which this version of the app
/// does not run (its update refused, [AgentRuntime.refusedUpdateFatal]): the
/// app does not start, and says so, naming the fresh start ([freshStart]).
class SavedStateOfEarlierForm implements Exception {
  final UpdateRefusal refusal;
  final String freshStart;
  const SavedStateOfEarlierForm(this.refusal, this.freshStart);
  /// Since fix round 2 (2026-12-19): the fresh start first, then the
  /// reasons, so that a long refusal does not push it out of sight.  Was:
  /// "the agent's saved state is of an earlier form, which this version of
  /// the app does not run (<refusal>); to start afresh, <freshStart>".
  @override
  String toString() => 'To start afresh, $freshStart: the agent\'s saved '
      'state is of an earlier form, which this version of the app does not '
      'run ($refusal)';
}

/// The kind of a service the app is configured with.
enum ServiceKind { rendezvous, directory }

/// A service the app is configured with: its kind, its key and its address.
typedef Service = ({ServiceKind kind, String key, String address});

/// The services `services.json` in [coreDir] names, the app's configuration
/// (GSA paper, Appendix "The Operating System", "Boot", 1d430b6: "the
/// configuration is a file of the repository the app reads when it is
/// built"): `{"rendezvous": [{"key": K, "address": A}, ...], "directory":
/// {"key": K, "address": A}}`, the rendezvous servers in their order and then
/// the directory, where the file names one.  No file, no service.
List<Service> readServices(String coreDir) {
  final file = File('$coreDir/services.json');
  if (!file.existsSync()) return const [];
  final json = jsonDecode(file.readAsStringSync()) as Map<String, dynamic>;
  Service one(ServiceKind kind, Map<String, dynamic> s) =>
      (kind: kind, key: s['key'] as String, address: s['address'] as String);
  return [
    for (final s in (json['rendezvous'] as List<dynamic>? ?? const []))
      one(ServiceKind.rendezvous, s as Map<String, dynamic>),
    if (json['directory'] case final Map<String, dynamic> d)
      one(ServiceKind.directory, d),
  ];
}
