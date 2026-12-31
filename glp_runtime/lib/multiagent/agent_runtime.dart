/// AgentRuntime — the host of one agent for the UI.
///
/// Uses GlpEngine (the ONE way to run GLP programs) for compilation,
/// MadContext for madGLP messaging, and Scheduler for execution.
///
/// Boot: GlpEngine loads the root scope, enableMadGLP creates the MadContext,
/// and the agent's one program is loaded --- a program is one
/// compiled value (GSG, Section 4, "Compiled programs as values"), and several
/// sources are not co-loaded into one engine.  The agent's initial goal is
/// then posted, `agent(ch(_?,_),ch(_?,_))`, every agent's, the first channel
/// to the person and the second to the network (GLP-Spec maglp.tex,
/// Definition "Multiagent GLP"; IGLP, Implementation Notes, "Boot": "a
/// deployed agent is spawned by its application with the same initial goal
/// and its key made the same way, the person being the person"), by the
/// engine's one posting call, which checks it ([GlpEngine.postGoal]).  Until
/// 2026-11-03 the host posted an entry goal its caller named, with the
/// agent's id and constants of the caller's.  The person's acts arrive as
/// ground terms and never as text (GSG, Appendix "The Prototype's Screens",
/// and Section 3, "What the super-app grants a mini-app", (ib)).  Network
/// output goes through send_to_net → the _send/3 kernel → MadContext; output to
/// the person through send_to_user → the _output/1 kernel → [onUserOutput],
/// each element a ground term, whole, and in the agent's transcript
/// ([onOutput]) as a terminal shows it.
///
/// The network: the host runs over a [GlpNetwork] it is given, and builds the
/// simulation's only when it is given none (IGLP, Implementation Notes,
/// "Networking Seam", One interface: "A simulation realisation of the same
/// interface backs the tests and plays, so transport integration is a backend
/// swap").  Over a given network the agent is named by its key (IGLP, Remark
/// "Agent Names": "An agent p is its public key, which the runtime makes and
/// supplies to the networking layer ... and has no other name"), presented as
/// 64 lowercase hex characters, as self_key/1 presents it.  Until 2026-10-12 the host built the
/// simulation's network itself, always.
///
/// Graceful exit, crash and restart (IGLP f0baae5, madglp-spec.tex, Graceful Exit, Crash and Restart, Definitions "Graceful Exit, Crash", "Restart" and "Restart after a Crash"; Implementation Notes, "Persistence"): where the host is given an [AgentStateStore], the agent's local state survives a graceful exit of its application, kept by the store.  "The host saves the state at a graceful exit of the application, and at no other time": the host calls [save] then --- the phone app when it goes to the background, AppLifecycleState.paused, "after the save the agent takes no event until the application resumes"; a headless host at its termination signal --- and the whole state the Persistence note lists is saved.  The agent is event-driven (Implementation Notes, "Event-driven execution"): each event --- the initial start, a message the layer delivers, the person's act, a place event, and a wait's timer that fired --- is one cycle, which applies the event, reduces to quiescence, hands its Sends to the layer and acknowledges the message it applied, at once, with or without a store; the cycles are taken one at a time, in order of arrival, and a save is taken between them.  At every start and every resumption the runtime sets the running mark in the store, and the save clears it.  An application that Android keeps awake in the background is the one exception: its agent takes events there, and the runtime saves the state after each, before it hands the event's messages to the layer and acknowledges the message it applied, so an end of the application during an event loses nothing ([keepAwake]; CGLP 64ab44d, Persistence, When and Failure).  A start that finds a saved state and the mark clear follows a graceful exit, and the agent goes on from that state, with no entry goal posted, and hands to the layer the messages that state holds undelivered.  A start that finds the mark set follows a crash, which erases the local state: the runtime discards the saved state, increments the incarnation the store keeps and writes it to the store at once, and starts the agent afresh, under the key pair the store keeps ([initialize]).  Where a save fails, the mark stays set, so the next start follows a crash, and the failure is reported on [onLog]; a saved state the runtime cannot read or cannot restore, one written under an earlier format of the store or under a program the store no longer keeps, is lost, reported, and the agent starts as after a crash.  Until 2026-12-05 a crash restarted the agent from the state last saved, in the next incarnation, every link end retired, and saved that state at once (IGLP db0a117); until 2026-11-10 the state was saved in every event cycle (GLP #14, Code_inbox 2026-11-10 08:11 UTC).  The store keeps the compiled program the agent runs, and a restart after a graceful exit may load a new version of it: the state is restored under the new version when every procedure called by a goal of the resolvent is defined in it with the same type identity, and otherwise the update is refused and the agent restarts under the version it exited under (IGLP 61f3283; [StoredProgram]).  Until 2026-11-08 a state saved under other code than the program compiled to was refused, and the restart threw.
library;

import 'dart:async';
import 'dart:collection';
import 'dart:io';
import 'dart:typed_data';

import 'package:glp_runtime/engine/glp_engine.dart';
import 'package:glp_runtime/engine_v2/code_image.dart' show CodeImage;
import 'package:glp_runtime/engine_v2/interp.dart'
    show ByteRunner, codeArtefactFromProgram;
import 'package:glp_runtime/runtime/runtime.dart';
import 'package:glp_runtime/runtime/body_kernels.dart' show formatGroundTerm;
import 'package:glp_runtime/runtime/scheduler.dart';
import 'package:glp_runtime/runtime/terms.dart' as rt;
import 'package:glp_runtime/runtime/external_io.dart';
import 'package:glp_runtime/runtime/saved_state.dart';
import 'package:glp_runtime/runtime/machine_state.dart' show GoalId, GoalRef;
import 'package:glp_runtime/wire/artefact.dart' show Artefact;
import 'package:glp_runtime/wire/codec.dart' show bytesEqual;
import 'package:glp_runtime/wire/instruction_codec.dart' show encodeCode;
import 'package:glp_runtime/multiagent/agent_state_store.dart';
import 'package:glp_runtime/multiagent/stored_program.dart';
import 'package:glp_runtime/analysis/type_checker/type_identity.dart'
    show TypeIdentityTables;
import 'package:glp_runtime/multiagent/mad_context.dart';
import 'package:glp_runtime/multiagent/message_queue.dart' show OutboundMessage;
import 'package:glp_runtime/multiagent/glp_network.dart';
import 'package:glp_runtime/multiagent/identity.dart'
    show LayerSigner, PersonIdentity;
import 'package:glp_runtime/multiagent/simulation_network.dart';
import 'package:glp_runtime/multiagent/boot_loader.dart' show PersonGoal;

/// Agent runtime encapsulating GLP execution, madGLP context, and I/O.
///
/// Usage:
/// 1. Create with the agent's id and the path of its one program, which
///    defines agent/2, and with the agent's [GlpNetwork] and key pair where it
///    runs over a given one
/// 2. Set callbacks: onUserOutput, onOutput, onLog, onSendMadMessage
/// 3. Call initialize() to compile and start
/// 4. Call injectUserInput(act) with each of the person's acts, a ground term
/// 5. In the simulation, call onMadMessageReceived(from, payload) for network
///    messages; a given network delivers its own
///
/// Given a [stateStore], the agent's local state is saved when the host calls [save], at a graceful exit of its application, and a host made again over the same store goes on from it; made again after a crash, it starts the agent afresh in the next incarnation.
class AgentRuntime {
  /// The host's handle on the agent: its name in the simulation, which names
  /// agents symbolically, and its tag in the log.  Over a given network the
  /// agent's name is its key ([name]).
  final String agentId;

  /// The path of the one program the agent runs: a directory with a self.glp,
  /// linked whole, or a self-contained module file (TGLP, def:program).
  final String program;

  final String rootSelfGlpPath;

  /// The person scripted in GLP at this agent, where the agent is booted by a
  /// boot file: the person goal is posted on the agent's person channel, in
  /// place of the host's injector and send_to_user/1, beside the one initial
  /// goal `agent(ch(_?,_), ch(_?,_))` (IGLP, Implementation Notes, "Boot":
  /// "the runtime runs P there in the person's place, its writes being the
  /// person's input"), as the simulation's isolate posts it.  Null where the
  /// person is the person, whose acts the host injects.
  final PersonGoal? person;

  /// The boot file's own module, in the boot form: the boot source with its
  /// boot clause stripped, loaded on top of the program as the simulation's
  /// isolate loads it (IGLP, Implementation Notes, "Boot": "what remains of
  /// the file is an ordinary module"), checked in the scope of [bootPath]
  /// ("The scope a boot source is checked in").  Null where the program is
  /// the whole.
  final String? bootSource;
  final String? bootPath;

  // Callbacks set by UI layer
  /// The agent's transcript, line by line: its own notes and, marked `< `,
  /// each element its program emits to the person, as a terminal shows it
  /// ([formatGroundTerm]).  No screen reads it: a screen is handed the term
  /// itself, by [onUserOutput].
  void Function(String line)? onOutput;

  /// The person's bridge: each element the agent's program emits to its
  /// person by send_to_user/1, handed over whole, a ground term (GLP-Spec
  /// appendix-guards.tex, "Output to the person": send_to_user(Stream) "emits
  /// each element of Stream to the person operating the agent").  Until
  /// 2026-10-11 a screen had only [onOutput]'s line, and parsed it.
  void Function(rt.Term term)? onUserOutput;
  void Function(String tag, String message)? onLog;
  Future<void> Function(String destination, Uint8List payload)? onSendMadMessage;

  /// Connectivity callbacks surfaced from the networking seam, with the
  /// parameters of [GlpNetwork]'s (GNA, "Connection and Reachability" and
  /// "Concepts and Principles", Discovery). The coordinator forwards router
  /// events via [onConnectivityEvent].
  void Function(PubKey pk, Underlay underlay, Application? application)?
      onPeerConnected;
  void Function(PubKey pk, Underlay underlay)? onPeerDisconnected;
  void Function(PubKey pk, ProximityUnderlay underlay)? onPeerDiscovered;
  void Function(PubKey pk, ProximityUnderlay underlay)? onPeerLost;

  /// This agent's Ed25519 key pair, for the simulation's layer the host builds
  /// where it is given no network: provided by the coordinator, or, where it
  /// is not, read from [stateStore], or made when the host spawns the agent,
  /// before anything is compiled or sent, from the SHA-256 of the clock, the
  /// device's hardware identifiers and the persona's name, [agentId], combined
  /// by exclusive or, and saved in [stateStore] (IGLP 07a2b00, Implementation
  /// Notes, "Boot").  It is handed to that layer at its instantiation, which
  /// holds it and signs with it, and the runtime keeps no copy of the private
  /// key beyond that (the GLP paper f265fec, "Identity and signature"; IGLP
  /// 07a2b00, "The contract": "the runtime supplies the key pair to the layer
  /// when it instantiates it, the layer keeping it unchanged for its
  /// lifetime").  Over a given network the layer was instantiated with the
  /// pair by the embedding application and holds it, the runtime takes its
  /// public key from the layer, and none is given here; a pair given must be
  /// the layer's.  Until 2026-11-10 a host over a given network handed the
  /// pair, private half included.
  final ({PubKey pub, Uint8List priv})? keyPair;

  /// The shared identifier–key directory of the simulation. Provided by the
  /// coordinator, or built lazily (deterministic routing keys) when absent.
  /// Unused over a given network, which names agents by key.
  final NetworkDirectory directory;

  /// The networking layer the host was given, or null, and the host builds
  /// the simulation's.
  final GlpNetwork? givenNetwork;

  /// Where the agent's local state is kept across a graceful exit of its
  /// application, and its key pair and incarnation across a crash, or null, and the agent keeps none (IGLP, Implementation
  /// Notes, "Persistence").  The embedding application gives it, as it gives
  /// the layer the file of its queue.
  final AgentStateStore? stateStore;

  /// The app installed on the device, its developer, its name and its version
  /// number, as the host names it at this start; null where it names none, as
  /// the simulation does.  The store keeps it with the compiled program, and
  /// `self_app/2` assigns it as I, and as R, the app whose program the agent
  /// runs, at every start but one that refused an update: R is the app the
  /// host names at this start, and nothing saved is read for it, though the
  /// host give a compiled program or the store keep one saved with another
  /// app or with none (IGLP a19eb54, madglp-spec.tex, Seam Predicates:
  /// "self_app assigns R app(D, N, V) for the app whose program the agent
  /// runs, ... and I the same for the app installed on the device, the two
  /// differing after an update the runtime refused"; GLP T20, 2026-12-10
  /// 12:46 UTC).  Where a restart refused an update, R is the app the store
  /// keeps with the program it runs ([_setUp]'s runsKept, which an update taken sets up again with the installed app).
  final Application? installedApp;

  /// The simulation's coordinator is told that the message of [messageId] is acknowledged: the simulation's layer, which the host builds where it is given none, hands its `acknowledge(messageId)` here ([SimulationNetworkClient.acknowledgeToRouter]).  The runtime acknowledges a message once the cycle that applied it is complete (IGLP d70ec2e, Implementation Notes, "Persistence": "a delivered message acknowledged to the layer, in the cycle that makes or applies it"), by the layer's [GlpNetwork.acknowledge] (GNA, Section 2.9); over a given network the layer is told, and this is not called.  Until 2026-11-03 [GlpNetwork] had no `acknowledge`, and this was the runtime's one call, which a host was to bind to the layer's and none did.
  void Function(String messageId)? onDelivered;

  // Runtime state
  /// The engine the agent runs in: made at [initialize].
  GlpEngine? _engine;

  /// The key pair the agent runs under, fixed at [initialize].
  ({PubKey pub, Uint8List priv})? _kp;

  /// The identity of the code the agent's goals run, which a saved state is
  /// held to at restart: its program counters index this code.
  Uint8List? _programIdentity;

  /// The code the agent's goals run ([_image]), as the bytes of its artefact
  /// ([_code]), and the program's module value, which its goals carry and
  /// `self_module` returns: [program]'s compilation, or, after a refused
  /// update, the program the agent terminated under, which its store keeps.
  CodeImage? _image;
  Uint8List? _code;
  rt.ModuleTerm? _appModule;

  /// The compiled program the agent runs, where it was given one or the store
  /// kept it; null where the agent compiled its program.
  StoredProgram? _ran;


  /// The program the agent runs is a new version the store does not keep yet: an update was taken ([_restoreSaved]), and the new version is kept with the first state saved under it ([save]), so that a state the store holds is always of the program it keeps, or of the one [program] compiles to.
  bool _programToKeep = false;

  /// The application is suspended: the host called [save], at a graceful exit of the application or, on a phone, when it goes to the background, and the agent takes no event until the host calls [resume] (IGLP eb40e65, Definition "Graceful Exit, Crash": an application exits gracefully "after the runtime has saved the local state of its agent, the agent having taken no transition since the save"; Persistence, When: "after the save the agent takes no event until the application resumes").  The events that arrive wait in [_events].
  bool _suspended = false;

  /// Whether the application is suspended ([save], [resume]).
  bool get suspended => _suspended;

  /// The application is in the background, and Android keeps it awake there
  /// ([keepAwake]).  The agent takes events there, and saves its state after
  /// each: "After that save the runtime hands the messages of the event to the
  /// layer, and acknowledges the event's message" (CGLP 64ab44d, Persistence,
  /// When; [_leave]).  So the running
  /// mark is clear, and an application that ends during an event restarts from
  /// the state before it, the layer delivering its message again.
  bool _awake = false;

  /// Whether the application is awake in the background ([keepAwake]).
  bool get awake => _awake;

  /// Whether the running mark is set in the store, as far as this start knows.
  bool _marked = false;

  /// The messages applied and not yet acknowledged to the layer: awake in the
  /// background, those of the events since the last save.
  final List<String> _applied = [];

  /// The next try of a save that failed, awake in the background.
  Timer? _saveAgain;

  /// How long after a save that failed the runtime tries again, where no event
  /// comes before.
  static const _saveAgainAfter = Duration(minutes: 1);

  /// Whether the running mark was set in the store at this start, so that the restart was one after a crash (IGLP 3923073, Definition "Restart after a Crash"; Persistence, Restart), or the saved state was lost (Failure): the agent started afresh in the next incarnation.
  bool get restartedAfterCrash => _restartedAfterCrash;
  bool _restartedAfterCrash = false;

  /// The agent is disposed: it takes no event, saves nothing and hands nothing to the layer ([dispose]).
  bool _disposed = false;

  /// The events waiting for their cycle, in order of arrival, each with the
  /// completer of whoever submitted it.
  final Queue<(_AgentEvent, Completer<void>)> _events = Queue();

  /// The saves and the resumptions the host asked for, in the order it asked
  /// ([save], [resume]): the next is taken after the cycle in hand, ahead of
  /// the events in [_events], suspended or not, so that how long a save waits
  /// does not depend on how many events wait (audit issue 339).
  final Queue<(_HostRequest, Completer<void>)> _hostRequests = Queue();

  /// The completers of the events a save bound out of [_events]
  /// ([_bindWaiting]), completed once the goals they woke are reduced.
  final List<Completer<void>> _boundAtSave = [];

  /// A cycle is being taken, or one is scheduled to be.
  bool _pumping = false;

  /// Whether the agent's local state stands, its start's own event the first
  /// taken ([_begin]).  Until then no event is taken and no save is made: the
  /// layer delivers the messages it kept as soon as the runtime listens to it,
  /// while the saved state is still being read, and a message applied before
  /// the state stands is applied to nothing, and acknowledged.
  bool _begun = false;

  /// Whether the application is in the background, where a phone started it
  /// ([initialize]), from that start until [resume].
  bool _inBackground = false;

  /// The start of the agent, where the application is in the background and
  /// the start waits until it comes to the screen ([_startWhenShown]).
  Future<void> Function()? _waitingStart;

  GlpRuntime? _runtime;
  MadContext? _ctx;
  Scheduler? _scheduler;
  InputInjector? _userInput;
  InputInjector? _netInput;
  bool _initialized = false;

  // Stats
  int goalCount = 0;
  int heapVars = 0;
  int wpSize = 0;
  int mpSize = 0;

  /// Whether set_clock/1 may set this agent's clock (the GLP paper,
  /// appendix-guards, "Clock access (now/1, set_clock/1)"): not on a
  /// smartphone, which is what this class runs; a test that sets the date
  /// says so.
  final bool clockSettable;

  /// The compiled program the host gives the agent to run in place of
  /// [program]'s source (IGLP, Implementation Notes, "Boot": "A host may give
  /// an agent, at its start, the compiled program it runs in place of the
  /// program's source: a module value, which the loader verifies as it
  /// verifies a module the agent adopts, and whose certificate's key the host
  /// accepts; the agent runs it and compiles nothing").  The host accepts the
  /// key by giving the program; the agent verifies the module's certificate
  /// ([_verifyCompiled]).  Null where the agent compiles [program].
  final StoredProgram? compiled;

  /// Whether [compiled] is the host's own program: "The host's own program may
  /// have no certificate, since it may call an OS-privileged predicate.  That
  /// program is compiled when the host is built, and is a part of the host, as
  /// the runtime is.  The loader verifies only that the program's body hashes
  /// to the compiled identity" (IGLP, Implementation Notes, Boot).  A host sets
  /// it only for a program of the package it was installed as, never for one
  /// that came over the network or from a file a person chose: such a program
  /// runs only under a certificate that verifies.
  final bool compiledIsHostsOwn;

  AgentRuntime({
    required this.agentId,
    required this.program,
    required this.rootSelfGlpPath,
    this.person,
    this.bootSource,
    this.bootPath,
    this.keyPair,
    NetworkDirectory? directory,
    GlpNetwork? network,
    this.stateStore,
    this.installedApp,
    this.clockSettable = false,
    this.compiled,
    this.compiledIsHostsOwn = false,
  })  : directory = directory ?? NetworkDirectory(),
        givenNetwork = network {
    if (network == null) return;
    // The layer was instantiated with the agent's key pair (IGLP 07a2b00, The
    // contract), holds the private key and signs with it (GNA, decision 39;
    // the GLP paper f265fec, "Identity and signature"), and gives out its
    // public key: the runtime takes its key from the layer, signs by it, and
    // keeps no private key.  A host that still hands the pair must hand the
    // layer's.
    final kp = keyPair;
    if (kp == null) return;
    if (kp.pub != network.getIdentity()) {
      throw ArgumentError('agent $agentId was given the key pair of '
          '${kp.pub.hex} and a network whose key is '
          '${network.getIdentity().hex}: an agent has one key, its name');
    }
  }

  /// The agent's name in madGLP: its key, as 64 lowercase hex characters,
  /// over a given network (IGLP, Remark "Agent Names"), and [agentId] in the
  /// simulation, whose agent names are symbolic --- "symbolic agent names are
  /// the simulation realisation's choice".  It is the anchor of every global
  /// name the agent creates.
  String get name =>
      givenNetwork?.getIdentity().hex ?? agentId.toLowerCase();

  /// Deterministic routing key for [id], in the simulation only: returns the
  /// directory entry if present, otherwise derives a stable 32-byte key and
  /// registers it. Routing-only — the signing identity is the agent's real
  /// [keyPair].  Over a given network no key is made up: the agent's name is
  /// its key, and a destination is the key it names.
  PubKey _pkFor(String id) {
    final existing = directory.pkOf(id);
    if (existing != null) return existing;
    final src = id.codeUnits;
    final bytes = Uint8List(32);
    for (var i = 0; i < 32; i++) {
      bytes[i] = src.isEmpty ? 0 : (src[i % src.length] + i * 7) & 0xff;
    }
    final pk = PubKey(bytes);
    directory.register(id, pk);
    return pk;
  }

  /// Forward a router connectivity event to this client's callbacks.  A
  /// connection is attested with [application], the app the harness names
  /// (IGLP 4a9ad28, "Simulation realisation": the router "reports every peer
  /// attested with the app the harness names, its developer, name and
  /// version"), so peer_app/2 assigns app(D, N, V); where the harness names
  /// none the connection is unattested.  A discovery is over a proximity
  /// underlay, the PAN throughout (IGLP, "Simulation realisation").  Each is
  /// A discovery and a loss are recorded for the nearby declarations
  /// ([MadContext.peerDiscovered], [MadContext.peerLost]; GNA cfbfeac,
  /// Section 3.1, onPeerDiscovered and onPeerLost), as the router decides
  /// them (IGLP 45fabfc, "Simulation realisation"), each presence an event
  /// cycle of its own ([MadContext.presenceSink]).
  void onConnectivityEvent(
      PubKey peer, Underlay underlay, ConnectivityEvent event,
      {Application? application}) {
    switch (event) {
      case ConnectivityEvent.connected:
        _ctx?.peerConnected(peer, underlay, application);
        onPeerConnected?.call(peer, underlay, application);
      case ConnectivityEvent.disconnected:
        _ctx?.peerDisconnected(peer, underlay);
        onPeerDisconnected?.call(peer, underlay);
      case ConnectivityEvent.discovered:
        final proximity = ProximityUnderlay.values.byName(underlay.name);
        _ctx?.peerDiscovered(peer, proximity);
        onPeerDiscovered?.call(peer, proximity);
      case ConnectivityEvent.lost:
        final proximity = ProximityUnderlay.values.byName(underlay.name);
        _ctx?.peerLost(peer, proximity);
        onPeerLost?.call(peer, proximity);
    }
  }

  bool get initialized => _initialized;

  /// The agent's public key, once [initialize] has made or been given it: the
  /// given layer's, or the pair's the host builds the simulation's layer with.
  PubKey? get publicKey =>
      givenNetwork?.getIdentity() ?? _kp?.pub;

  /// The agent's public key after [initialize].
  PubKey get _selfKey => publicKey!;

  /// Whether [initialize] booted the agent afresh, its first start, and did
  /// not restore it from the state its [stateStore] holds (IGLP,
  /// Implementation Notes, "Boot": "At the agent's first start the
  /// application sends on the person channel the act that starts its
  /// program").
  bool get firstStart => _firstStart;
  bool _firstStart = false;

  /// Where [initialize] restored the agent's state under a new version of its
  /// program: "A restart may load a new version of the agent's program ...
  /// The local state is then restored under the new version when every
  /// procedure called by a goal of the resolvent is defined in the new
  /// version with the same type identity" (IGLP 61f3283, madglp-spec.tex,
  /// Termination and Restart).
  bool get updated => _updated;
  bool _updated = false;

  /// Where [initialize] refused an update, the refusal: "otherwise the update
  /// is refused, and the agent restarts under the version it terminated
  /// under" (IGLP 61f3283, Termination and Restart).  The agent then runs the
  /// program its store keeps.  Null where no update was refused.
  UpdateRefusal? get updateRefusal => _updateRefusal;
  UpdateRefusal? _updateRefusal;
  GlpRuntime? get runtime => _runtime;

  /// The app whose program the agent runs, which the layer attests to the
  /// agent's peers: the installed app, or, where a restart refused an update,
  /// the app the store keeps with the program the agent runs (IGLP 59c40e2,
  /// Implementation Notes, "The contract": "the version it attests being the
  /// one the runtime gives it, that of the program the agent runs").  Null
  /// before [initialize], and where the host gave no app.
  Application? get runningApp => _runtime?.selfApps?.running;
  MadContext? get ctx => _ctx;

  String get _tag => agentId.toUpperCase();

  void _log(String message) {
    onLog?.call(_tag, message);
  }

  /// Whether the run is traced: only where its trace is read, by [onLog].
  /// The trace writes every goal reduced as text, which costs most of a run's
  /// time; an agent no one logs runs untraced.
  bool get _tracing => onLog != null;

  void _output(String text) {
    onOutput?.call(text);
  }

  void updateStats() {
    if (_runtime != null && _ctx != null) {
      heapVars = _runtime!.heap.HP;
      wpSize = _ctx!.wp.globalizeEntryCount + _ctx!.wp.localizeEntryCount;
      mpSize = _ctx!.mp.totalLength;
    }
  }

  // =========================================================================
  // INITIALIZATION
  // =========================================================================

  /// Start the agent (IGLP eb40e65, Implementation Notes, "Persistence", Restart and Failure).  Where its [stateStore] holds a saved state and the running mark is clear, the start follows a graceful exit, and the agent goes on from that state (Definition "Restart": "the local state s_p of p at restart is its local state at the exit"), the restart's cycle handing to the layer the messages that state holds undelivered ([_Resume]).  Where the mark is set, the start follows a crash, and where the saved state cannot be read or restored it is lost and the agent starts as after a crash: the saved state is discarded, the incarnation the store keeps is incremented and written to the store at once, and the agent is booted afresh in it, under the key pair the store keeps ([_restartAfterCrash]; Definition "Restart after a Crash").  Otherwise, at a first start, the agent is booted in incarnation 1.  The boot is the agent's first event cycle.
  ///
  /// [inBackground] says that a phone started the application in the
  /// background.  Then "the agent takes no event while the application is in
  /// the background, also when the phone starts it there", and the running mark
  /// is set "before the agent takes an event" (IGLP 585c476, Implementation
  /// Notes, "Persistence", When).  So this
  /// reads the state, under which [runningApp] stands and the layer has the
  /// agent's declarations, and changes nothing in the store.  The agent starts
  /// at [resume], and an end before that leaves the store as it was.
  ///
  /// [awake] says that the application is in the background and Android keeps
  /// it awake there: the agent starts, and takes events as [keepAwake] says.
  Future<void> initialize(
      {bool inBackground = false, bool awake = false}) async {
    _inBackground = inBackground && !awake;
    _awake = awake && stateStore != null;
    _log('INIT: Starting');
    // The agent's key pair, for the simulation's layer: provided, or the one
    // its store keeps, or made now, at the agent's spawn, before anything is
    // compiled or sent, from the SHA-256 of the clock, the device's hardware
    // identifiers and the persona's name, and kept (IGLP 07a2b00,
    // Implementation Notes, "Boot").  The layer is given it and signs; the
    // engine signs by the layer, so the certificate its compiler writes,
    // self_key/1 and sign/3 are all under it ([_setUp]).
    final store = stateStore;
    // Over a given network the layer holds the pair, and the runtime makes
    // and keeps none; it keeps no copy of the private key beyond handing the
    // store's key pair to the simulation's layer at its instantiation
    // (the GLP paper f265fec, "Identity and signature"; IGLP 07a2b00, "The
    // contract").
    _kp = keyPair ??
        (givenNetwork != null
            ? null
            : store != null
                ? await keptKeyPair(store, agentId)
                : PersonIdentity.forPersona(agentId).keyPair);

    final saved = await store?.load();
    // The running mark: set at every start and resumption and cleared by the
    // save, so "a start that finds the mark set follows a crash" (IGLP
    // 3923073, Persistence, When and Restart).
    final crashed = store != null && await store.loadRunning();
    _marked = crashed;
    _setUpProgram();
    if (crashed) {
      return _startWhenShown(() => _startAfresh(crashed: true, saved: saved));
    }
    if (saved == null) return _startWhenShown(_startAfresh);
    if (!await _restoreOrLose(store!, saved)) {
      // The state is lost: "the runtime reports it and starts the agent as
      // after a crash" (IGLP 3923073, Persistence, Failure).
      return _startWhenShown(() => _startAfresh(crashed: true));
    }
    _log('INIT: restored the state saved at termination '
        '(${saved.length} bytes), GQ=${_runtime!.gq.length}');
    // The layer starts empty at every launch, and at a restart the runtime
    // makes every declaration the store holds to it again before any goal
    // of the agent is reduced; the program does not declare again (IGLP
    // 0c77e47, Implementation Notes, "Persistence").  Until 2026-11-08 the
    // store kept the places and nearby declarations alone and told the new
    // layer none, so a restarted agent's layer knew no peer, trust level
    // or place.
    // The agents the program was told are nearby or connected are taken
    // off first, their presences and sessions having ended with the
    // application (audit issue 339).
    _ctx!.takeOffPresent();
    final redeclared = _ctx!.declareStandingToLayer();
    _log('INIT: ${redeclared.length} standing declarations made to the '
        'layer again');
    _output('[INIT] Restored the agent\'s saved state');
    return _startWhenShown(_goOnFromSaved);
  }

  /// Make the agent's [start] now, or, where the application is in the
  /// background, at [resume].
  Future<void> _startWhenShown(Future<void> Function() start) async {
    if (!_inBackground) return start();
    _waitingStart = start;
    _log('INIT: the application is in the background, and the agent starts '
        'when it comes to the screen');
  }

  /// The restart after a graceful exit, the state it saved restored.
  Future<void> _goOnFromSaved() async {
    final store = stateStore!;
    await store.saveIncarnation(_ctx!.incarnation);
    if (!_awake) await _mark(store);
    await _begin(const _Resume());
    // The person's screen is not part of the local state: at a restart the
    // runtime grants refresh, an Input addressed to no construct, in the
    // person's place, once, and the dispatcher has every construct draw
    // again what it last drew, so the screen is drawn from the restored
    // state (IGLP 7a25ff8, madglp-spec.tex, the paragraph after Definition
    // "Restart"; vGLP d433f71, Section 6.3: "Input(T) ::= input(Integer,
    // Path, T) ; refresh", "a gesture grants refresh, as does the runtime
    // when it restarts the agent from its saved state").  The runtime keeps
    // no draw.  It grants it where it holds the person writer, the person
    // being the person; a person scripted in GLP holds it in the runtime's
    // place.
    if (person == null && _userInput != null) {
      _log('USER_INPUT: refresh, granted at the restart');
      await _submit(_Input(refreshGrant));
    }
    _initialized = true;
    updateStats();
  }

  /// The first start, or, where the application [crashed], the restart after
  /// the crash, [saved] being the state the store holds.
  Future<void> _startAfresh({bool crashed = false, Uint8List? saved}) async {
    final store = stateStore;
    if (crashed) await _restartAfterCrash(store!, saved);
    // The store keeps the compiled program the agent runs (IGLP 61f3283,
    // "Persistence"), the version a later restart refusing an update
    // restarts it under.
    if (store != null) await _keepProgram(store);
    if (store != null) {
      await store.saveIncarnation(_ctx!.incarnation);
      if (!_awake) await _mark(store);
    }
    await _begin(const _Boot());
    _firstStart = true;
    _initialized = true;
    updateStats();
  }

  /// The restart after a crash (IGLP 3923073, Definition "Restart after a
  /// Crash": the local state "is its initial local state, with e_p one above
  /// the incarnation p crashed in"; Persistence, Restart: "The runtime then
  /// discards the saved state, increments the incarnation and writes it to the
  /// store at once, so that a second crash opens a further incarnation.  It
  /// starts the agent afresh, under the key pair the store keeps").  The
  /// incarnation is opened before the boot allocates a name, and is written
  /// before the state [saved] is discarded.
  Future<void> _restartAfterCrash(
      AgentStateStore store, Uint8List? saved) async {
    _restartedAfterCrash = true;
    final crashedIn = await store.loadIncarnation() ??
        await _incarnationOf(store, saved) ??
        1;
    _ctx!.startInIncarnation(crashedIn + 1);
    // Set also where the state was lost with the mark clear, so that an end
    // before the boot is a crash too.
    await _mark(store);
    await store.saveIncarnation(_ctx!.incarnation);
    await store.discard();
    _log('INIT: the agent restarts after a crash: the saved state is '
        'discarded, and it starts afresh in incarnation '
        '${_ctx!.incarnation}');
    _output('[INIT] The agent restarts after a crash, afresh, in incarnation '
        '${_ctx!.incarnation}');
  }

  /// The incarnation in the state [saved], for a store written before the
  /// store kept the incarnation beside the state; null where there is no such
  /// state or it cannot be read.  The state is restored to read it, and the
  /// agent is set up again.
  Future<int?> _incarnationOf(AgentStateStore store, Uint8List? saved) async {
    if (saved == null || !await _restoreOrLose(store, saved)) return null;
    final incarnation = _ctx!.incarnation;
    _updateRefusal = null;
    _updated = false;
    _programToKeep = false;
    _setUpProgram();
    return incarnation;
  }

  /// Restore the state [saved] the store holds ([_restoreSaved]); true where it is restored.  A saved state the runtime cannot read or cannot restore --- written under an earlier format of the store, under a program the store no longer keeps, or otherwise unreadable --- is lost: the runtime reports it, on [onLog] as `[ERROR]` and to the person, and this returns false (IGLP 3923073, Implementation Notes, "Persistence", Failure: "If the runtime cannot read or cannot restore the saved state, as one written under an earlier format of the store, or under a program the store no longer keeps, the state is lost: the runtime reports it and starts the agent as after a crash", [_restartAfterCrash]).  A state of another agent, of another name or key, is no state of this one and is not read: the restart throws, as until 2026-11-10 every unreadable state did ([SavedStateOfAnotherAgent]).
  Future<bool> _restoreOrLose(AgentStateStore store, Uint8List saved) async {
    try {
      await _restoreSaved(store, saved);
      return true;
    } on SavedStateOfAnotherAgent {
      rethrow;
    } on Object catch (e) {
      if (e is! SavedStateFormatException &&
          e is! StateError &&
          e is! RangeError &&
          e is! FormatException) {
        rethrow;
      }
      _log('[ERROR] the saved state cannot be read, and is lost: $e; the '
          'agent starts as after a crash, under its key pair');
      _output('[ERROR] The agent\'s saved state cannot be read and is lost; '
          'the agent starts as after a crash');
      // Whatever the failed restore left in the engine goes with it.
      _updateRefusal = null;
      _updated = false;
      _programToKeep = false;
      _setUpProgram();
      return false;
    }
  }

  /// Set the agent up under the program it is to run: the compiled program
  /// its host gave it, verified, where it gave one, and else [program]'s
  /// compilation.
  void _setUpProgram() {
    final given = compiled;
    if (given != null) _verifyCompiled(given, hostsOwn: compiledIsHostsOwn);
    _setUp(stored: given);
  }

  /// The loader's first step on the module of a compiled program the host
  /// gave (IGLP, Code Format, "Loader"): the body hashes to the certificate's
  /// compiled identity, and the certificate's signature verifies under the
  /// key it carries ([Artefact.certificateRefusal], as run/3 asks
  /// it).  A program with no certificate is refused, unless it is the host's
  /// own ([compiledIsHostsOwn]); its body hashes to its compiled identity all
  /// the same.  And the code the agent runs is that module's code linked with the
  /// root's, as every program's is ([GlpEngine.combinedProgram]): each
  /// procedure the module compiles is compiled there to the same
  /// instructions, encoded with the procedures they call by name, the two codes
  /// differing only in where the root's procedures and the kernels stand in
  /// the table of symbols.
  static void _verifyCompiled(StoredProgram given, {required bool hostsOwn}) {
    final module = given.module;
    if (module == null) {
      throw ArgumentError('the compiled program given holds no module, so '
          'there is no certificate to verify');
    }
    final artefact = module.artefact as Artefact;
    final refusal = hostsOwn && artefact.certificate.isRefused
        ? artefact.bodyRefusal
        : artefact.certificateRefusal;
    if (refusal != null) {
      throw ArgumentError('the compiled program given is not run: $refusal');
    }
    final runs = {
      for (final sym in Artefact.fromBytes(given.code).symbols.reversed)
        sym.signature: sym
    };
    // A procedure's instructions, the procedures they call numbered by name,
    // so that the two codes' tables of symbols do not differ them.
    final number = <String, int>{};
    Uint8List byName(List<Object> ops) => encodeCode(ops,
        procIndexOf: (name) => number.putIfAbsent(name, () => number.length));
    var same = true;
    for (final a in artefact.symbols) {
      if (!a.compiled) continue;
      final b = runs[a.signature];
      if (b == null ||
          !b.compiled ||
          !bytesEqual(byName(a.ops), byName(b.ops))) {
        same = false;
        break;
      }
    }
    if (!same) {
      throw ArgumentError('the code of the compiled program given is not its '
          'module\'s code');
    }
  }

  /// Make the engine, load the agent's one program into it, and bind the
  /// network: everything of the agent but its local state, which the boot
  /// creates ([_boot]) or a saved state restores ([_restore]).  Given
  /// [stored], the program the store keeps, the agent runs it in place of
  /// [program]'s compilation, and nothing is compiled: the version it
  /// terminated under, where a restart refused an update (IGLP 61f3283,
  /// Termination and Restart).
  void _setUp({StoredProgram? stored, bool runsKept = false}) {
    final selfName = name; // its key over a given network ([name])
    _output('[INIT] Creating MadContext...');

    // The layer first: the one given, or the simulation's, built with the
    // agent's key pair, which it holds; the engine signs by it ([LayerSigner]),
    // so the certificate its compiler writes, self_key/1 and sign/3 are under
    // the key the agent is named by, and the runtime holds no private key
    // (the GLP paper f265fec, "Identity and signature"; IGLP 07a2b00, "The
    // contract").  Until 2026-11-10 the engine was given the key pair.
    final network = givenNetwork ?? _makeSimulationNetwork(selfName, _kp!);

    // Use GlpEngine — the ONE way to run GLP programs.
    final engine = GlpEngine(
        rootSelfGlpPath: rootSelfGlpPath, identity: LayerSigner(network));
    _engine = engine;

    // Enable madGLP mode (creates the MadContext)
    engine.enableMadGLP(agentId: selfName);
    engine.runtime.clockSettable = clockSettable;

    // Load the one program (TGLP, def:program).  A directory with a self.glp
    // is linked whole.  A self-contained module file is a program too (TGLP
    // modules.tex, "Hierarchy mirrors the file system"), linked the same way:
    // its scope is the one discovery gives it, the self.glp chain from the
    // root with the modules the chain exposes (Compilation, first step; "The
    // -expose directive").  It is no boot source, and is not checked in the
    // scope a boot source handed to the engine is (IGLP, Implementation
    // Notes, "The scope a boot source is checked in"): until 2026-10-07 it
    // was, and on this fresh engine that scope holds the chain without the
    // procedures it exposes (programs/tests/post_goal/exposed).
    _ran = stored;
    if (stored != null) {
      _code = stored.code;
      _image = stored.image;
      _appModule = stored.module;
      // The engine runs it: a goal posted to it, the initial goal at a first
      // start, is checked against its entry points and its type scope and
      // runs its code ([GlpEngine.runCompiled]).
      engine.runCompiled(stored.image,
          module: stored.module, scope: stored.typeScope);
      _log(identical(stored, compiled)
          ? 'INIT: running the compiled program the host gave; nothing is '
              'compiled'
          : 'INIT: running the program the store keeps, the version the agent '
              'terminated under, in place of $program\'s compilation');
    } else {
      if (FileSystemEntity.isDirectorySync(program)) {
        _log('INIT: Loading program from $program');
        engine.loadProgram(program);
        _log('INIT: Program loaded via program linking ($program)');
      } else {
        engine.loadFile(program);
        _log('INIT: Program loaded from the module $program');
      }
      final boot = bootSource;
      if (boot != null) {
        final path = bootPath;
        engine.loadSource(boot,
            filename: 'program',
            scope: path != null ? engine.scopeFor(path) : engine.scope);
        _log('INIT: the boot source loaded on top'
            '${path != null ? ', in the scope of $path' : ''}');
      }
      // The code the goals run, the program and the root linked as one
      // ([GlpEngine.combinedProgram]), as the engine's posting call runs it.
      _code = codeArtefactFromProgram(engine.combinedProgram);
      _image = CodeImage.fromArtefactBytes(_code!);
      _appModule = engine.appModule;
    }
    _programIdentity = codeIdentityOf(_image!);

    _runtime = engine.runtime;
    _runtime!.selfApps = (
      running: runsKept ? stored!.app : installedApp,
      installed: installedApp,
    );
    _ctx = engine.madContext;
    _log('INIT: MadContext created');

    // The _output/1 kernel's person: the bridge is handed each element whole
    // ([onUserOutput]), and the transcript shows it as a terminal does.
    _runtime!.outputTermCallback = (term) {
      onUserOutput?.call(term);
      _output('< ${formatGroundTerm(term)}');
    };

    // Networking seam (IGLP, Implementation Notes, "Networking Seam"): route
    // outgoing/incoming through the
    // agent's GlpNetwork instead of serializing OutboundMessages directly ---
    // the one given, or, where none is, the simulation's.  The wire carries
    // the opaque payload bytes only (no MessageType).
    if (givenNetwork != null) {
      _bindGivenNetwork(network);
    } else {
      _bindSimulationNetwork(network as SimulationNetworkClient);
    }

    // A place event the layer reports is an event of its own: its cycle
    // delivers it onto the place's stream, reduces, saves and sends ([_cycle]).
    _ctx!.placeEventSink = (place, event, declaration) => unawaited(
        _submit(_PlaceEvent(place, event, declaration))
            .catchError((Object _) {}));

    // The centre the layer registered a place about is an event of its own
    // likewise: its cycle keeps the centre with the place's standing
    // declaration and saves the state, so that the store holds "the places
    // with the centre each was declared about" and a restart makes "each
    // place about the centre the store holds for it" (IGLP 96cd44a,
    // Implementation Notes, "Persistence").
    _ctx!.placeCentreSink = (place, centre, declaration) => unawaited(
        _submit(_PlaceCentre(place, centre, declaration))
            .catchError((Object _) {}));

    // A presence on a nearby stream likewise: its cycle delivers it onto the
    // stream, reduces, saves and sends (IGLP b20951d, after Definition "Seam
    // Predicates": "A place event and a presence on a nearby stream are
    // bridged below the madGLP layer").
    _ctx!.presenceSink = (underlay, presence, declaration) => unawaited(
        _submit(_Presence(underlay, presence, declaration))
            .catchError((Object _) {}));

    // A reach on the reachable stream likewise (IGLP 0c77e47, after
    // Definition "Seam Predicates": "A place event and a presence or a reach
    // on a nearby or reachable stream are bridged below the madGLP layer").
    _ctx!.reachSink = (reach, declaration) => unawaited(
        _submit(_Reach(reach, declaration)).catchError((Object _) {}));

    // A change of the agent's own public address or local network likewise
    // (the GLP paper f265fec, "Networking seam": public_address(S),
    // network(S); IGLP 07a2b00, Definition "Seam Predicates").
    _ctx!.publicAddressSink = (address, declaration) => unawaited(
        _submit(_PublicAddress(address, declaration))
            .catchError((Object _) {}));
    _ctx!.networkSink = (net, declaration) => unawaited(
        _submit(_Network(net, declaration)).catchError((Object _) {}));

    // A wait's timer that fires likewise: its cycle applies the firing, which
    // wakes the goal waiting on it, reduces and performs its Sends, as a
    // delivered message's does ([GlpRuntime.waitFiredSink]).  IGLP,
    // Implementation Notes, "Event-driven execution", lists an agent's events
    // as the start, a delivered message, the person's act and a place event;
    // a fired timer is one more, a point for the paper's owner (GLP Task 5a,
    // 2026-12-17).  Its cycle is taken in turn, after the cycles before it,
    // and not while the application is suspended: a timer that fires then
    // takes effect when the application resumes, since "a suspended agent
    // takes no transition" (IGLP db0a117, Definition "Suspension,
    // Termination, Crash").  Until 2026-12-17 the firing woke the goal at
    // once, suspended or not, and nothing ran it: it waited in the queue for
    // the agent's next event.
    _runtime!.waitFiredSink = (apply) => unawaited(
        _submit(_TimerFired(apply)).catchError((Object _) {}));

    _output('[INIT] Loaded GLP program');
  }

  /// The initial start: post the entry goal and reduce.
  void _boot() {
    final engine = _engine!;
    final selfName = name;

    // The agent's initial goal, every agent's, agent(ch(_?,_),ch(_?,_))
    // (GLP-Spec maglp.tex, Definition "Multiagent GLP"), posted as
    //
    //   agent(ch(UserIn?, UserOut), ch(NetIn?, NetOut)), send_to_user(UserOut?),
    //   send_to_net(NetOut?)
    //
    // "The runtime holds the writer of the person-to-machine stream, renders
    // the machine-to-person stream to the person, holds the writer of the
    // second channel's reader as the index-0 serializer entry, and takes the
    // second channel's output as the agent's network output" (IGLP,
    // Implementation Notes, "Boot"; "a deployed agent is
    // spawned by its application with the same initial goal").  The host
    // holds UserIn's writer, to inject the person's acts, and NetIn's, the
    // index-0 serializer entry (IGLP Definition Index-0 Serializer);
    // send_to_user/1 renders the output to the person ([onUserOutput]), and
    // send_to_net/1 sends each message of the network output to the agent it
    // names (IGLP, Remark "Network Output Processing").  The engine's one
    // posting call checks the goal as a body goal against the program's
    // declarations before it runs (TGLP modules.tex, "Type-Compatible
    // Attestation Between Agents") and refuses it, throwing, where the
    // program defines no agent/2 or the goal does not check.  Until
    // 2026-11-03 the host posted an entry goal its caller named, with the
    // agent's id first and constants of the caller's.
    //
    // Where the agent is booted with a person scripted in GLP, [person], the
    // person goal holds the person channel's two ends in the host's place:
    // it reads the agent's output to the person and writes the person's
    // input, and the host holds the network's writer only (IGLP,
    // Implementation Notes, "Boot": "the runtime runs P there in the
    // person's place, its writes being the person's input").  One initial
    // goal either way.
    final personGoal = person;
    final goalText = personGoal == null
        ? 'agent(ch(UserIn?, UserOut), ch(NetIn?, NetOut)), '
            'send_to_user(UserOut?), send_to_net(NetOut?)'
        : 'agent(ch(UserIn?, UserOut), ch(NetIn?, NetOut)), '
            '${personGoal.text('UserOut', 'UserIn')}, send_to_net(NetOut?)';
    final posted = engine.postGoal(goalText,
        inputs: personGoal == null ? const ['UserIn', 'NetIn'] : const ['NetIn']);
    _log('INIT: posted $goalText');

    final netInWriter = posted.inputs['NetIn']!.currentWriterId;
    _ctx!.wp.initializeSerializerEntry(netInWriter);
    _log('INIT: Serializer entry initialized, netIn=$netInWriter');

    // The person-to-machine stream (Dart injects ground terms), and the network
    // input stream (receives from MadContext).
    _userInput = posted.inputs['UserIn'];
    _netInput = posted.inputs['NetIn'];

    // The scheduler over the code image the goal was posted on.
    _scheduler = posted.scheduler..traceSink = (line) => _log('GLP: $line');
    final main = posted.scheduler.runners['main'];
    if (main is! ByteRunner) {
      throw StateError('the entry goal was posted on no code image');
    }
    if (!bytesEqual(codeIdentityOf(main.image), _programIdentity!)) {
      throw StateError('the entry goal was posted on other code than the '
          'program compiles to');
    }

    _output('[GOAL] Started agent(ch(_?,_),ch(_?,_)) at $selfName'
        '${person == null ? '' : ', its person ${person!.functor}'}');
    _log('INIT: GQ length before initial run: ${_runtime!.gq.length}');
  }

  /// Go on from the saved state [bytes], which the store holds, under the
  /// program [initialize] compiled, or the program the store keeps (IGLP
  /// 61f3283, madglp-spec.tex, Termination and Restart; Implementation Notes,
  /// "Persistence").  A state saved under the code [program] compiles to is
  /// restored under it.  A state saved under other code is saved under the
  /// version the store keeps, and the restart loads a new version: "The local
  /// state is then restored under the new version when every procedure called
  /// by a goal of the resolvent is defined in the new version with the same
  /// type identity; otherwise the update is refused, and the agent restarts
  /// under the version it terminated under."  So the state is restored under
  /// the kept version, and its goals' procedures are compared
  /// ([_compareVersions]); where each is defined in the new version with the
  /// same type identity, the state is restored again under the new version,
  /// each goal's program counter the entry of its procedure there, and the
  /// next save keeps the state and the new version in one step
  /// ([AgentStateStore.saveWithProgram]); otherwise the agent runs the kept
  /// version, and [updateRefusal] says why.  Throws
  /// where the state is another agent's, of another key, or saved under code
  /// that is neither [program]'s compilation nor the program the store keeps.
  Future<void> _restoreSaved(AgentStateStore store, Uint8List saved) async {
    final savedUnder = StateReader(saved).programIdentity;
    final keptBytes = await store.loadProgram();
    final kept =
        keptBytes == null ? null : StoredProgram.fromBytes(keptBytes);
    // The same program is the same code and the same module: a new version
    // that changes a type and not the code has the code's identity and
    // another module, and is an update, compared by type identity (IGLP,
    // Implementation Notes, "An update").  Until 2026-11-09 the code's
    // identity alone was compared, and such a version took the path of the
    // program the state was saved under, whose restore then threw on the
    // module (Cloud #10, Code_inbox 2026-11-09 14:39 UTC, point 3).
    final sameModule = kept == null ||
        !bytesEqual(kept.identity, savedUnder) ||
        _sameAppModule(kept.module, _appModule);
    if (bytesEqual(savedUnder, _programIdentity!) && sameModule) {
      _restore(saved);
      if (kept == null || !bytesEqual(kept.identity, _programIdentity!)) {
        await _keepProgram(store);
      }
      return;
    }
    if (kept == null || !bytesEqual(kept.identity, savedUnder)) {
      throw StateError('the saved state is of another program than $program '
          'compiles to, and the store keeps no compiled program it was saved '
          'under: the program counters of its goals index code the agent '
          'does not have');
    }

    // An update: the new version, compiled by [_setUp], set aside; the state
    // restored under the version it was saved under.
    final newImage = _image!;
    final newModule = _appModule;
    _log('INIT: the saved state is of the version the store keeps, and '
        '$program compiles to a new version');
    _setUp(stored: kept, runsKept: true);
    _restore(saved);
    final programs = _runtime!.goalPrograms;
    final (:refused, :entries) = _compareVersions(
        kept, newImage, newModule, _runtime!.resolventGoals, programs);
    if (refused.isNotEmpty) {
      _updateRefusal = UpdateRefusal(refused);
      _log('INIT: the update is refused: $_updateRefusal');
      _output('[INIT] The update is refused, and the agent restarts under the '
          'version it terminated under: $_updateRefusal');
      return;
    }

    // Restored again under the new version, each goal of the program at the
    // entry of its procedure there; a goal of a module launched by run/3 runs
    // that module's code, which the update leaves as it is.
    final savedApp = kept.module;
    _setUpProgram();
    _restore(saved,
        savedUnder: savedUnder,
        savedAppModule: savedApp == null
            ? null
            : Artefact.compiledIdentityOf(
                (savedApp.artefact as Artefact).toBytes()),
        programCounter: (goal, pc) {
          if (goal == null) return pc; // a disarmed record is never woken
          final key = programs[goal];
          if (key is String && key.startsWith('module:')) return pc;
          final entry = entries[pc];
          if (entry == null) {
            throw StateError('goal $goal is at $pc, the entry of no procedure '
                'compared');
          }
          return entry;
        });
    _updated = true;
    _log('INIT: the state is restored under the new version');
    _output('[INIT] The agent\'s program is updated');
    // The new version is kept with the first state saved under it
    // ([_saveNow]): until then the store holds a state saved under the version
    // it keeps, which a restart restores under it again and compares again.
    _programToKeep = true;
  }

  /// Whether [kept], the module value of the program the store keeps, is
  /// [current], the one the program compiles to: their compiled identities
  /// are equal, or neither is.
  static bool _sameAppModule(rt.ModuleTerm? kept, rt.ModuleTerm? current) {
    if (kept == null || current == null) return kept == current;
    return bytesEqual(
        Artefact.compiledIdentityOf((kept.artefact as Artefact).toBytes()),
        Artefact.compiledIdentityOf((current.artefact as Artefact).toBytes()));
  }

  /// The procedures the goals of the resolvent [goals] call in [kept], the
  /// version a state was saved under, compared with the new version, the code
  /// [newImage] and the module [newModule] (IGLP 61f3283, Termination and
  /// Restart: "every procedure called by a goal of the resolvent is defined
  /// in the new version with the same type identity").  A goal's procedure is
  /// the one whose entry its program counter is, named as the code names it
  /// (`name/arity`, a module's procedure under the name the linking gave
  /// it); its type identity is the program's tables' (TGLP, "Type Identity";
  /// [TypeIdentityTables.procedureIdentity]).  A goal of a module launched by
  /// run/3 ([programs]) runs that module's code and is not compared.
  /// [refused] says, for each procedure that fails the condition, why;
  /// [entries] maps the entry of each procedure of [kept] to its entry in
  /// [newImage], where it is defined there.
  static ({List<String> refused, Map<int, int> entries}) _compareVersions(
      StoredProgram kept,
      CodeImage newImage,
      rt.ModuleTerm? newModule,
      Iterable<GoalRef> goals,
      Map<GoalId, Object?> programs) {
    // A signature may name more than one compiled procedure (CodeImage
    // keeps the first for a call by name): the n-th of one version is the
    // n-th of the other.
    Map<(String, int), int> bySignature(CodeImage image) {
      final seen = <String, int>{};
      return {
        for (final sym in image.symbols)
          if (sym.compiled)
            (sym.signature, seen[sym.signature] = (seen[sym.signature] ?? 0) + 1):
                sym.codeOffset,
      };
    }

    final oldEntries = bySignature(kept.image);
    final newEntries = bySignature(newImage);
    final procedureAt = {
      for (final MapEntry(:key, :value) in oldEntries.entries) value: key,
    };
    final entries = <int, int>{
      for (final MapEntry(:key, :value) in oldEntries.entries)
        if (newEntries[key] case final to?) value: to,
    };
    final oldTables = kept.tables;
    final newTables = newModule?.declaredTypes;
    final refused = <String, String>{};
    for (final goal in goals) {
      final key = programs[goal.id];
      if (key is String && key.startsWith('module:')) continue;
      final procedure = procedureAt[goal.pc];
      if (procedure == null) {
        refused['goal ${goal.id}'] = 'goal ${goal.id} is at ${goal.pc}, the '
            'entry of no procedure of the version it terminated under';
        continue;
      }
      final (signature, _) = procedure;
      if (refused.containsKey(signature)) continue;
      if (!entries.containsKey(goal.pc)) {
        refused[signature] = '$signature is not defined in the new version';
        continue;
      }
      final before = oldTables?.procedureIdentity(signature);
      final after = newTables is TypeIdentityTables
          ? newTables.procedureIdentity(signature)
          : null;
      if (before == null) {
        refused[signature] =
            '$signature has no type identity in the version it terminated '
            'under';
      } else if (after == null) {
        refused[signature] =
            '$signature has no type identity in the new version';
      } else if (before != after) {
        refused[signature] = '$signature is defined in the new version with '
            'another type identity';
      }
    }
    return (refused: refused.values.toList(), entries: entries);
  }

  /// Keep in [store] the compiled program the agent runs ([StoredProgram];
  /// IGLP 61f3283, Implementation Notes, "Persistence": "the agent's key
  /// pair, the compiled program it runs").
  Future<void> _keepProgram(AgentStateStore store) async {
    await store.saveProgram(_programBytes());
    _log('INIT: the store keeps the compiled program the agent runs');
  }

  /// The bytes of the compiled program the agent runs ([StoredProgram]).
  Uint8List _programBytes() {
    final ran = _ran;
    return (ran != null
            ? ran.ofApp(installedApp)
            : StoredProgram.compiled(_code!, _appModule,
                app: installedApp,
                files: StoredProgram.filesOf(_appModule?.directory)))
        .toBytes();
  }

  /// Go on from the saved state [bytes] under the program [_setUp] set up:
  /// the state held to the code it was saved under, [savedUnder], which is
  /// the code the agent runs unless the state is restored under a new
  /// version ([_restoreSaved]), each goal's program counter then mapped by
  /// [programCounter] and the saved module value of the program, of compiled
  /// identity [savedAppModule], standing for the new one; the local state
  /// read back into the engine's runtime and context; the host's ends of the
  /// person's and the network's input streams; and a runner for each module a
  /// goal runs.  Throws where the state is another agent's, of another key,
  /// or of other code.
  void _restore(Uint8List bytes,
      {Uint8List? savedUnder,
      Uint8List? savedAppModule,
      int Function(int? goal, int pc)? programCounter}) {
    final r = StateReader(bytes, programCounter: programCounter);
    if (r.agentName != name) {
      throw SavedStateOfAnotherAgent('the saved state is agent '
          '${r.agentName}\'s, and this agent is $name');
    }
    if (!bytesEqual(r.agentKey, _selfKey.bytes)) {
      throw SavedStateOfAnotherAgent('the saved state is of the agent of key '
          '${PubKey(r.agentKey).hex}, and this agent runs under '
          '${_selfKey.hex}: an agent has one key, which its store keeps '
          'across the termination');
    }
    if (!bytesEqual(r.programIdentity, savedUnder ?? _programIdentity!)) {
      throw StateError('the saved state is of other code than the agent '
          'runs: the program counters of its goals index other code');
    }
    r.readTables(appModule: _appModule, savedAppModule: savedAppModule);
    _runtime!.restoreState(r);
    _ctx!.restoreState(r);
    final userWriter = r.optCell();
    final netWriter = r.optCell();
    r.expectEnd();

    final heap = _runtime!.heap;
    _userInput =
        userWriter == null ? null : InputInjector(heap, 'UserIn', userWriter);
    _netInput =
        netWriter == null ? null : InputInjector(heap, 'NetIn', netWriter);
    _scheduler =
        Scheduler(rt: _runtime!, runners: {'main': ByteRunner(_image!)})
          ..traceSink = (line) => _log('GLP: $line');

    // A goal launched by run/3 runs the code of the module it was launched
    // on, by its compiled identity (module_kernels.dart): made again from the
    // module constant the goal carries.
    for (final MapEntry(key: goal, value: key)
        in _runtime!.goalPrograms.entries) {
      if (key is! String || !key.startsWith('module:')) continue;
      final module = _runtime!.getGoalModule(goal);
      if (module is! rt.ModuleTerm) {
        throw StateError('goal $goal runs module code $key and carries no '
            'module');
      }
      _runtime!.runners.putIfAbsent(
          key,
          () => ByteRunner(CodeImage.fromArtefactBytes(
              (module.artefact as Artefact).toBytes())));
    }
    _ctx!.resumePlaceEvents();
  }

  // =========================================================================
  // EVENT CYCLES
  // =========================================================================

  /// Submit [event] for its cycle, after the cycles of the events before it;
  /// completes when its cycle is complete.  The first cycle is taken once the
  /// code that submitted it has returned, since a layer may deliver from
  /// inside a call the runtime made of it, and a cycle is never started
  /// inside another.
  Future<void> _submit(_AgentEvent event) {
    if (_disposed) {
      _log('DISPOSED: $event is not taken');
      return Future.value();
    }
    final done = Completer<void>();
    _events.add((event, done));
    _startPump();
    return done.future;
  }

  /// Take the start's own [event], the boot or the restart, ahead of the
  /// events that came while the agent's local state was made or restored, and
  /// those after it.
  Future<void> _begin(_AgentEvent event) {
    final done = Completer<void>();
    _events.addFirst((event, done));
    _begun = true;
    _startPump();
    return done.future;
  }

  /// Submit [request] of the host, taken after the cycle in hand and the
  /// requests before it; completes when it is taken.
  Future<void> _submitRequest(_HostRequest request) {
    final done = Completer<void>();
    _hostRequests.add((request, done));
    _wakeRun();
    _startPump();
    return done.future;
  }

  /// Completed at the next host request, or when the agent ends, where a run
  /// waits for the agent to resume ([_turn]).
  Completer<void>? _runWaits;

  void _wakeRun() {
    _runWaits?.complete();
    _runWaits = null;
  }

  void _startPump() {
    if (_pumping) return;
    _pumping = true;
    scheduleMicrotask(() => unawaited(_pump()));
  }

  Future<void> _pump() async {
    while (true) {
      final next = _takeRequest() ?? _takeEvent();
      if (next == null) break;
      await _take(next);
    }
    _pumping = false;
  }

  Future<void> _take((_AgentEvent, Completer<void>) next) async {
    final (event, done) = next;
    if (_disposed) {
      _log('DISPOSED: $event is not taken');
      done.complete();
      return;
    }
    try {
      await _cycle(event);
      done.complete();
    } catch (e, st) {
      _log('CYCLE ERROR: $e\n$st');
      done.completeError(e, st);
    }
  }

  /// The turn a run gives the host's event loop ([Scheduler.drainAndSend]),
  /// [goalsRun] goals into it; false where the agent has ended, and the run
  /// with it.
  ///
  /// The agent takes no event in it.  A save the host asked for is made here,
  /// for the application may end before the run does: the goals still to be
  /// reduced are in the state saved, and the run goes on when the agent
  /// resumes, or after the restart ([_Resume]).
  Future<bool> _turn(int goalsRun) async {
    if (goalsRun >= _goalsToLog) {
      _log('RUN: $goalsRun goals so far, GQ=${_runtime!.gq.length}');
      _goalsToLog *= 2;
    }
    await Future<void>.delayed(Duration.zero);
    while (true) {
      final request = _takeRequest();
      if (request != null) {
        await _take(request);
      } else if (_disposed) {
        return false;
      } else if (!_suspended) {
        return true;
      } else {
        await (_runWaits ??= Completer<void>()).future;
      }
    }
  }

  /// The goals after which a run in progress is next logged.
  int _goalsToLog = _goalsToLogFirst;
  static const _goalsToLogFirst = 200000;

  /// Take the host's next request, or null where none waits, or where the
  /// agent's local state does not stand ([_begun]) or its initial start still
  /// waits: there is no state to save before it.
  (_AgentEvent, Completer<void>)? _takeRequest() {
    if (_hostRequests.isEmpty || (!_begun && !_disposed)) return null;
    if (!_disposed && _events.any((entry) => entry.$1 is _Boot)) return null;
    return _hostRequests.removeFirst();
  }

  /// Take the next event, or null where none waits, where the agent's local
  /// state does not stand yet ([_begun]), or where the agent is suspended and
  /// takes none: what arrived waits for [resume].
  (_AgentEvent, Completer<void>)? _takeEvent() {
    if (_events.isEmpty || ((!_begun || _suspended) && !_disposed)) return null;
    return _events.removeFirst();
  }

  /// Bind, before a save, what each waiting event delivers that is not
  /// delivered again, in order: the person's acts, and the layer's reports of
  /// places, presences, reaches, the public address and the network.  The
  /// goals they wake wait in the run queue, which the state saved holds, and
  /// are reduced at the resumption ([_resumeNow]) or at the restart
  /// ([_Resume]).  A message stays in [_events], not acknowledged, and the
  /// layer delivers it again if the application ends (IGLP, Implementation
  /// Notes, "Persistence"; GLP T23, 2026-12-26 16:04 UTC, on audit issue 339).
  void _bindWaiting() {
    final waiting = _events.toList();
    _events.clear();
    for (final entry in waiting) {
      final (event, done) = entry;
      switch (event) {
        case _Input() ||
              _PlaceEvent() ||
              _PlaceCentre() ||
              _Presence() ||
              _Reach() ||
              _PublicAddress() ||
              _Network():
          try {
            _bind(event);
            _boundAtSave.add(done);
          } catch (e, st) {
            _log('CYCLE ERROR: $e\n$st');
            done.completeError(e, st);
          }
        case _Boot() || _Resume() || _Retry() || _Message() || _HostRequest():
          _events.add(entry);
        case _TimerFired():
          // The state saved holds the wait and its deadline, and a restart
          // sets its timer again ([GlpRuntime.rearmRestoredWaits]).
          _events.add(entry);
      }
    }
  }

  /// One event cycle (IGLP d70ec2e, Implementation Notes, "Event-driven execution": "On each event the agent binds what the event delivers, reduces until quiescent ... and then performs its Sends"; "Persistence": "A message is handed to the layer, and a delivered message acknowledged to the layer, in the cycle that makes or applies it"): the agent applies [event], reduces and performs its Sends, waiting for the layer's answer to each ([_applyAndSend], [Scheduler.drainAndSend]), and the message it applied is acknowledged to the layer ([GlpNetwork.acknowledge]; GNA, Section 2.9), with or without a store.  The restart's cycle ([_Resume]) and a connection's ([_Retry]) apply nothing, and hand to the layer what M_p holds undelivered.  A save the host asked for is a cycle of its own ([_Save], [save]), so the state saved is one between cycles.  Until 2026-11-10 a cycle over a store saved the state before its Sends, and acknowledged a message once a state holding it applied was saved.
  Future<void> _cycle(_AgentEvent event) async {
    if (event is _Resumption) return _resumeNow();
    if (event is _Save) {
      _bindWaiting();
      _awake = false;
      final kept = await _saveNow();
      // The application exits gracefully, or on a phone goes to the
      // background: the agent takes no event from now until it resumes or
      // ends (IGLP eb40e65, Persistence, When).  The save clears the running
      // mark, so an end from here is a graceful exit; a save that fails
      // leaves it set, so the next start follows a crash (Failure).
      _suspended = true;
      final store = stateStore;
      if (kept && store != null && !_disposed) {
        try {
          await _unmark(store);
        } catch (e) {
          _log('[ERROR] the running mark was not cleared: $e; the next start '
              'restarts after a crash');
        }
      }
      _log('SUSPENDED: the agent takes no event until the application '
          'resumes');
      event.kept.complete(kept);
      return;
    }
    if (event is _KeepAwake) return _keepAwakeNow(event);
    await _applyAndSend(event);
    if (event is _Message && event.messageId.isNotEmpty) {
      _applied.add(event.messageId);
    }
    if (!_waitsToLeave) _acknowledge();
  }

  /// Acknowledge to the layer the messages the agent has applied.
  void _acknowledge() {
    for (final id in _applied) {
      _ctx?.network?.acknowledge(id);
    }
    _applied.clear();
  }

  /// Set the running mark, or clear it where it is set.
  Future<void> _mark(AgentStateStore store) async {
    await store.saveRunning(true);
    _marked = true;
  }

  Future<void> _unmark(AgentStateStore store) async {
    if (!_marked) return;
    await store.saveRunning(false);
    _marked = false;
  }

  /// Whether messages of the agent, and acknowledgements, wait for a save that
  /// failed, awake in the background ([_leave]).
  bool _waitsToLeave = false;

  /// Try again, after a minute, the save that failed.
  void _saveLater() {
    if (_disposed) return;
    _waitsToLeave = true;
    _saveAgain?.cancel();
    _saveAgain = Timer(_saveAgainAfter, () {
      unawaited(_submit(const _Retry()).catchError((Object _) {}));
    });
  }

  /// Hand the messages that the agent has made to the layer, and wait for its
  /// answers: the Sends of a cycle, made each time the agent comes to rest.
  /// Awake in the background, the state is saved first, with the messages in
  /// it.  Where the save fails nothing leaves the agent, and the save is tried
  /// again at the next event, or after a minute.  Returns the number of
  /// messages handed over.
  Future<int> _leave() async {
    if (_awake) {
      if (!await _saveAwake()) {
        _log('AWAKE: no message leaves the agent before its state is saved');
        return 0;
      }
    }
    _saveAgain?.cancel();
    _waitsToLeave = false;
    final handed = _ctx!.flushMessages();
    await _ctx!.answered();
    return handed;
  }

  /// Save the agent's local state in its store: the host's one call, made at a graceful exit of the application --- the phone app when it goes to the background, `AppLifecycleState.paused`; a headless host, the directory and the rendezvous server, at its termination signal --- and at no other time (IGLP f0baae5, Implementation Notes, "Persistence", When: "The host saves the state at a graceful exit of the application (Definition Graceful Exit, Crash), and at no other time.  A phone ends an application in the background with no notice, so on a phone the host saves the state when the application goes to the background").  Taken as a cycle of the agent's, after the cycle in hand and ahead of the events that wait, so that the state saved is one between cycles, every Send of the last cycle handed over; what those events deliver that is not delivered again is bound first ([_bindWaiting]).  True where the state is kept.  False where the save fails --- the running mark stays set, so the next start follows a crash, and the failure is reported on [onLog], as `[ERROR]` (Failure: "If a save fails, the running mark stays set, so the next start follows a crash; the runtime reports the failure") --- where the agent has no [stateStore], and where it is disposed.  What is saved is the whole state the Persistence note lists ([_snapshot]); the key pair is kept at the first start ([keptKeyPair]) and the compiled program at the first start and, after an update is taken, with the first save under it, in one step ([AgentStateStore.saveWithProgram]).
  ///
  /// The save suspends the agent until [resume]: it takes no event, and a
  /// save asked for again while it is suspended is taken, the state saved
  /// the same.  Where the application started in the background and has not
  /// come to the screen, the agent has taken no event, and the state in the
  /// store, where there is one, is its state: nothing is saved, and this is
  /// true where the store holds it with the running mark clear.
  Future<bool> save() {
    if (stateStore == null || _disposed) return Future.value(false);
    if (_inBackground) return _keptAtLastExit();
    final event = _Save();
    unawaited(_submitRequest(event).then((_) {
      if (!event.kept.isCompleted) event.kept.complete(false);
    }, onError: (Object _) {
      if (!event.kept.isCompleted) event.kept.complete(false);
    }));
    return event.kept.future;
  }

  Future<bool> _keptAtLastExit() async =>
      !await stateStore!.loadRunning() && await stateStore!.load() != null;

  /// The application resumed from its suspension: the host calls it when
  /// its platform announces the resumption, the phone app at
  /// `AppLifecycleState.resumed`.  The running mark is set again ("At every
  /// start and at every resumption the runtime sets a mark, running, in the
  /// store", IGLP db0a117, Persistence, When), and the agent takes the
  /// events that arrived while it was suspended, and those to come.  A
  /// resumption that comes while a save waits or runs is taken when that save
  /// ends, and a save asked for after it suspends the agent again: the host's
  /// requests are taken in the order it made them (audit issue 339).  Does
  /// nothing where the agent is then not suspended, or is disposed.
  ///
  /// Where the application started in the background ([initialize]), it has
  /// come to the screen, and the agent starts: this completes when it has
  /// started, or at once where the start is not that far, and then goes on by
  /// itself.  A start that fails, as where the running mark cannot be set, is
  /// reported and waits for the next resumption.
  Future<void> resume() async {
    if (_disposed) return;
    if (!_inBackground) return _submitRequest(const _Resumption());
    return _startNow();
  }

  /// The application goes to the background, and Android keeps it awake there:
  /// the host calls this in place of [save].  The state is saved and the
  /// running mark cleared, and the agent goes on taking events, each followed
  /// by a save before its messages leave ([_leave]), until the host calls
  /// [resume], [save] or this again.  Completes with whether the state is
  /// kept; where it is not, no message leaves the agent until a save is.
  /// Where the application started in the background and its agent waits, the
  /// agent starts.  With no store this does nothing.
  Future<bool> keepAwake() async {
    if (stateStore == null || _disposed) return false;
    if (_inBackground) {
      _awake = true;
      await _startNow();
      return !_marked;
    }
    final event = _KeepAwake();
    unawaited(_submitRequest(event).then((_) {
      if (!event.kept.isCompleted) event.kept.complete(false);
    }, onError: (Object _) {
      if (!event.kept.isCompleted) event.kept.complete(false);
    }));
    return event.kept.future;
  }

  /// Make the start that waits for the application to come to the screen.
  Future<void> _startNow() async {
    _inBackground = false;
    final start = _waitingStart;
    if (start == null) return;
    _waitingStart = null;
    try {
      await start();
    } catch (e) {
      _output('[ERROR] The agent does not start: $e');
      if (!_begun) {
        _waitingStart = start;
        _inBackground = true;
      }
      rethrow;
    }
  }

  /// The resumption [resume] asked for, in its cycle: the goals that events
  /// bound at the save woke are reduced first ([_bindWaiting]), by a cycle
  /// that binds nothing.
  Future<void> _resumeNow() async {
    if (!_suspended && !_awake) return;
    final store = stateStore;
    if (store != null) {
      try {
        await _mark(store);
      } catch (e) {
        // "If the runtime cannot set the running mark at a start or a
        // resumption, it reports it, and the agent does not start or resume"
        // (IGLP 0e14c4a, Persistence, Failure).
        _log('[ERROR] the running mark was not set at the resumption: $e; the '
            'agent does not resume');
        _output('[ERROR] The agent does not resume: its store could not be '
            'written: $e');
        return;
      }
    }
    _awake = false;
    _suspended = false;
    _log('RESUMED: the agent takes events again');
    // What waited for a save leaves now, the mark being set.
    if (_waitsToLeave) _events.addFirst((const _Retry(), Completer<void>()));
    _goOn();
  }

  /// Reduce, ahead of the events that wait, the goals that events bound at the
  /// save woke.
  void _goOn() {
    if (_boundAtSave.isEmpty) return;
    final bound = _boundAtSave.toList();
    _boundAtSave.clear();
    final reduced = Completer<void>();
    _events.addFirst((const _Retry(), reduced));
    unawaited(reduced.future.then((_) {
      for (final done in bound) {
        done.complete();
      }
    }, onError: (Object e, StackTrace st) {
      for (final done in bound) {
        done.completeError(e, st);
      }
    }));
  }

  /// Save the state, awake in the background, and clear the running mark where
  /// it is set; false where the state is not kept, and then the save is tried
  /// again.
  Future<bool> _saveAwake() async {
    if (!await _saveNow()) {
      _saveLater();
      return false;
    }
    try {
      await _unmark(stateStore!);
    } catch (e) {
      _log('[ERROR] the running mark was not cleared: $e; an end of the '
          'application is a crash until it is');
    }
    return true;
  }

  /// The cycle of [keepAwake].  The state is saved as it stands; a run in
  /// progress goes on, and saves again when it comes to rest.
  Future<void> _keepAwakeNow(_KeepAwake event) async {
    _awake = true;
    final kept = await _saveAwake();
    _log('AWAKE: the agent takes events in the background, and saves its '
        'state after each');
    if (_suspended) {
      _suspended = false;
      _goOn();
    }
    event.kept.complete(kept && !_marked);
  }

  /// The save [save] asked for, in its cycle.
  Future<bool> _saveNow() async {
    final store = stateStore;
    if (store == null || _disposed) return false;
    final clock = Stopwatch()..start();
    final bytes = _snapshot();
    final read = clock.elapsedMilliseconds;
    try {
      // The first state of a new version is kept with the version, in one
      // step, so the store has the program of its state at every moment.
      if (_programToKeep) {
        await store.saveWithProgram(bytes, _programBytes());
        _programToKeep = false;
      } else {
        await store.save(bytes);
      }
    } catch (e) {
      _log('[ERROR] the agent\'s state was not saved: $e; the running mark '
          'stays set, so the next start follows a crash');
      return false;
    }
    _log('SAVED: the agent\'s state (${bytes.length} bytes), read in '
        '$read ms and written in ${clock.elapsedMilliseconds - read} ms');
    return true;
  }

  /// Apply [event], reduce, and perform the Sends the run makes, waiting for the layer's answer to each ([_runAndSend]).  The status of the run, or null where none was made.
  Future<String?> _applyAndSend(_AgentEvent event) async {
    if (!_bind(event)) return null;
    return _reportBoot(event, await _runAndSend());
  }

  String? _reportBoot(_AgentEvent event, String? status) {
    if (event is _Boot) {
      _log('INIT: Initial run status: $status, GQ after: '
          '${_runtime!.gq.length}');
    }
    return status;
  }

  /// Bind what [event] delivers; false where the person's act could not be injected, and no run is to be made.
  bool _bind(_AgentEvent event) {
    switch (event) {
      case _Boot():
        _boot();
      case _Resume():
        // The restart binds nothing.
        // It arms again the timer of every restored goal that waits on one,
        // from the wait's deadline: one whose deadline has passed, or whose
        // timer had fired and whose firing was not yet applied, fires at
        // once, and the rest are armed for the time left; each firing is an
        // event of the agent's, after this cycle ([GlpRuntime.waitFiredSink],
        // [GlpRuntime.rearmRestoredWaits]; GLP Task 5a, requirement 5, Dan,
        // 2026-12-17).  Until 2026-12-17 a restored goal waited on its
        // timer's reader for ever.
        _runtime!.rearmRestoredWaits();
      case _Retry():
        // The layer's report binds nothing.
        break;
      case _HostRequest():
        // Taken by [_cycle], which binds nothing for it.
        break;
      case _Message(:final from, :final payload):
        try {
          _ctx!.handleIncomingPayload(payload: payload, fromAgent: from);
        } catch (e) {
          _log('MAD_ERROR: $e');
        }
        updateStats();
      case _Input(:final act):
        // The act was submitted by [injectUserInput], which drops it where
        // the entry takes no person stream.
        try {
          final activations = _userInput!.inject(act);
          _log('USER_INPUT: ${activations.length} activations');
          for (final goal in activations) {
            _runtime!.enqueueReactivatedGoal(goal);
          }
        } catch (e, st) {
          _log('USER_INPUT ERROR: $e\n$st');
          _output('[ERROR] $e');
          return false;
        }
      case _PlaceEvent(:final place, :final event, :final declaration):
        _ctx!.deliverPlaceEvent(place, event, declaration: declaration);
      case _PlaceCentre(:final place, :final centre, :final declaration):
        if (_ctx!.keepPlaceCentre(place, centre, declaration)) {
          _log('PLACE: $place kept about $centre');
        }
      case _Presence(:final underlay, :final presence, :final declaration):
        _ctx!.deliverPresence(underlay, presence, declaration: declaration);
      case _Reach(:final reach, :final declaration):
        _ctx!.deliverReach(reach, declaration: declaration);
      case _PublicAddress(:final address, :final declaration):
        _ctx!.deliverPublicAddress(address, declaration: declaration);
      case _Network(:final network, :final declaration):
        _ctx!.deliverNetwork(network, declaration: declaration);
      case _TimerFired(:final apply):
        apply();
    }
    return true;
  }

  /// The agent's local state as the bytes [save] keeps: everything the Persistence note lists (IGLP d70ec2e).
  Uint8List _snapshot() {
    final w = StateWriter(
      programIdentity: _programIdentity!,
      agentName: name,
      agentKey: _selfKey.bytes,
      appModule: _appModule,
    );
    _runtime!.saveState(w);
    _ctx!.saveState(w);
    w.optCell(_userInput?.currentWriterId);
    w.optCell(_netInput?.currentWriterId);
    return w.finish();
  }

  /// Hand [msg] to [network] for [pk], and return the layer's answer: a refusal is logged, and the message is back in M_p ([MadContext.flushMessages]).
  Future<void> _sendAndNote(
      GlpNetwork network, PubKey pk, String destination, OutboundMessage msg) {
    final payload = Uint8List.fromList(msg.payload);
    return network.send(pk, payload).then((_) {}, onError: (Object e) {
      _log('SEND REFUSED: the layer refused a message to $destination: $e; '
          'it is kept, and sent again at the next hand-over');
      throw e;
    });
  }

  /// Bind the network the host was given: the agent is named by its key, a
  /// destination is the key it names, and the sender of an incoming message
  /// is named by the key the layer authenticated (IGLP, Remark "Agent Names";
  /// The contract: "the sender authenticated by the layer").  Each event the
  /// layer delivers --- a message, a place event --- is followed by a run
  /// until quiescent and the Sends it makes (IGLP, Implementation Notes,
  /// "Event-driven execution": "On each event the agent binds what the event
  /// delivers, reduces until quiescent ... and then performs its Sends").
  void _bindGivenNetwork(GlpNetwork network) {
    _ctx!.network = network; // backs the seam predicates (IGLP Definition Seam Predicates)

    // Outgoing: the destination's name is its key.  A destination that is no
    // key names no agent over the layer, and its message is not sent.
    _ctx!.onMessageReady = (destination, msg) {
      final PubKey pk;
      try {
        pk = PubKey.fromHex(destination);
      } on Object catch (e) {
        _log('MAD_ERROR: a message to $destination, which is no key and so '
            'names no agent over the network, is not sent: $e');
        _output('[ERROR] a message to $destination, which names no agent '
            'over the network, is not sent');
        return null;
      }
      return _sendAndNote(network, pk, destination, msg);
    };

    // Incoming: the Receive transaction, from the sender the layer authenticated, then a run, and the Sends it makes, after the save where there is a store: the message's event cycle ([_cycle]), taken once the code that delivered the message has returned, since a layer may deliver from inside a call the runtime made of it, and a transaction or a run is never started inside another.  A place event the layer reports is a cycle of its own likewise ([MadContext.placeEventSink], set by [_setUp]).
    network.onMessageReceived =
        (sender, payload, messageId, senderMessageId, underlay) {
      _log('MAD_RECV from ${sender.hex} over ${underlay.name} '
          '(${payload.length} bytes)');
      unawaited(_submit(_Message(sender.hex, payload, messageId))
          .catchError((Object _) {}));
    };

    // Connectivity, surfaced as the layer reports it, its attested
    // application with it, and recorded for peer_app/2 ([MadContext.
    // peerConnected]).  A connection the layer reports is also when a message
    // it refused is sent again, where M_p holds one ([_Retry]).
    network.onPeerConnected = (pk, underlay, application) {
      _ctx?.peerConnected(pk, underlay, application);
      onPeerConnected?.call(pk, underlay, application);
      if (_ctx?.mp.hasSendable ?? false) {
        unawaited(_submit(const _Retry()).catchError((Object _) {}));
      }
    };
    network.onPeerDisconnected = (pk, underlay) {
      _ctx?.peerDisconnected(pk, underlay);
      onPeerDisconnected?.call(pk, underlay);
    };
    // A discovery and a loss are recorded for the nearby declarations:
    // seen(K) when the layer discovers on U an agent of key K, and gone(K)
    // when it can no longer be reached over U (GLP-Spec 210cee1, "Networking
    // seam"), the layer's onPeerDiscovered and onPeerLost on U (GNA cfbfeac,
    // Section 3.1: "onPeerDiscovered and onPeerLost behind the stream of
    // declare(nearby(Underlay, Events))").  Until 2026-11-08 a connection
    // and a disconnection fed them too.
    network.onPeerDiscovered = (pk, underlay) {
      _ctx?.peerDiscovered(pk, underlay);
      onPeerDiscovered?.call(pk, underlay);
    };
    network.onPeerLost = (pk, underlay) {
      _ctx?.peerLost(pk, underlay);
      onPeerLost?.call(pk, underlay);
    };
    _wireOwnAddressAndNetwork(network);
  }

  /// The agent's own public address and local network, as the layer reports
  /// each change, onto the public-address and network streams
  /// ([MadContext.publicAddressChanged], [MadContext.networkChanged]; GNA
  /// ip.tex, onConnectivityStatusChanged and onNetworkChanged; the GLP paper
  /// f265fec, "Networking seam").
  void _wireOwnAddressAndNetwork(GlpNetwork network) {
    network.onConnectivityStatusChanged =
        (oldAddress, newAddress) => _ctx?.publicAddressChanged(newAddress);
    network.onNetworkChanged = (oldId, newId) => _ctx?.networkChanged(newId);
  }

  /// The simulation's network, where the host was given none: a
  /// [SimulationNetworkClient] over [directory], made with the agent's key
  /// pair [kp], which it holds and signs with, as the networking layer does
  /// (IGLP 07a2b00, "Simulation realisation").  Bound by
  /// [_bindSimulationNetwork] once the context exists.
  SimulationNetworkClient _makeSimulationNetwork(
      String selfName, ({PubKey pub, Uint8List priv}) kp) {
    directory.register(selfName, kp.pub); // self identity (for sign/verify)
    return SimulationNetworkClient(
      selfId: selfName,
      directory: directory,
      keyPair: kp,
      sendToRouter: (toId, payload, senderMessageId) =>
          _sendMadPayload(toId, Uint8List.fromList(payload)),
      acknowledgeToRouter: (messageId) => onDelivered?.call(messageId),
    );
  }

  /// Bind the simulation's network, where the host was given none:
  /// a [SimulationNetworkClient] over [directory], whose sends go to the
  /// coordinator by [onSendMadMessage] and whose deliveries the coordinator
  /// makes by [onMadMessageReceived].  A destination is a key or a readable
  /// name standing for one, and the seam resolves both to the one agent (IGLP
  /// 4f84612, Implementation Notes, "Simulation realisation").
  void _bindSimulationNetwork(SimulationNetworkClient network) {
    _ctx!.network = network; // backs the seam predicates (IGLP Definition Seam Predicates)
    _wireOwnAddressAndNetwork(network);

    // A destination, in a global name or in a message, is a key or a
    // readable name standing for one, and the seam resolves both to the one
    // agent (IGLP 4f84612, Implementation Notes, "Simulation realisation"):
    // here by the directory, to the agent's id, before the Send records
    // anything.
    _ctx!.resolveAgent = directory.agentNamed;

    // Outgoing: ctx.onMessageReady(destId, msg) → network.send.
    _ctx!.onMessageReady = (destination, msg) =>
        _sendAndNote(network, _pkFor(destination), destination, msg);

    // Incoming: dispatch on the message kind byte (value/request/
    // acknowledgement) via the MadContext receive entry point.  The sender is
    // the agent the directory names by the key the layer authenticated; a key
    // it names no agent by is a fault --- the layer authenticates every
    // sender --- and the message is dropped and reported (GLP #3 Cowork,
    // 2026-10-11 12:59 UTC, "01:05").  Until 2026-10-12 such a sender was
    // named '?', and the message received.
    network.onMessageReceived =
        (senderPk, payload, messageId, senderMessageId, underlay) =>
            unawaited(_receiveSimulated(senderPk, payload, messageId)
                .catchError((Object _) {}));
  }

  /// A message the simulation delivers, from the agent the directory names by
  /// the key [senderPk]: its event cycle ([_cycle]).  A key the directory
  /// names no agent by is a fault --- the layer authenticates every sender ---
  /// and the message is dropped and reported at once, no cycle taken.
  Future<void> _receiveSimulated(
      PubKey senderPk, Uint8List payload, String messageId) {
    final fromId = directory.idOf(senderPk);
    if (fromId == null) {
      _log('MAD_ERROR: a message from $senderPk, a key the directory '
          'names no agent by, is dropped');
      _output('[ERROR] a message from ${senderPk.hex}, which names no '
          'agent, is dropped');
      return Future.value();
    }
    return _submit(_Message(fromId, payload, messageId));
  }

  // =========================================================================
  // USER INPUT
  // =========================================================================

  /// Inject the person's act, a ground term, into the person-to-machine
  /// stream.
  /// The person acts through the user interface, and the acts arrive as
  /// ground terms, never as text (GSG, Appendix "The Prototype's Screens",
  /// and Section 3, "What the super-app grants a mini-app", (ib)).  The act is
  /// an event, and its cycle is taken in turn ([_cycle]).  An act whose cycle
  /// is not saved before the application terminates is not in the state the
  /// store holds, and no message of its cycle has reached the layer.
  /// Run [goal] on the agent's engine and give its result, for a host that
  /// reads what the program exports, as the Grassroots App reads a compiled
  /// platform's `contract(Text, Schemas)` and `version(Current, Back)` (vGLP
  /// b413fe1, Section 5.4: "so the app that loads the platform reads its
  /// contract and its versions from it"), a module's exported procedure named
  /// by the module, `platform # contract(T, S)` ([GlpEngine.runGoal]).  The
  /// goal runs to quiescence between the agent's own event cycles, which the
  /// caller orders ([isolate_protocol]); before [initialize] there is no
  /// engine, and the result is a failure.  A goal names an entry point of the
  /// program, the root's exports (TGLP, modules.tex, "Entry and the absence
  /// of a boot module"); one naming another module's export by its module is
  /// refused as it is at the REPL's prompt.
  Future<ExecutionResult> query(String goal) async {
    final engine = _engine;
    if (engine == null) {
      return ExecutionResult(
          status: ExecutionStatus.failed, error: 'the agent is not initialised');
    }
    return engine.runGoal(goal);
  }

  Future<void> injectUserInput(rt.Term act) async {
    final shown = formatTerm(act);
    _log('USER_INPUT: $shown');
    if (_runtime == null) {
      _log('USER_INPUT: early return (not initialized)');
      return;
    }
    if (_userInput == null) {
      _log('USER_INPUT: the agent holds no person stream; the act is dropped');
      return;
    }

    _output('> $shown');
    await _submit(_Input(act));
  }

  // =========================================================================
  // NETWORK MESSAGES
  // =========================================================================

  /// Handle an incoming madGLP message (IGLP, Implementation Notes,
  /// "Networking Seam"): the opaque payload bytes are surfaced to the
  /// networking layer, which deserializes and dispatches them.
  /// The simulation's delivery, which its coordinator makes; a given network
  /// delivers its own messages, and a delivery here is refused.  Completes
  /// when the message's cycle is complete, the message then acknowledged,
  /// [onDelivered] told [messageId], where the coordinator gives one.
  Future<void> onMadMessageReceived(String from, Uint8List payload,
      {String messageId = ''}) async {
    _log('MAD_RECV from $from (${payload.length} bytes)');

    if (givenNetwork != null) {
      throw StateError('agent $agentId runs over a given network, which '
          'delivers its messages; a coordinator delivers none');
    }

    if (_runtime == null || _ctx == null) {
      _log('MAD_RECV: ERROR - runtime/ctx/network is null');
      return;
    }

    await _receiveSimulated(_pkFor(from.toLowerCase()), payload, messageId);
    updateStats();
  }

  Future<void> _sendMadPayload(String to, Uint8List payload) async {
    _log('SEND_MAD to $to (${payload.length} bytes)');
    await onSendMadMessage?.call(to, payload);
  }

  // =========================================================================
  // EXECUTION
  // =========================================================================

  /// [_runAndSend] drains, then performs the Sends and waits for the layer's answer to each, and again while a goal waits on when_idle ([Scheduler.drainAndSend]): "the runtime waits for its answer and, on a refusal, keeps the message and sends it again later" (IGLP b014a9e, Implementation Notes, "Networking Seam", The contract).
  Future<String?> _runAndSend() async {
    if (!_runStarts()) return null;
    _goalsToLog = _goalsToLogFirst;
    try {
      var messagesFlushed = 0;
      final result = await _scheduler!.drainAndSend(() async {
        messagesFlushed += await _leave();
      }, turn: _turn, debug: _tracing);
      return _runDone(result, messagesFlushed);
    } catch (e, st) {
      _log('RUN ERROR: $e\n$st');
      return 'error';
    }
  }

  bool _runStarts() {
    _log('RUN: start (GQ=${_runtime?.gq.length ?? 0})');
    if (_scheduler == null || _runtime == null) {
      _log('RUN: early return (not initialized)');
      return false;
    }
    return true;
  }

  String _runDone(DrainResult result, int messagesFlushed) {
    _log('RUN: status=${result.status}, goals=${result.goalsRun}');
    goalCount += result.goalsRun;
    if (messagesFlushed > 0) {
      _log('RUN: flushed $messagesFlushed messages');
    }
    updateStats();
    _log('RUN: done (status=${result.status.name})');
    return result.status.name;
  }

  // =========================================================================
  // TERM UTILITIES
  // =========================================================================

  String formatTerm(rt.Term term) {
    if (term is rt.ConstTerm) {
      if (term.value == rt.nil || term.value == null) return '[]';
      return term.value.toString();
    }
    if (term is rt.VarRef) {
      final isReader = _runtime?.heap.isReader(term.addr) ?? false;
      return isReader ? 'X${term.addr}?' : 'X${term.addr}';
    }
    if (term is rt.StructTerm) {
      if (term.functor == '.' && term.args.length == 2) {
        final elements = <String>[];
        rt.Term current = term;
        while (current is rt.StructTerm && current.functor == '.' && current.args.length == 2) {
          elements.add(formatTerm(current.args[0]));
          current = current.args[1];
        }
        if (current is rt.ConstTerm && (current.value == rt.nil || current.value == null)) {
          return '[${elements.join(', ')}]';
        }
        return '[${elements.join(', ')} | ${formatTerm(current)}]';
      }
      final args = term.args.map(formatTerm).join(', ');
      return '${term.functor}($args)';
    }
    return term.toString();
  }

  // =========================================================================
  // CLEANUP
  // =========================================================================

  /// End this launch of the agent: "shutdown is the embedding application's" (IGLP, Implementation Notes, "Event-driven execution"), and a launch has one agent and one store (Definition "Restart"; "Persistence").  The agent takes no event after it --- a cycle in progress makes no hand-over after it, and a [save] asked for keeps nothing --- and the events waiting are not taken; its channels to the layer and to the person are closed, the callbacks it set on the network unset and [onOutput] with them; and its store is released, no save being made in it, so that the next launch, in this process or another, is the one agent that writes it.  The network itself is the host's, which disposes it.  Until 2026-11-09 it did nothing, and a disposed host's agent went on taking events and saving, two launches in one process writing one state file (Cloud #6, Code_inbox 2026-11-08 21:13 UTC).
  void dispose() {
    if (_disposed) return;
    _disposed = true;
    _saveAgain?.cancel();
    _wakeRun();
    _log('DISPOSED: the agent takes no event and saves nothing');
    final network = _ctx?.network;
    if (network != null) {
      network.onMessageReceived = null;
      network.onPeerConnected = null;
      network.onPeerDisconnected = null;
      network.onPeerDiscovered = null;
      network.onPeerLost = null;
      network.onPlaceEvent = null;
      network.onConnectivityStatusChanged = null;
      network.onNetworkChanged = null;
    }
    final ctx = _ctx;
    if (ctx != null) {
      ctx.placeEventSink = null;
      ctx.placeCentreSink = null;
      ctx.presenceSink = null;
      ctx.reachSink = null;
      ctx.publicAddressSink = null;
      ctx.networkSink = null;
    }
    _runtime?.waitFiredSink = null;
    onOutput = null;
    for (final done in _boundAtSave) {
      done.complete();
    }
    _boundAtSave.clear();
  }

  /// Whether [dispose] has ended this launch of the agent.
  bool get disposed => _disposed;
}

/// An event of the agent: what one cycle applies (IGLP, Implementation Notes,
/// "Event-driven execution": "an event is the initial start, an incoming
/// assignment message, the person's input on the UI channel, or a place event
/// from the networking layer"), a presence on a nearby stream, the restart, and a
/// wait's timer that fired.
sealed class _AgentEvent {
  const _AgentEvent();
}

/// The initial start.
final class _Boot extends _AgentEvent {
  const _Boot();
  @override
  String toString() => 'the initial start';
}

/// The restart from the state the store holds (IGLP d70ec2e, Implementation Notes, "Persistence": "a restart resumes from the state the store holds"): its cycle applies nothing, and hands to the layer the messages that state holds undelivered, which the layer had refused before the save and the agent kept (IGLP, "The contract": "on a refusal, keeps the message and sends it again").
final class _Resume extends _AgentEvent {
  const _Resume();
  @override
  String toString() => 'the restart';
}

/// The layer reports a peer connected while M_p holds a message the layer refused, or the application resumed with goals that events bound at the save woke ([AgentRuntime._resumeNow]): the cycle applies nothing, reduces, and hands the message to the layer again (IGLP b014a9e, Implementation Notes, "Networking Seam", The contract: "on a refusal, keeps the message and sends it again later").
final class _Retry extends _AgentEvent {
  const _Retry();
  @override
  String toString() => 'a cycle that applies nothing';
}

/// A message the layer delivers, from the agent named [from], under the
/// layer's [messageId].
final class _Message extends _AgentEvent {
  final String from;
  final Uint8List payload;
  final String messageId;
  const _Message(this.from, this.payload, this.messageId);
  @override
  String toString() => 'a message from $from';
}

/// The grant `refresh`, an Input addressed to no construct, which the runtime
/// grants in the person's place at a restart (IGLP 7a25ff8, after Definition
/// "Restart"; vGLP d433f71, Section 6.3).
final rt.Term refreshGrant = rt.ConstTerm('refresh');

/// The person's act.
final class _Input extends _AgentEvent {
  final rt.Term act;
  const _Input(this.act);
  @override
  String toString() => 'the person\'s act';
}

/// A place event the layer reports, or its refusal of [declaration].
final class _PlaceEvent extends _AgentEvent {
  final String place;
  final PlaceEvent event;
  final int? declaration;
  const _PlaceEvent(this.place, this.event, this.declaration);
  @override
  String toString() => 'the place event ${event.name} of $place';
}

/// What the host asks of the agent, taken ahead of the events that wait ([AgentRuntime._hostRequests]).
sealed class _HostRequest extends _AgentEvent {
  const _HostRequest();
}

/// The host's save, at its platform's announcement of termination ([AgentRuntime.save]): its cycle saves the state and completes [kept] with whether it is kept.
final class _Save extends _HostRequest {
  final Completer<bool> kept = Completer<bool>();
  @override
  String toString() => 'the save the host asked for';
}

/// The application goes to the background, where it stays awake ([AgentRuntime.keepAwake]): its cycle saves the state and completes [kept] with whether it is kept.
final class _KeepAwake extends _HostRequest {
  final Completer<bool> kept = Completer<bool>();
  @override
  String toString() => 'the application staying awake in the background';
}

/// The application's resumption, which the host announces ([AgentRuntime.resume]).
final class _Resumption extends _HostRequest {
  const _Resumption();
  @override
  String toString() => 'the resumption';
}

/// The centre the layer registered [place] about, answering the declaration
/// of number [declaration] ([MadContext.placeCentreSink]).
final class _PlaceCentre extends _AgentEvent {
  final String place;
  final PlaceCentre centre;
  final int declaration;
  const _PlaceCentre(this.place, this.centre, this.declaration);
  @override
  String toString() => 'the centre $centre of $place';
}

/// A presence the layer reports for the nearby declaration on [underlay] that
/// stood when it was reported, [declaration]: `seen(K)` or `gone(K)` (GLP-Spec
/// 210cee1, "Networking seam").
final class _Presence extends _AgentEvent {
  final ProximityUnderlay underlay;
  final rt.Term presence;
  final int declaration;
  const _Presence(this.underlay, this.presence, this.declaration);
  @override
  String toString() => 'the presence $presence over ${underlay.name}';
}

/// A reach the layer reports for the reachable declaration that stood when it
/// was reported, [declaration]: `connected(K)` or `lost(K)` (GLP-Spec
/// cb9df43, "Networking seam").
final class _Reach extends _AgentEvent {
  final rt.Term reach;
  final int declaration;
  const _Reach(this.reach, this.declaration);
  @override
  String toString() => 'the reach $reach';
}

/// A change of the agent's own public address the layer reports, for the
/// public-address declaration that stood when it was reported, [declaration]:
/// `address(A)` or `none` (the GLP paper f265fec, "Networking seam").
final class _PublicAddress extends _AgentEvent {
  final rt.Term address;
  final int declaration;
  const _PublicAddress(this.address, this.declaration);
  @override
  String toString() => 'the public address $address';
}

/// A change of the local network the layer reports, for the network
/// declaration that stood when it was reported, [declaration]: `attached(N)`
/// or `none` (the GLP paper f265fec, "Networking seam").
final class _Network extends _AgentEvent {
  final rt.Term network;
  final int declaration;
  const _Network(this.network, this.declaration);
  @override
  String toString() => 'the network $network';
}

/// A wait's timer that fired ([GlpRuntime.waitFiredSink]): its cycle applies
/// the firing, [apply], which wakes the goal waiting on it, then reduces and
/// performs the Sends.
final class _TimerFired extends _AgentEvent {
  final void Function() apply;
  const _TimerFired(this.apply);
  @override
  String toString() => 'a wait\'s timer that fired';
}

/// A restart's refusal of an update (IGLP 61f3283, madglp-spec.tex,
/// Termination and Restart: "otherwise the update is refused, and the agent
/// restarts under the version it terminated under"): for each procedure a
/// goal of the resolvent calls that the new version does not define with the
/// same type identity, why.
class UpdateRefusal {
  final List<String> reasons;
  const UpdateRefusal(this.reasons);
  @override
  String toString() => reasons.join('; ');
}

/// A saved state of another agent, of another name or key, which is not read: the restart throws it, where a state this agent's that the runtime cannot read or cannot restore is lost and starts the agent afresh ([AgentRuntime.initialize]; IGLP db0a117, Implementation Notes, "Persistence", Failure).
class SavedStateOfAnotherAgent extends StateError {
  SavedStateOfAnotherAgent(super.message);
}
