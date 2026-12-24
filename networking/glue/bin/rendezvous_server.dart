/// The rendezvous server: a host running the headless layer and the GLP
/// rendezvous agent over it (GNA Section 6, "Rendezvous Server": "a separate
/// process---a host that provides a static, globally-routable IP address and
/// runs a lightweight GLP rendezvous agent").
///
/// The layer is [HeadlessGrassrootsNetwork], instantiated with the parameters
/// of GNA Section 2.2 a rendezvous server has: its key pair, its server
/// address --- the listen port and the static public `ip:port` --- and the
/// mark of a rendezvous server, so that it answers unsolicited WAN contact
/// from any key (GNA Section 2.7); it runs the WAN alone, with no
/// attestation, no location service and no rendezvous servers of its own.
/// The agent is `programs/examples/rendezvous/rv_agent.glp`, booted on its
/// entry `rv_server/2` by the runtime's own host, `AgentRuntime`, over the
/// layer through the adapter, [HeadlessGlpNetwork], as the glue's tests host
/// theirs.  What the agent coordinates and how is the agent's GLP (GNA
/// Section 6); the layer supplies the observed addresses behind
/// `peer_address/2`.
///
/// A library of the glue package because the adapter is: the entrypoint joins
/// the layer's core to the runtime, which is what the glue package is for
/// (GNA, 2026-10-11), and its imports reach neither Flutter nor the Flutter
/// package, so it compiles to a native executable.
///
/// Compile, from `networking/glue` after `flutter pub get`:
///   dart compile exe bin/rendezvous_server.dart -o rendezvous_server
///
/// Run:
///   rendezvous_server --identity rv-identity.json --port 9516 \
///     --public-address 203.0.113.7:9516 --outbound-queue-file rv-queue.json \
///     --state-file rv-state \
///     --program <GLP>/programs/examples/rendezvous/rv_agent.glp \
///     --root-self <GLP>/programs/self.glp [--websocket-port 9517]
///
/// `--identity` is the key pair, a JSON file `{"seed": <hex>}` created with a
/// fresh seed on first run; `--outbound-queue-file` the file that keeps the
/// layer's fair-delivery queue, so that it survives the termination of the
/// server (GNA Section 2.11); `--state-file` where the agent's local state is
/// kept across a restart, the files `<state-file>`, `.key` and `.program`
/// (IGLP, Definition "Restart": "the local state s_p of p at restart is its
/// local state at termination"; Implementation Notes, "Persistence": "the
/// runtime keeps it by a store the host gives it, beside the layer's queue"),
/// so that a restart keeps the registrations and the requests awaiting their
/// match, and the names the agent gave out.  The agent is told nothing at boot: it admits a
/// request by the keys that sign it, each request carrying the other
/// friend's signature over their pair, and reads no source identity, so an
/// update of the Grassroots App leaves the signatures friends hold good (GSA,
/// "Distribution and Activation", "Reconnection"; rv_agent.glp, "Admission
/// by key").
///
/// `--websocket-port` makes the server accept browsers' sessions too (WebRTC
/// transport design, Section 3): a browser holds its session with the server
/// over a WebSocket, which the layer listens for on 127.0.0.1 at that port, at
/// the path `/rv`, beside its UDP port; a browser opens only `wss://`, so a
/// TLS proxy terminates TLS in front, `deploy/Caddyfile.rendezvous`, and the
/// layer does not.  Port 0 asks for an ephemeral port.
///
/// `--allow-app-attest-development` makes the server accept attestations of
/// App Attest's development environment beside production's, those of an iPhone
/// whose build is development-signed: for a staging server, and off by default
/// (GNA, Implementation Notes, "The attestation": "the verifier's default is
/// production only").
///
/// Prints `READY <port> <key-hex>` once listening, then, with
/// `--websocket-port`, `WEBSOCKET <port>`, the WebSocket port bound, then
/// `OUT <term>` for each
/// element the agent sends its person and `CONNECTED <key-hex>` and
/// `DISCONNECTED <key-hex>` for each session the layer reports; ends on
/// SIGINT or SIGTERM.
library;

import 'dart:async';
import 'dart:io';

import 'package:args/args.dart';
import 'package:glp_runtime/multiagent/agent_runtime.dart';
import 'package:glp_runtime/multiagent/agent_state_store.dart';
import 'package:glp_runtime/multiagent/glp_network.dart' as glp;
import 'package:grassroots_networking_core/grassroots_networking_core.dart';
import 'package:grassroots_networking_core/src/headless/identity_file.dart';
import 'package:grassroots_networking_glue/headless_glp_network.dart';

/// The server's command line.
ArgParser argumentParser() => ArgParser()
    ..addOption('identity',
        mandatory: true,
        help: 'The key pair: a JSON identity file, created on first run')
    ..addOption('port', mandatory: true, help: 'The UDP port to listen on')
    ..addOption('public-address',
        mandatory: true,
        help: "The server's static public ip:port; with --port, the server "
            'address of GNA Section 2.2')
    ..addOption('websocket-port',
        help: "Listen for browsers' WebSocket sessions on 127.0.0.1 at this "
            'port, behind a TLS proxy')
    ..addOption('outbound-queue-file',
        mandatory: true,
        help: "The layer's fair-delivery queue: a JSON file, so that the "
            'queue survives the termination of the server (GNA Section 2.11)')
    ..addOption('state-file',
        mandatory: true,
        help: "Where the agent's local state is kept across a restart (IGLP, "
            'Definition Restart)')
    ..addOption('program',
        mandatory: true,
        help: 'The rendezvous agent: programs/examples/rendezvous/rv_agent.glp')
    ..addOption('root-self',
        mandatory: true, help: "The root self.glp: programs/self.glp")
    ..addFlag('allow-app-attest-development',
        negatable: false,
        help: "Accept attestations of App Attest's development environment "
            'too, for a staging server')
    ..addFlag('help', abbr: 'h', negatable: false);

/// The server's side of the attestation: it offers none, and verifies what its
/// peers offer.
NoPlatformAttestation attestationOf(ArgResults args) => NoPlatformAttestation(
    verifier: AttestationVerifier(
        allowAppAttestDevelopment:
            args['allow-app-attest-development'] as bool));

Future<void> main(List<String> argv) async {
  final parser = argumentParser();
  final ArgResults args;
  try {
    args = parser.parse(argv);
  } on FormatException catch (e) {
    stderr.writeln(e.message);
    stderr.writeln(parser.usage);
    exit(64);
  }
  if (args['help'] as bool) {
    stdout.writeln(parser.usage);
    return;
  }
  final port = int.tryParse(args['port'] as String);
  if (port == null) {
    stderr.writeln('--port: not a port: ${args['port']}');
    exit(64);
  }
  final webSocketPortOption = args['websocket-port'] as String?;
  final webSocketPort =
      webSocketPortOption == null ? null : int.tryParse(webSocketPortOption);
  if (webSocketPortOption != null && webSocketPort == null) {
    stderr.writeln('--websocket-port: not a port: $webSocketPortOption');
    exit(64);
  }

  final sodium = await initHeadlessSodium();
  final identity = await loadOrCreateIdentity(args['identity'] as String);
  final layer = HeadlessGrassrootsNetwork(
    identity: identity,
    serverAddress: ServerAddress(
      listenPort: port,
      publicAddress: args['public-address'] as String,
    ),
    rendezvousServer: true,
    webSocketPort: webSocketPort,
    attestation: attestationOf(args),
    sodium: sodium,
    outboundQueueStore:
        FileOutboundQueueStore(args['outbound-queue-file'] as String),
  );
  final network = HeadlessGlpNetwork(layer);
  final key = glp.PubKey.fromList(identity.publicKey);

  final agent = AgentRuntime(
    agentId: 'rendezvous',
    program: args['program'] as String,
    rootSelfGlpPath: args['root-self'] as String,
    network: network,
    stateStore: FileAgentStateStore(args['state-file'] as String),
  );
  // The transcript marks each element sent to the person with `< `.
  agent.onOutput = (line) {
    if (line.startsWith('< ')) stdout.writeln('OUT ${line.substring(2)}');
  };
  agent.onPeerConnected =
      (pk, underlay, _) => stdout.writeln('CONNECTED ${pk.hex}');
  agent.onPeerDisconnected =
      (pk, underlay) => stdout.writeln('DISCONNECTED ${pk.hex}');

  // The agent is bound to its layer before the layer starts, so that no
  // message the layer delivers finds no agent.
  await agent.initialize();
  // The agent is started from agent(ch(_?,_),ch(_?,_)), every agent's initial
  // goal (IGLP, Implementation Notes, "Boot": "a deployed agent is spawned by
  // its application with the same initial goal"), which initialize() posts;
  // it is told nothing by its person, and runs on its network input.
  if (!await layer.start()) {
    stderr.writeln('could not bind UDP port $port');
    exit(1);
  }
  stdout.writeln('READY ${layer.boundPort} ${key.hex}');
  if (webSocketPort != null) {
    stdout.writeln('WEBSOCKET ${layer.webSocketBoundPort}');
  }

  final done = Completer<void>();
  void shutDown(ProcessSignal _) {
    if (!done.isCompleted) done.complete();
  }

  final subscriptions = [
    ProcessSignal.sigint.watch().listen(shutDown),
    ProcessSignal.sigterm.watch().listen(shutDown),
  ];
  await done.future;
  for (final s in subscriptions) {
    await s.cancel();
  }
  // The termination signal is the announcement of termination: the agent's
  // state is saved now, and at no other time (IGLP d70ec2e, Implementation
  // Notes, "Persistence").
  if (!await agent.save()) stderr.writeln('the agent\'s state was not saved');
  agent.dispose();
  await layer.dispose();
  exit(0);
}
