/// GLP REPL - Command Line Interface
///
/// Thin CLI wrapper around GlpEngine.
/// This is the user-facing REPL; all execution logic is in GlpEngine.
library;

import 'dart:io';
import 'dart:typed_data';
import 'package:glp_runtime/compiler/program_linker.dart' show emitVglpSources;
import 'package:glp_runtime/engine/glp_engine.dart';
import 'package:glp_runtime/multiagent/simulation_network.dart'
    show NetworkDirectory, SimulationNetworkClient;
import 'package:glp_runtime/multiagent/boot_loader.dart' show BootLoader;
import 'package:glp_runtime/multiagent/glp_network.dart' show Application;
import 'package:glp_runtime/multiagent/identity.dart'
    show LayerSigner, PersonIdentity;
import 'package:glp_runtime/wire/artefact.dart' show Artefact;
import 'package:glp_runtime/multiagent/isolate_manager.dart'
    show IsolateManager;
import 'package:glp_runtime/runtime/scheduler.dart';
import 'package:glp_runtime/runtime/terms.dart' as rt;
import 'package:glp_runtime/runtime/body_kernels.dart' show formatTerm;

void main() async {
  final gitCommit = await _getGitCommit();

  print('╔════════════════════════════════════════╗');
  print('║  GLP REPL - With Type Checking         ║');
  print('╚════════════════════════════════════════╝');
  print('');
  if (gitCommit != null) {
    print('Build: $gitCommit');
  }
  print('Working directory: ${Directory.current.path}');
  print('');
  print('Input: filename.glp to load, or goal to execute');
  print('Commands: :quit, :help, :trace, :debug, :limit, :mad, :app, :timers, :boot, :wan, :unwan, :exit, :crash, :restart, :deliveries, :reductions');
  print('');

  // Resolve programs/self.glp relative to this script's location.
  // Platform.script points to glp_runtime/bin/glp_repl.dart.
  // Two levels up (../../) reaches the GLP repo root; then programs/self.glp.
  final rootSelfGlpPath = Platform.script.resolve('../../programs/self.glp').toFilePath();
  // The REPL's key pair, made for this process and handed to the simulation's
  // layer, which holds it and signs with it: the engine signs by that layer,
  // for the certificate :artefact writes, self_key/1 and sign/3, and holds no
  // private key (the GLP paper f265fec, appendix-guards, "Identity and
  // signature"; IGLP 07a2b00, Implementation Notes, "The contract").  :mad
  // binds a client over the same pair, under the agent's name.
  final replKeyPair = PersonIdentity.generate().keyPair;
  final replLayer = SimulationNetworkClient(
    selfId: 'repl',
    directory: NetworkDirectory()..register('repl', replKeyPair.pub),
    keyPair: replKeyPair,
    sendToRouter: (toId, payload, senderMessageId) {},
  );
  final engine =
      GlpEngine(rootSelfGlpPath: rootSelfGlpPath, identity: LayerSigner(replLayer));
  print('Loaded root self.glp');
  print('');

  // Whether a boot prints the messages delivered between its agents
  // (:deliveries).
  var showDeliveries = false;

  // Whether a goal prints the numbers of its run's reductions and tries
  // (:reductions).
  var showReductions = false;

  // The app the harness names for a boot (:app): the router reports every
  // peer connected attested with it, so peer_app/2 assigns app(D, N, V) (IGLP
  // 4a9ad28, "Simulation realisation").  Null until :app names one, and a
  // connection is then reported unattested.
  Application? bootApplication;

  // The horizon a :boot's settle waits for timers within (:timers): the boot
  // settles once every wait's timer due within it, measured from the boot's
  // call to settle, which it makes as soon as it has started the agents, has
  // fired and its work is done (IsolateManager.settle).  Null until
  // :timers names one, and a :boot then waits for no timer.
  Duration? bootTimers;

  // The running boot: "Under :boot the agents run until the next :boot or
  // :quit, and the REPL does each of these meanwhile, the agents quiescent
  // before its prompt returns" (IGLP, Implementation Notes, "Simulation
  // realisation", working copy 73c9e12 of the revision Udi approved on
  // 2026-12-04 06:46 UTC).  Null where no boot runs.  Until 2026-12-05 a
  // :boot shut its agents down once they settled.
  IsolateManager? runningBoot;

  // End the running boot, where one runs: its isolates killed.
  Future<void> endBoot() async {
    final manager = runningBoot;
    runningBoot = null;
    if (manager != null) await manager.shutdown();
  }

  while (true) {
    stdout.write('GLP> ');
    final input = stdin.readLineSync();

    if (input == null) {
      // End of input: leave the process, not just the loop — after a :boot the
      // VM would otherwise wait on whatever the harness left behind.  The
      // running boot ends with the process.
      await endBoot();
      exit(0);
    }

    if (input.trim().isEmpty) {
      continue;
    }

    var trimmed = input.trim();
    if (trimmed.endsWith('.') && !trimmed.endsWith('.glp')) {
      trimmed = trimmed.substring(0, trimmed.length - 1).trim();
    }

    // Handle commands
    if (trimmed == ':quit' || trimmed == ':q') {
      // ":quit" ends the running boot (IGLP, "Simulation realisation").
      await endBoot();
      print('Goodbye!');
      exit(0);
    }

    if (trimmed == ':help' || trimmed == ':h') {
      _printHelp();
      continue;
    }

    if (trimmed.startsWith(':emit')) {
      // :emit <dir> — write the compiled GLP beside each .vglp source under
      // <dir> (vGLP, Definition "Canonical Compilation").  The loader compiles
      // a .vglp in memory and runs it; this puts the same text on disc.
      final parts = trimmed.split(RegExp(r'\s+'));
      if (parts.length < 2) {
        print('Usage: :emit <directory>');
        continue;
      }
      try {
        final written = emitVglpSources(parts[1],
            rootSelfGlpPath: engine.rootSelfGlpPath,
            onSkip: (m) => print('  skipped: $m'));
        if (written.isEmpty) {
          print('No .vglp source was emitted.');
        } else {
          for (final w in written) {
            print('  wrote $w');
          }
        }
      } catch (e) {
        print('Emit failed: $e');
      }
      continue;
    }

    if (trimmed.startsWith(':artefact')) {
      // :artefact <program dir> [<dest dir>] — compile the program directory
      // and write its certified artefact as <dest dir>/<name>.glpw, the dest
      // defaulting to the program's own directory, which is where the
      // catalogue's compile/2 writes it. A program that load_file/2s another
      // has the artefact placed in its own directory, the only place it can
      // resolve a name. The certificate is under this REPL's person's key.
      final parts = trimmed.split(RegExp(r'\s+'));
      if (parts.length < 2 || parts.length > 3) {
        print('Usage: :artefact <program directory> [<destination directory>]');
        continue;
      }
      final progDir = parts[1];
      final destDir = parts.length == 3 ? parts[2] : progDir;
      if (!Directory(progDir).existsSync()) {
        print('Error: no such directory: $progDir');
        continue;
      }
      if (!Directory(destDir).existsSync()) {
        print('Error: no such directory: $destDir');
        continue;
      }
      try {
        final compiler = GlpEngine(
            rootSelfGlpPath: engine.rootSelfGlpPath, identity: engine.identity);
        compiler.loadProgram(progDir);
        final module = compiler.appModule!;
        final artefact = module.artefact as Artefact;
        final out = File('$destDir/${module.name}.glpw');
        out.writeAsBytesSync(artefact.toBytes());
        final cert = artefact.certificate;
        print(cert.isRefused
            ? '✓ Wrote ${out.path} --- no certificate: refused'
            : '✓ Wrote ${out.path} --- certified under ${replKeyPair.pub.hex}');
      } catch (e) {
        print('Artefact failed: $e');
      }
      continue;
    }

    if (trimmed.startsWith(':boot')) {
      // :boot <file>_boot.glp [<program dir>] — run a multi-agent boot program
      // under madGLP mode (IGLP \S Boot): the boot clause's goals G@p each spawn
      // an isolate for agent p, with its own key pair installed on its
      // networking layer and held by its runtime, its index-0 entry, and G
      // spawned with the network-input reader as its last argument; the
      // simulation router carries the traffic; held links are reported and
      // authorised across the agents. The agent code is the program directory
      // beside the boot file (<file>/, or the second argument), loaded as a
      // program in every isolate with the boot source on top. Each line an
      // agent sends to its person is printed as `[agent] term`. Returns when
      // every agent has drained what it was handed and the traffic has settled.
      // The agents then run until the next :boot or :quit, which ends them
      // ([runningBoot]); a boot that fails ends at once.
      final parts = trimmed.split(RegExp(r'\s+'));
      if (parts.length < 2 || parts.length > 3) {
        print('Usage: :boot <file>_boot.glp [<program directory>]');
        continue;
      }
      final bootPath = parts[1];
      // "Under :boot the agents run until the next :boot": the next ends the
      // running one before it starts.
      await endBoot();
      try {
        final bootFile = File(bootPath);
        if (!bootFile.existsSync()) {
          print('Error: File not found: $bootPath');
          continue;
        }
        final config = BootLoader().load(bootFile.readAsStringSync());
        config.rootSelfGlpPath = rootSelfGlpPath;
        final String? dir = parts.length == 3
            ? parts[2]
            : (bootPath.endsWith('_boot.glp')
                ? bootPath.substring(0, bootPath.length - '_boot.glp'.length)
                : null);
        if (dir != null && Directory(dir).existsSync()) {
          config.programDir = dir;
        }
        final manager = IsolateManager();
        runningBoot = manager;
        await manager.boot(config, application: bootApplication);
        manager.start();
        await manager.settle(timers: bootTimers);
        final agents = config.directives.map((d) => d.agentId).join(', ');
        print('✓ Boot settled: ${config.directives.length} agents ($agents)');
        if (showDeliveries) {
          for (final MapEntry(key: (from, to), value: n)
              in manager.deliveries.entries) {
            print('Delivered: $from > $to $n');
          }
        }
      } catch (e) {
        print('Boot failed: $e');
        await endBoot();
      }
      continue;
    }

    if (trimmed.startsWith(':wan ') || trimmed == ':wan' ||
        trimmed.startsWith(':unwan ') || trimmed == ':unwan') {
      // :wan P Q and :unwan P Q --- "add and remove the pair of P and Q" of
      // the router's WAN relation, on the running boot, "the agents quiescent
      // before its prompt returns" (IGLP, Implementation Notes, "Simulation
      // realisation", working copy 73c9e12 of the revision Udi approved on
      // 2026-12-04 06:46 UTC).  P and Q name agents of the boot, each by its
      // readable name or its key.
      final parts = trimmed.split(RegExp(r'\s+'));
      final add = parts[0] == ':wan';
      if (parts.length != 3) {
        print('Usage: ${parts[0]} <agent> <agent>');
        continue;
      }
      final manager = runningBoot;
      if (manager == null) {
        print('No boot is running: ${parts[0]} acts on the agents of a :boot');
        continue;
      }
      final p = manager.agentNamed(parts[1]);
      final q = manager.agentNamed(parts[2]);
      if (p == null || q == null) {
        print('No agent ${p == null ? parts[1] : parts[2]} in the running boot');
        continue;
      }
      if (p == q) {
        print('A WAN pair is of two agents, not $p and $q');
        continue;
      }
      try {
        if (add) {
          manager.addWan(p, q);
        } else {
          manager.removeWan(p, q);
        }
        await manager.settle();
        print('✓ WAN pair $p, $q ${add ? 'added' : 'removed'}; settled');
      } catch (e) {
        print('${parts[0]} failed: $e');
      }
      continue;
    }

    if (RegExp(r'^:(exit|crash|restart)(\s|$)').hasMatch(trimmed)) {
      // :exit P, :crash P and :restart P --- "end the agent P by a graceful
      // exit, end it by a crash, and restart it", on the running boot, the
      // agents quiescent before the prompt returns (IGLP eb40e65,
      // Implementation Notes, "Simulation realisation").  P names an agent of
      // the boot by its readable name or its key.
      final parts = trimmed.split(RegExp(r'\s+'));
      if (parts.length != 2) {
        print('Usage: ${parts[0]} <agent>');
        continue;
      }
      final manager = runningBoot;
      if (manager == null) {
        print('No boot is running: ${parts[0]} acts on the agents of a :boot');
        continue;
      }
      final p = manager.agentNamed(parts[1]);
      if (p == null) {
        print('No agent ${parts[1]} in the running boot');
        continue;
      }
      try {
        switch (parts[0]) {
          case ':exit':
            await manager.exit(p);
          case ':crash':
            await manager.crash(p);
          default:
            await manager.restart(p);
        }
        await manager.settle();
        print(switch (parts[0]) {
          ':exit' => '✓ $p exited gracefully, its state saved; settled',
          ':crash' => '✓ $p crashed; settled',
          _ => '✓ $p restarted; settled',
        });
      } catch (e) {
        print('${parts[0]} failed: $e');
      }
      continue;
    }

    if (trimmed.startsWith(':mad')) {
      // :mad <agent> — enter madGLP mode for what follows: a MadContext is
      // created for <agent>, backed by a single-agent simulation networking
      // layer carrying the REPL's key pair, the one the engine signs by, so that the seam
      // predicates — send_to_net/1, the
      // networking seam, authorise_link/2 — execute instead of aborting. A
      // directory program loaded afterwards runs under it (SGSG's harness
      // request of 2026-08-03 19:01; IGLP Cowork 2026-09-08 00:04, item 2).
      final parts = trimmed.split(RegExp(r'\s+'));
      if (parts.length != 2) {
        print('Usage: :mad <agent>');
        continue;
      }
      if (engine.madContext != null) {
        print('madGLP mode is already on for ${engine.madContext!.agentId}');
        continue;
      }
      final agent = parts[1].toLowerCase();
      engine.enableMadGLP(agentId: agent);
      final directory = NetworkDirectory()..register(agent, replKeyPair.pub);
      void dropped(String toId) =>
          print('[MAD $agent] message to $toId dropped: no router in the REPL');
      final network = SimulationNetworkClient(
        selfId: agent,
        directory: directory,
        keyPair: replKeyPair,
        sendToRouter: (toId, payload, senderMessageId) => dropped(toId),
      );
      engine.madContext!.network = network;
      // The Sends (IGLP, Definition madGLP Send) place each message of the
      // outbox on the channel to its destination, as an agent's do
      // (ctx.onMessageReady → network.send), and a goal's run in this mode
      // ends with them (GlpEngine.runGoal), so a goal waiting on when_idle is
      // not held by a message that would never leave.  Until 2026-10-02 the
      // outbox was wired to nothing and kept every message.  The REPL has no
      // router, so a message goes nowhere, and is reported; one to an agent
      // the directory does not hold has no channel at all.
      engine.madContext!.onMessageReady = (destination, message) {
        final pk = directory.pkOf(destination);
        if (pk == null) {
          dropped(destination);
          return null;
        }
        // The layer's id for the message is of no use to the runtime.
        return network
            .send(pk, Uint8List.fromList(message.payload))
            .then((_) {});
      };
      print('madGLP mode on: agent $agent, key ${replKeyPair.pub.hex}');
      continue;
    }

    if (trimmed == ':app' || trimmed.startsWith(':app ')) {
      // :app <developer> <name> <version> --- name the app every :boot after
      // it reports each connected peer attested with: "The router ... reports
      // every peer attested with the app the harness names, its developer,
      // name and version" (IGLP 4a9ad28, Implementation Notes, "Simulation
      // realisation"), so peer_app/2 assigns app(Developer, Name, Version).
      // :app none names none, and a connection is reported unattested, as it
      // is before any :app; :app alone shows the app named.
      final parts = trimmed.split(RegExp(r'\s+'));
      if (parts.length == 1) {
        final a = bootApplication;
        print(a == null
            ? 'No app named: a :boot reports every peer unattested'
            : 'App named: app(${a.developer}, ${a.name}, ${a.version})');
        continue;
      }
      if (parts.length == 2 && parts[1] == 'none') {
        bootApplication = null;
        print('No app named: a :boot reports every peer unattested');
        continue;
      }
      final version = parts.length == 4 ? int.tryParse(parts[3]) : null;
      if (version == null) {
        print('Usage: :app <developer> <name> <version>, the version an '
            'integer; or :app none');
        continue;
      }
      bootApplication =
          Application(developer: parts[1], name: parts[2], version: version);
      print('App named: app(${parts[1]}, ${parts[2]}, $version): a :boot '
          'reports every peer attested with it');
      continue;
    }

    if (trimmed == ':timers' || trimmed.startsWith(':timers ')) {
      // :timers <ms> --- every :boot after it settles once every wait's timer
      // due within <ms> milliseconds of its call to settle, which it makes as
      // soon as it has started the agents, has fired and its work is done, and
      // waits for no timer due beyond it, so that a play
      // whose timers recur, as a guardian's renewal does, still settles
      // (IsolateManager.settle); :timers none names none, and a :boot waits
      // for no timer, as before any :timers; :timers alone shows the horizon.
      // A play that depends on a timer names its horizon, its timers well
      // inside it (GLP Task 5a, 2026-12-17).
      final parts = trimmed.split(RegExp(r'\s+'));
      if (parts.length == 1) {
        final t = bootTimers;
        print(t == null
            ? 'No timer horizon: a :boot waits for no timer'
            : 'Timer horizon: ${t.inMilliseconds} ms');
        continue;
      }
      if (parts.length == 2 && parts[1] == 'none') {
        bootTimers = null;
        print('No timer horizon: a :boot waits for no timer');
        continue;
      }
      final ms = parts.length == 2 ? int.tryParse(parts[1]) : null;
      if (ms == null || ms < 0) {
        print('Usage: :timers <milliseconds>; or :timers none');
        continue;
      }
      bootTimers = Duration(milliseconds: ms);
      print('Timer horizon: $ms ms: a :boot settles once every timer due '
          'within it has fired');
      continue;
    }

    if (trimmed == ':deliveries') {
      // After each :boot settles, print the messages the router delivered
      // between each pair of agents, sender first: what a test holds a run to
      // where its agents' transcripts cannot show it, as which agent a value
      // came from.
      showDeliveries = !showDeliveries;
      print('Deliveries ${showDeliveries ? "shown" : "not shown"} after a boot');
      continue;
    }

    if (trimmed == ':reductions') {
      // After each goal, print how many reductions its run made, and how many
      // goals it took from the queue and tried, the count :limit bounds: a try
      // may reduce several times, by tail calls, and one that suspends or
      // fails not at all.  What the measurements of the compiler from
      // contracts to vGLP read (IVMAT T2, 2026-12-26).
      showReductions = !showReductions;
      print('Reductions ${showReductions ? "shown" : "not shown"} after a goal');
      continue;
    }

    if (trimmed == ':trace' || trimmed == ':t') {
      engine.debugTrace = !engine.debugTrace;
      print('Trace ${engine.debugTrace ? "enabled" : "disabled"}');
      continue;
    }

    if (trimmed == ':debug' || trimmed == ':d') {
      engine.debugOutput = !engine.debugOutput;
      print('Debug output ${engine.debugOutput ? "enabled" : "disabled"}');
      continue;
    }

    if (trimmed == ':clear' || trimmed == ':c') {
      engine.clear();
      print('Cleared loaded programs (root self.glp retained)');
      continue;
    }

    if (trimmed.startsWith(':limit')) {
      final parts = trimmed.split(RegExp(r'\s+'));
      if (parts.length != 2) {
        print('Usage: :limit <number>');
        continue;
      }
      final limit = int.tryParse(parts[1]);
      if (limit == null || limit <= 0) {
        print('Error: limit must be a positive integer');
        continue;
      }
      engine.maxCycles = limit;
      print('Goal reduction limit set to ${engine.maxCycles}');
      continue;
    }

    if (trimmed.startsWith(':bytecode') || trimmed.startsWith(':bc')) {
      if (engine.loadedPrograms.isEmpty) {
        print('No programs loaded');
        continue;
      }
      for (final entry in engine.loadedPrograms.entries) {
        print('\nBytecode for ${entry.key}:');
        print('=' * 60);
        final prog = entry.value;
        for (int i = 0; i < prog.ops.length; i++) {
          print('  ${i.toString().padLeft(4)}: ${prog.ops[i]}');
        }
      }
      continue;
    }

    // Check if input is a project directory to load.
    {
      final parts = trimmed.split(' ');
      final dirCandidate = parts[0];
      if (!dirCandidate.endsWith('.glp') &&
          Directory(dirCandidate).existsSync()) {
        try {
          engine.loadProgram(dirCandidate);
          print('✓ Loaded program: $dirCandidate');
        } catch (e) {
          print('Error loading project $dirCandidate: $e');
        }
        continue;
      }
    }

    // Check if input is a .glp file to load
    if (trimmed.endsWith('.glp')) {
      String filename;
      if (trimmed.startsWith('load ')) {
        filename = trimmed.substring(5).trim();
      } else if (!trimmed.contains(' ')) {
        filename = trimmed;
      } else {
        filename = '';
      }
      if (filename.isNotEmpty) {
        try {
          // Resolve path
          final File sourceFile;
          if (filename.startsWith('/') ||
              filename.startsWith('../') ||
              filename.startsWith('./')) {
            sourceFile = File(filename);
          } else {
            sourceFile = File('glp/$filename');
          }

          if (!sourceFile.existsSync()) {
            print('Error: File not found: ${sourceFile.path}');
            continue;
          }

          engine.loadFile(sourceFile.path);
          print('✓ Loaded: $filename');
        } catch (e) {
          print('Error loading $filename: $e');
        }
        continue;
      }
    }

    // Run goal
    try {
      final result = await engine.runGoal(trimmed);

      // Print bindings
      if (result.bindings.isNotEmpty) {
        for (final entry in result.bindings.entries) {
          final varName = entry.key;
          final value = entry.value;
          if (value != null) {
            print('$varName = ${_formatTerm(value, engine)}');
          } else {
            print('$varName = <unbound>');
          }
        }
      }

      // Print status
      _printStatus(result.status);
      if (showReductions) {
        print('reductions ${result.reductions} tries ${result.goalsRun}');
      }

      if (result.error != null) {
        print('Error: ${result.error}');
      }
    } catch (e) {
      print('Error: $e');
    }

    print('');
  }
}

void _printStatus(ExecutionStatus status) {
  switch (status) {
    case ExecutionStatus.succeeded:
      print('→ succeeds');
    case ExecutionStatus.failed:
      print('→ failed');
    case ExecutionStatus.suspended:
      print('→ suspended');
    case ExecutionStatus.capped:
      print('→ capped (the cycle limit stopped the run with goals still queued)');
  }
}

void _printHelp() {
  print('');
  print('GLP REPL Usage:');
  print('  filename.glp           Load and compile glp/<filename>');
  print('  goal.                  Execute a goal (must end with .)');
  print('');
  print('Commands:');
  print('  :help, :h              Show this help');
  print('  :quit, :q              Exit REPL');
  print('  :clear, :c             Clear loaded programs (keep stdlib)');
  print('  :trace, :t             Toggle trace output (reductions)');
  print('  :debug, :d             Toggle DEBUG output');
  print('  :limit <n>             Set goal reduction limit to <n>');
  print('  :bytecode, :bc         Show loaded bytecode');
  print('  :emit <dir>            Write the compiled GLP beside each .vglp');
  print('  :mad <agent>           Enter madGLP mode as <agent> (seam predicates run)');
  print('  :boot <f>_boot.glp     Run a multi-agent boot program (one isolate per agent)');
  print('  :wan <p> <q>           Add the pair of agents p and q of the running boot to the WAN relation');
  print('  :unwan <p> <q>         Remove the pair of agents p and q of the running boot from the WAN relation');
  print('  :exit <p>              End agent p of the running boot by a graceful exit, its state saved');
  print('  :crash <p>             End agent p of the running boot by a crash');
  print('  :restart <p>           Restart agent p of the running boot from its store');
  print('  :app <d> <n> <v>       Name the app a :boot reports every peer attested with (:app none: unattested)');
  print('  :timers <ms>           Make a :boot settle once the timers due within <ms> of its settle call have fired (:timers none: none)');
  print('  :deliveries            Toggle printing, after a boot, the messages delivered between each pair of agents');
  print('  :reductions            Toggle printing, after each goal, the numbers of its reductions and of the goals it tried');
  print('  :artefact <dir> [<to>] Write a program directory\'s certified artefact (<to>/<name>.glpw)');
  print('');
  print('Type Checking:');
  print('  Programs with procedure declarations are type-checked');
  print('  Type errors abort loading: a program that does not check does not run');
  print('');
  print('Examples:');
  print('  GLP> merge.glp                        # Load typed program');
  print('  GLP> merge([1,2],[a,b],X).            # Execute goal');
  print('');
}

/// [term] as the REPL displays a binding: text that reads back as the term
/// (GLP-Spec appendix-lp.tex, Definition "Logic Programs Syntax"; GLP #3
/// Cowork, 2026-10-04 09:06 UTC, "23:49. Q1 and Q3"), by the printer the boot
/// prints its agents' lines by too (body_kernels.dart, [formatTerm]; GLP #9
/// Cowork, 2026-10-20 09:22 UTC, item 4.2: "one printer serves both").  Each
/// variable met is dereferenced in [engine]'s heap, and an unbound one is
/// shown `X<n>`, `X<n>?` for a reader.  Until 2026-10-04 a constant was shown
/// unquoted, as send_to_user/1 shows it to the person, which stays as it is
/// (body_kernels.dart, `formatGroundTerm`): `'G'` was shown `G`, a variable.
String _formatTerm(rt.Term term, GlpEngine engine) {
  if (term is rt.VarRef) return term.toString();
  final heap = engine.runtime.heap;
  return formatTerm(term,
      deref: (v) => heap.dereference(v),
      variableName: (v) =>
          heap.isReader(v.addr) ? 'X${v.addr}?' : 'X${v.addr}');
}

Future<String?> _getGitCommit() async {
  try {
    final result = await Process.run('git', ['log', '-1', '--format=%h']);
    if (result.exitCode == 0) {
      return result.stdout.toString().trim();
    }
  } catch (e) {
    // Git not available or not a git repo
  }
  return null;
}
