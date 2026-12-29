/// The tester's build: the app over the real layer, PAN, LAN and WAN
/// (phone_network.dart), whose agent runs the tester's harness on the
/// networking layer, `programs/phones/harness` (Phones'; tester_host.dart),
/// in place of the Grassroots App's `programs/social/graph/core`.  It stands
/// outside the released app (GSA T11, 2026-12-01 00:45 UTC, on
/// EShapiro2/GLP#225: "a boot or a test of Phones' that drives the operating
/// system's seam calls, with no change to home, the notices or
/// programs/self.glp"): the released entry, main_superapp.dart, is unchanged,
/// and this file is built in its place, `flutter build apk -t
/// lib/main_tester.dart`.
///
/// The screen is the tester's own, not a program's: a field for a key, one
/// for a place and its radius, a button for each act of the harness, and
/// what the harness tells, line by line.  The keys the harness declares to
/// the layer at the start are the Dart define `GLP_KNOWN`, comma-separated
/// hex, as the scripted build takes them (scripted_person.dart); the
/// rendezvous servers are the app's configuration, `services.json`
/// ([readServices]).  A build with `GLP_DEBUGLOG` reports to the log service
/// as the app does (lib/debuglog/), each notice as the runtime's
/// `userOutput`.
///
/// The agent's key is the app's, the same persona's (phone_network.dart), and
/// its state is kept apart from the app's, `agents/person-tester.state`.
library;

import 'package:flutter/material.dart';
import 'package:glp_runtime/multiagent/agent_state_store.dart';
import 'package:glp_runtime/runtime/terms.dart' as rt;
import 'package:path_provider/path_provider.dart';

import 'app_identity.dart' show installedApp;
import 'debuglog/app_reporting.dart';
import 'glp_sources.dart';
import 'phone_network.dart';
import 'save_on_back.dart';
import 'saved_identity.dart';
import 'scripted_person.dart' show scriptedKnown;
import 'superapp_host.dart';
import 'tester_host.dart';

/// The persona of the agent's key pair, the app's (main_superapp.dart).
const String _persona = 'person';

void main() {
  WidgetsFlutterBinding.ensureInitialized();
  runApp(const MaterialApp(
    title: 'Grassroots tester',
    debugShowCheckedModeBanner: false,
    home: TesterScreen(),
  ));
}

/// The keys the define `GLP_KNOWN` names, lowercase.
List<String> _known() => [
      for (final k in scriptedKnown.split(','))
        if (k.trim().isNotEmpty) k.trim().toLowerCase(),
    ];

class TesterScreen extends StatefulWidget {
  const TesterScreen({super.key});
  @override
  State<TesterScreen> createState() => _TesterScreenState();
}

class _TesterScreenState extends State<TesterScreen> {
  PhoneNetwork? _net;
  SuperAppHost? _host;
  DebugReporter? _reporter;
  AppLifecycleListener? _lifecycle;
  AppLifecycleListener? _background;
  String _status = 'Starting…';
  final List<String> _notices = [];
  final _key = TextEditingController();
  final _place = TextEditingController(text: 'home');
  final _radius = TextEditingController(text: '100');
  List<Service> _services = const [];

  @override
  void initState() {
    super.initState();
    final known = _known();
    if (known.isNotEmpty) _key.text = known.first;
    WidgetsBinding.instance.addPostFrameCallback((_) => _start());
  }

  @override
  void dispose() {
    _background?.dispose();
    _host?.dispose();
    _net?.dispose();
    if (debugLogOn) {
      _lifecycle?.dispose();
      _reporter?.close();
    }
    super.dispose();
  }

  void _caught(Object e, StackTrace stack) {
    if (debugLogOn) {
      _reporter?.event('app', 'exception',
          {'error': e.toString(), 'stack': stack.toString()});
    }
    if (mounted) setState(() => _status = 'Error: $e');
  }

  Future<void> _start() async {
    try {
      if (debugLogOn) {
        final reporter = await startDebugReporter();
        if (reporter != null) {
          _reporter = reporter;
          _lifecycle = reportLifecycle(reporter);
        }
      }
      final reporter = debugLogOn ? _reporter : null;
      final glp = await resolveGlpPaths();
      final net = await PhoneNetwork.open(
          persona: _persona,
          askNewIdentity: () async =>
              mounted && await askNewIdentity(context),
          middleware: debugLogOn && reporter != null
              ? [layerActions(reporter)]
              : const []);
      _net = net;
      if (debugLogOn) reporter?.setPhone(net.key.hex);
      final support = await getApplicationSupportDirectory();
      final store = FileAgentStateStore(
          '${agentsDirectory(support).path}/$_persona-tester.state');
      _services = readServices(glp.coreDir);
      final host = testerHost(
        agentId: _persona,
        program: glp.testerDir,
        rootSelfGlpPath: glp.rootSelfGlp,
        network: debugLogOn && reporter != null
            ? ReportingGlpNetwork(net.network, reporter)
            : net.network,
        known: _known(),
        services: _services,
        stateStore: store,
        installedApp: await installedApp(),
      );
      if (debugLogOn && reporter != null) {
        reportHost(reporter, host, ScreenReporter(reporter));
      }
      final reported = host.onUserOutput;
      host.onUserOutput = (rt.Term term) {
        reported?.call(term);
        if (mounted) setState(() => _notices.add(testerNoticeText(term)));
      };
      host.onOutput = (line) {
        if (debugLogOn) reporter?.runtimeOutput(line);
        if (line.startsWith('[ERROR]') && mounted) {
          setState(() => _status = line);
        }
      };
      // The agent's state is saved when the app goes to the background, and
      // at no other time, as the app's is (main_superapp.dart).
      _background = AppLifecycleListener(onStateChange: (state) {
        if (state == AppLifecycleState.paused) {
          host.save().catchError((Object e, StackTrace stack) {
            _caught(e, stack);
            return false;
          });
        } else if (state == AppLifecycleState.resumed) {
          host.resume().catchError((Object e, StackTrace stack) {
            _caught(e, stack);
          });
        }
      });
      setState(() {
        _host = host;
        _status = 'Ready, key ${net.key.hex}';
      });
      try {
        await host.start();
      } finally {
        await net.attestation.give(host.agent.runningApp);
      }
    } catch (e, stack) {
      _caught(e, stack);
    }
  }

  /// The tester's act, its key or place read from the fields.
  void _act(rt.Term Function() make) {
    final host = _host;
    if (host == null) return;
    final term = make();
    if (debugLogOn) {
      _reporter?.event('screen', 'act', {'act': testerNoticeText(term)});
    }
    host.act(term).catchError((Object e, StackTrace stack) => _caught(e, stack));
  }

  String get _k => _key.text.trim().toLowerCase();

  @override
  Widget build(BuildContext context) {
    final rv = [
      for (final s in _services)
        if (s.kind == ServiceKind.rendezvous) s.key,
    ];
    Widget button(String label, rt.Term Function() make) => OutlinedButton(
        onPressed: _host == null ? null : () => _act(make), child: Text(label));
    return SaveOnBack(
      save: _host?.save,
      child: Scaffold(
      body: SafeArea(
        child: Padding(
          padding: const EdgeInsets.all(8),
          child: Column(
            crossAxisAlignment: CrossAxisAlignment.stretch,
            children: [
              Text(_status,
                  style: const TextStyle(fontSize: 11, color: Colors.grey)),
              TextField(
                  key: const Key('key'),
                  controller: _key,
                  decoration: const InputDecoration(labelText: 'Key')),
              Wrap(spacing: 4, children: [
                for (final k in _known())
                  ActionChip(
                      label: Text(k.substring(0, 8)),
                      onPressed: () => setState(() => _key.text = k)),
                for (final k in rv)
                  ActionChip(
                      label: Text('rv ${k.substring(0, 8)}'),
                      onPressed: () => setState(() => _key.text = k)),
              ]),
              Wrap(spacing: 4, runSpacing: 4, children: [
                button('Forget', () => TesterActs.forget(_k)),
                button('Remember', () => TesterActs.remember(_k)),
                button('Peer address', () => TesterActs.peerAddress(_k)),
                button('Peer app', () => TesterActs.peerApp(_k)),
                button('My address', TesterActs.myAddress),
                button('Remove rendezvous',
                    () => TesterActs.removeRendezvous(_k)),
              ]),
              Row(children: [
                Expanded(
                    child: TextField(
                        key: const Key('place'),
                        controller: _place,
                        decoration: const InputDecoration(labelText: 'Place'))),
                SizedBox(
                    width: 80,
                    child: TextField(
                        key: const Key('radius'),
                        controller: _radius,
                        keyboardType: TextInputType.number,
                        decoration:
                            const InputDecoration(labelText: 'Radius'))),
              ]),
              Wrap(spacing: 4, children: [
                button(
                    'Declare place',
                    () => TesterActs.declarePlace(_place.text.trim(),
                        int.tryParse(_radius.text.trim()) ?? 100)),
                button('Remove place',
                    () => TesterActs.removePlace(_place.text.trim())),
              ]),
              const Divider(),
              Expanded(
                child: ListView(
                  reverse: true,
                  children: [
                    for (final n in _notices.reversed)
                      Text(n, style: const TextStyle(fontSize: 12)),
                  ],
                ),
              ),
            ],
          ),
        ),
      ),
      ),
    );
  }
}
