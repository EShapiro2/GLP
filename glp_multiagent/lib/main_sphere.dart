/// A Grassroots Sphere App: the app over the real layer (phone_network.dart),
/// whose agent runs the program of one sphere (sphere_host.dart), its screen
/// sphere_screen.dart.  The build names the sphere by the Dart define
/// `GLP_SPHERE`, the name of a directory of `programs/spheres`, and stages its
/// program with `tool/sync_glp_assets.sh --sphere <sphere>`
/// (phones/tools/build-sphere.sh).  The released app, main_superapp.dart, is
/// unchanged.
///
/// The app's Test log, on a person's phone, shows the build, the owner's key, what the app caught and
/// how long each act took, for a tester to send.
library;

import 'dart:async';
import 'dart:io';

import 'package:flutter/material.dart';
import 'package:glp_runtime/multiagent/agent_state_store.dart';
import 'package:glp_runtime/multiagent/stored_program.dart';
import 'package:path_provider/path_provider.dart';
import 'package:share_plus/share_plus.dart';

import 'app_identity.dart' show installedApp;
import 'call_devices.dart';
import 'debuglog/device.dart' show buildCommit;
import 'glp_sources.dart';
import 'phone_clock.dart';
import 'phone_network.dart';
import 'save_on_back.dart';
import 'saved_identity.dart';
import 'sphere_alarms.dart';
import 'sphere_browser.dart';
import 'sphere_call.dart';
import 'sphere_host.dart';
import 'sphere_notices.dart';
import 'sphere_screen.dart';
import 'superapp_host.dart';
import 'ui_runtime/look.dart';

/// The sphere of the build.
const String sphere = String.fromEnvironment('GLP_SPHERE');

const String _persona = 'person';

void main() {
  WidgetsFlutterBinding.ensureInitialized();
  runApp(const SphereApp());
}

class SphereApp extends StatefulWidget {
  const SphereApp({super.key});
  @override
  State<SphereApp> createState() => _SphereAppState();
}

class _SphereAppState extends State<SphereApp> {
  final _navigator = GlobalKey<NavigatorState>();
  PhoneNetwork? _net;
  SuperAppHost? _host;
  SphereView? _view;
  AppLifecycleListener? _background;
  Looks? _looks;
  SphereFile _file = const SphereFile(name: 'Grassroots');
  String get _name => _file.name;
  /// Of which agent this phone is, while its holder has not said.
  Completer<String>? _kind;

  /// Asks, where a new phone of the sphere may be of another agent than a
  /// person, of which this one is.
  Future<String> _askKind() async {
    if (_file.newPhone == null) return isPerson;
    final asked = Completer<String>();
    setState(() => _kind = asked);
    final kind = await asked.future;
    if (mounted) setState(() => _kind = null);
    return kind;
  }

  /// Whether this phone is a person's, and so has the testers' log.  A child's
  /// has none: a child who wants to tell of harm would press it (the check of
  /// Child Rights by Design, 2026-12-31, item 1).
  bool _isPerson = false;

  SphereCalls? _calls;

  String _status = 'Starting…';
  final List<String> _log = [];

  void _note(String line) {
    debugPrint('sphere: $line');
    _log.add('${DateTime.now().toIso8601String()} $line');
    if (_log.length > 500) _log.removeAt(0);
  }

  void _caught(Object e, StackTrace stack) {
    _note('error: $e\n$stack');
    if (mounted) setState(() => _status = 'Error: $e');
  }

  @override
  void initState() {
    super.initState();
    WidgetsBinding.instance.addPostFrameCallback((_) => _start());
  }

  @override
  void dispose() {
    _background?.dispose();
    _calls?.dispose();
    _host?.dispose();
    _net?.dispose();
    super.dispose();
  }

  Future<bool> _askNewIdentity() async {
    final c = _navigator.currentContext;
    return c != null && await askNewIdentity(c);
  }

  Future<void> _start() async {
    final clock = Stopwatch()..start();
    void step(String what) => _note('$what at ${clock.elapsedMilliseconds} ms');
    try {
      if (sphere.isEmpty) throw StateError('The build names no sphere.');
      _note('build ${await buildCommit()}, ${Platform.operatingSystem} '
          '${Platform.operatingSystemVersion}');
      // Android's keystore takes seconds, so it is read while the files are.
      final making = PhoneNetwork.make(
          persona: _persona, askNewIdentity: _askNewIdentity, step: step)
        ..ignore();
      final glp = await resolveGlpPaths();
      step('files copied');
      _file = SphereFile.parse(readSphereFile(glp.sphereDir(sphere)));
      _looks = await Looks.read(glp.rootSelfGlp);
      step('files ready');
      final net = await making;
      _net = net;
      _note('key ${net.key.hex}');
      final support = await getApplicationSupportDirectory();
      final state =
          File('${agentsDirectory(support).path}/$_persona-$sphere.state');
      final store = FileAgentStateStore(state.path);
      // The kind is said once, and kept in a file of its own: a start after a
      // crash has no state, and a child's phone stays a child's.
      final said = File('${state.path}.kind');
      final kind = said.existsSync()
          ? said.readAsStringSync()
          : state.existsSync()
              ? isPerson
              : await _askKind();
      if (!said.existsSync()) {
        said.parent.createSync(recursive: true);
        said.writeAsStringSync(kind, flush: true);
      }
      setState(() => _isPerson = kind == isPerson);
      _note('kind $kind');
      // The program of the app's own package, compiled at its build.
      final built = File(glp.sphereCompiled(sphere));
      final compiled = built.existsSync()
          ? StoredProgram.fromBytes(await built.readAsBytes())
          : null;
      step(compiled == null ? 'source' : 'compiled program read');
      final host = sphereHost(
        agentId: _persona,
        program: glp.sphereProgram(sphere),
        rootSelfGlpPath: glp.rootSelfGlp,
        network: net.network,
        kind: kind,
        services: readServices(glp.coreDir),
        stateStore: store,
        installedApp: await installedApp(),
        compiled: compiled,
      );
      host.onOutput = (line) {
        if (!line.startsWith('[ERROR]')) return;
        _note(line);
        if (mounted) setState(() => _status = line);
      };
      final view = sphereView(host, _file);
      void first() {
        if (view.screen == null) return;
        step('first screen');
        view.removeListener(first);
        if (mounted) setState(() {});
      }

      view.addListener(first);
      void open(String key) =>
          _navigator.currentState?.push(pageOf(view, _file, key));
      if (await SphereBrowser(view, _file, () => _navigator.currentContext)
          .start()) {
        _note('the Browser is there');
      }
      final notices = SphereNotices(_file, open);
      view.onSounds = (key) => notices.sound(key).catchError(_caught);
      // The state is saved when the app goes to the background, and at no
      // other time, as the Grassroots App's is (main_superapp.dart).
      _background = AppLifecycleListener(onStateChange: (now) {
        if (now == AppLifecycleState.paused) {
          final took = Stopwatch()..start();
          host.save().then((saved) {
            _note('save $saved in ${took.elapsedMilliseconds} ms, '
                '${state.lengthSync()} bytes');
          }, onError: _caught);
        } else if (now == AppLifecycleState.resumed) {
          host.resume().catchError(_caught);
        }
      });
      setState(() {
        _host = host;
        _view = view;
      });
      try {
        await host.start();
        step('agent started');
        final from = await notices.start();
        SphereAlarms(view, phoneClock(_file.name), _caught);
        final calls = SphereCalls(view, notices, const NoLiveLink(),
            PhoneCallDevices(_caught), _caught);
        if (mounted) setState(() => _calls = calls);
        if (from != null && from.isNotEmpty) open(from);
      } finally {
        await net.attestation.give(host.agent.runningApp);
      }
      // The network starts behind the first screen.  What the person did
      // before is in the layer's queue.
      try {
        await net.start();
        step(net.transports
            ? 'network ready'
            : 'error: the network has no transport');
      } catch (e, stack) {
        _caught(e, stack);
      }
      await notices.askLeave();
    } catch (e, stack) {
      _caught(e, stack);
    }
  }

  String _report() => [
        '$_name, sphere $sphere',
        ..._log,
        if (_view != null)
          for (final t in _view!.times)
            '${t.act.split(' ').first}: ${t.took.inMilliseconds} ms',
      ].join('\n');

  void _showReport() {
    final text = _report();
    _navigator.currentState?.push(MaterialPageRoute<void>(
        builder: (_) => Scaffold(
              appBar: AppBar(title: const Text('Test log'), actions: [
                IconButton(
                    tooltip: 'Send',
                    icon: const Icon(Icons.share),
                    onPressed: () =>
                        SharePlus.instance.share(ShareParams(text: text))),
              ]),
              body: SingleChildScrollView(
                  padding: const EdgeInsets.all(12),
                  child: SelectableText(text,
                      style: const TextStyle(fontSize: 11))),
            )));
  }

  @override
  Widget build(BuildContext context) {
    final view = _view;
    return ListenableBuilder(
      listenable: view ?? ValueNotifier(0),
      builder: (context, _) => MaterialApp(
        navigatorKey: _navigator,
        builder: (context, child) => switch (_calls) {
          final calls? => SphereCallCover(calls: calls, child: child!),
          null => child!,
        },
        title: _name,
        debugShowCheckedModeBanner: false,
        theme: _looks
                ?.withLook(_name, view?.icon ?? '', view?.family ?? '')
                .theme() ??
            ThemeData(useMaterial3: true),
        home: SaveOnBack(
          save: _host?.save,
          child: _kind != null
              ? SphereKind(sphere: _file, onKind: _kind!.complete)
              : view?.screen == null
              ? Scaffold(
                  appBar: AppBar(title: Text(_name), actions: [
                    if (_isPerson)
                      IconButton(
                          tooltip: 'Test log',
                          icon: const Icon(Icons.article_outlined),
                          onPressed: _showReport),
                  ]),
                  body: Center(
                      child: Padding(
                          padding: const EdgeInsets.all(24),
                          child: Column(
                              mainAxisSize: MainAxisSize.min,
                              children: [
                                if (!_status.startsWith('Error') &&
                                    !_status.startsWith('[ERROR]'))
                                  const CircularProgressIndicator(),
                                const SizedBox(height: 16),
                                Text(_status),
                              ]))))
              : SphereSurface(
                  view: view!,
                  sphere: _file,
                  onReport: _isPerson ? _showReport : null),
        ),
      ),
    );
  }
}
