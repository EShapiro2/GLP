// Nimrod Talmon's, from 58c529aec (nimrodtalmon/GLP-nimrod, branch app-web-relay), changed only where plan 5 Task 4
// names: the network (the browser profile of the networking layer, web/web_network.dart, in place of his relay), the
// screens (main_superapp.dart's, in place of his shell), the key (the layer's), the minute's save (IGLP,
// Persistence: the state is saved when the application goes to the background, "and at no other time"), and no
// resume when the page is left (the running mark stays cleared, as his web_files.dart says it is).
/// The Grassroots App in a browser: the same program and the same screens as on a phone (main_superapp.dart), its
/// files in memory and its state in the browser's storage (web/web_files.dart), and its messages over the
/// networking layer's browser profile, a WebSocket to each rendezvous server and a WebRTC connection to each peer
/// (web/web_network.dart).  No server carries a message between two peers.
///
///     flutter build web --wasm --pwa-strategy=none -t lib/main_web.dart
///
/// The page's address may name the person, `?as=bob`, so that one browser holds two (each kept apart), and start
/// over, `?new`.
///
/// Since the browser design's Task 10 (docs/superpowers/specs/2026-12-11-vouched-browser-design.md, "Pairing
/// (Enter)"): the browser shows its key as a QR code and as text, under My code, takes its guardian's key from the
/// phone's code, scanned or pasted, keeps it in the browser's storage, and at each start tells its agent its side,
/// `browser`, and the guardian it keeps, `guardian(G)`, each the person's act (pairing.dart, [BrowserSide]).
library;

import 'dart:async';
import 'dart:io';
import 'dart:js_interop';

import 'package:flutter/material.dart';
import 'package:glp_runtime/multiagent/glp_network.dart' show Application;
import 'package:grassroots_networking/connect_codes.dart' as gna;
import 'package:web/web.dart' as web;

import 'invitation_code.dart';
import 'isolate_protocol.dart' show runtimeTermOf;
import 'manifests/superapp_ui.dart';
import 'pairing.dart';
import 'superapp_apps.dart';
import 'superapp_host.dart';
import 'ui_runtime/agent_surface.dart';
import 'ui_runtime/look.dart';
import 'ui_runtime/nicknames.dart';
import 'ui_runtime/plain_look.dart';
import 'web/web_files.dart';
import 'web/web_layout.dart';
import 'web/web_network.dart';

/// Whether the page was asked to start over (`?new`): the agent's state in the database is forgotten too.
bool _fresh = false;

void main() {
  WidgetsFlutterBinding.ensureInitialized();
  plainLook.value = true;
  final q = Uri.base.queryParameters;
  WebKept.scope = (q['as'] ?? '').replaceAll(RegExp(r'[^A-Za-z0-9_-]'), '');
  if (q.containsKey('new')) {
    WebKept.clear();
    _fresh = true;
  }
  useMemoryFiles();
  nicknames.attach(_WebNicknameKeeper());
  runApp(const WebApp());
  // The page's own line, which said the app was opening, goes.
  web.document.getElementById('loading')?.remove();
}

class WebApp extends StatelessWidget {
  const WebApp({super.key});

  @override
  Widget build(BuildContext context) => MaterialApp(
        title: 'Grassroots',
        debugShowCheckedModeBanner: false,
        theme: ThemeData(useMaterial3: true, fontFamily: 'Roboto'),
        home: const _Frame(child: WebScreen()),
      );
}

/// The page: the app fills the window.  Since 2026-12-26 a wide window is no longer drawn as a phone in the middle
/// of it (Dan: "The browser UI shouldn't be smartphone based, it should look like a browser not a phone"); the
/// screens lay themselves out for it ([WebScreen], [SuperAppScreens.desktop]).  Was: at 600 pixels or wider, a
/// black phone 0.48 times as wide as it was high, its corners rounded, on a dark ground.
class _Frame extends StatelessWidget {
  final Widget child;
  const _Frame({required this.child});

  @override
  Widget build(BuildContext context) => Scaffold(body: SafeArea(child: child));
}

/// The nicknames the person gives, kept in the browser's storage with her other things (nicknames.dart).
class _WebNicknameKeeper implements NicknameKeeper {
  @override
  String? read() => WebKept.get('nicknames');

  @override
  bool write(String json) => WebKept.set('nicknames', json);
}

/// The browser's guardian, kept in the browser's storage with its other things, the person's under `?as=`, and
/// forgotten with them at `?new` (web/web_files.dart, [WebKept]).
class _WebGuardianKeeper implements GuardianKeeper {
  @override
  String? read() => WebKept.get('guardian');

  @override
  bool write(String key) => WebKept.set('guardian', key);
}

class WebScreen extends StatefulWidget {
  const WebScreen({super.key});
  @override
  State<WebScreen> createState() => _WebScreenState();
}

class _WebScreenState extends State<WebScreen> {
  String _status = 'Starting…';
  SuperAppHost? _host;
  BrowserSide? _side;
  WebNetwork? _net;
  ContractLook? _look;

  @override
  void initState() {
    super.initState();
    WidgetsBinding.instance.addPostFrameCallback((_) => _start());
  }

  @override
  void dispose() {
    _host?.dispose();
    _net?.dispose();
    super.dispose();
  }

  void _say(String s) {
    if (mounted) setState(() => _status = s);
  }

  Future<void> _start() async {
    try {
      _say('Getting Grassroots ready…');
      final root = await layOutBundle(progress: (d, n) => _say('Getting Grassroots ready… ${(100 * d / n).round()}%'));
      final programs = File(root).parent.path;
      final core = '$programs/social/graph/core';
      try {
        _look = (await Looks.read(root)).of(superappContract);
      } catch (_) {}
      // The person's key is the layer's, made from the seed the browser keeps (web/web_network.dart).
      // Since Task 10c (2026-12-18): `?new` forgets everything kept before the layer opens, so that the
      // layer, under the new seed, never loads the queue a person this browser held before kept
      // ("grassroots.queue holds the queue of …"; web/web_files.dart, [startOver]).  Was: the forgetting,
      // `if (_fresh) await WebStateStore.forget();`, after `openWebNetwork()`.
      if (_fresh) await startOver();
      // Since the final review, M2 (2026-12-19): the agent's store opens before the layer, so that a page refused for
      // the state it keeps starts no layer (web/web_network.dart, [openStoreThenNetwork]).  Was:
      // `final net = await openWebNetwork(); _net = net; final store = await WebStateStore.open();`.
      final (store, net) = await openStoreThenNetwork(openWebNetwork);
      _net = net;
      // A browser has no attestation of the app it runs: the web app names itself, its version the build's, and
      // the layer sends its peers the statement that it has no attestation (GNA, Section "Browsers").
      const webApp = Application(developer: 'web', name: 'grassroots.web', version: 1);
      final host = SuperAppHost(
        agentId: 'person',
        program: core,
        rootSelfGlpPath: root,
        network: net.network,
        manifest: superappManifest,
        services: readServices(core),
        stateStore: store,
        installedApp: webApp,
        // Since 2026-12-19: an agent state saved in an earlier form is fatal, and "Could not start" names this
        // fresh start (superapp_host.dart, SavedStateOfEarlierForm).
        freshStart: 'open this page with ?new',
      );
      // What the agent says, and what home does for the person, in the browser's console.
      host.onOutput = (l) => debugPrint('AGENT $l');
      if (Uri.base.queryParameters.containsKey('trace')) {
        host.onLog = (tag, m) {
          if (RegExp(r'nearby|presence|MAD').hasMatch(m)) debugPrint('TRACE $tag ${m.length > 300 ? m.substring(0, 300) : m}');
        };
      }
      host.onUserOutput = (t) => debugPrint('USER ${t.toString().substring(0, t.toString().length.clamp(0, 300))}');
      host.ui.onChange = () {
        if (mounted) setState(() {});
      };
      _say('Starting your agent…');
      await host.start();
      // This side, a browser, and its guardian, where it keeps one, told the agent at each start, after the act
      // that starts the Grassroots App at the first (pairing.dart, BrowserSide).
      // The cards of the pairing go to the browser's layer through the host's network (Task 10b).
      final side = BrowserSide(_WebGuardianKeeper(), (t) => host.act(runtimeTermOf(t)), network: host.network);
      _side = side;
      await side.start();
      // The agent's state is kept when the page is hidden or left, as a phone keeps it when the app goes to the
      // background, and the agent goes on: a page in another tab, or behind a locked screen, still answers the
      // people it knows while the browser lets it run.
      // A page left is not resumed: the save clears the running mark, and a resume would set it again, so that the
      // next start would be taken for a crash (web_files.dart, WebStateStore.saveRunning).  A page hidden as it is
      // left resumes only if it is not being left.
      var leaving = false;
      void keep(String why, {required bool goOn}) {
        debugPrint('PAGE $why: saving');
        unawaited(host.save().then((ok) => goOn && !leaving ? host.resume() : null));
      }
      web.document.addEventListener('visibilitychange',
          ((web.Event _) { if (web.document.visibilityState == 'hidden') keep('hidden', goOn: true); }).toJS);
      web.window.addEventListener('pagehide', ((web.Event _) {
        leaving = true;
        keep('left', goOn: false);
      }).toJS);
      setState(() => _host = host);
    } catch (e, st) {
      _say('Could not start: $e\n${st.toString().split('\n').take(4).join('\n')}');
    }
  }

  @override
  Widget build(BuildContext context) {
    final host = _host;
    if (host == null) {
      return Center(
          child: Padding(
        padding: const EdgeInsets.all(24),
        child: Text(_status, textAlign: TextAlign.center, style: const TextStyle(color: Colors.grey)),
      ));
    }
    // Home, and each mini-app the person installed on a screen of its own, as on a phone (main_superapp.dart).
    // My code: the browser's key, for the guardian's phone to scan, and its guardian (pairing.dart).
    // Since 2026-12-26: in a wide window a page of a browser, the top bar, the side list and the screen beside it,
    // home without a phone's bar of its own, and My code's two parts side by side (Dan: "it should look like a
    // browser not a phone").  Was: the SuperAppScreens alone, home with its bar, and My code's parts one under the
    // other in a SingleChildScrollView.
    return LayoutBuilder(builder: (context, c) {
      final wide = c.maxWidth >= SuperAppScreens.desktopMinWidth;
      final home = AgentSurface(agentId: 'person', runtime: host.ui, icon: _look?.icon, showBar: !wide);
      final screens = SuperAppScreens(
        host: host,
        desktop: true,
        codeLabel: 'Pair with your phone',
        home: _look == null ? home : Theme(data: _look!.theme(), child: home),
        // Since Task 10c (2026-12-18), and Invite by link: the invitation link as a QR code and as text, and a link
        // scanned or pasted (invitation_code.dart).
        code: WebCodePage(
          // Since 2026-12-25: the one-scan pairing first, by home's request Show a pairing code (pairing.dart).
          pairing: BrowserCode(me: host.key, side: _side!, bridge: host.ui.bridge),
          invitation: InvitationCode(bridge: host.ui.bridge, scan: gna.scanCode),
        ),
      );
      return wide ? Column(children: [WebTopBar(side: _side), Expanded(child: screens)]) : screens;
    });
  }
}
