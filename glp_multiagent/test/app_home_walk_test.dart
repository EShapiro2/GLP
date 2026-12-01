/// A walk of the Grassroots App with home as App's own app (app_home.dart, EShapiro2/GLP#189), as the demo walk on two phones in one process (as superapp_apps_test.dart),
/// drawn as each person sees it: home, and a tab for each installed mini-app (GrassrootsShell),
/// each phone's home in the look of the App contract.  At each step both phones are written as
/// one PNG where DEMO_SHOTS names a directory.  The persons' answers are given on the cards'
/// questions as superapp_apps_test.dart gives them; the tabs are tapped.
library;

import 'dart:io';
import 'dart:typed_data';
import 'dart:ui' as ui;

import 'package:flutter/material.dart';
import 'package:flutter/rendering.dart';
import 'package:flutter/services.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/manifests/superapp_ui.dart';
import 'package:glp_multiagent/app_bot.dart';
import 'package:glp_multiagent/app_home.dart';
import 'package:glp_multiagent/grassroots_shell.dart';
import 'package:glp_multiagent/superapp_described.dart';
import 'package:glp_multiagent/superapp_host.dart';
import 'package:glp_multiagent/ui_runtime/agent_surface.dart';
import 'package:glp_multiagent/ui_runtime/bridge.dart';
import 'package:glp_multiagent/ui_runtime/look.dart';
import 'package:glp_multiagent/ui_runtime/runtime.dart';
import 'package:glp_multiagent/ui_runtime/term.dart';
import 'package:glp_runtime/multiagent/simulation_network.dart' show generateKeyPair;

import 'helpers/air.dart';
import 'programs_dir.dart';

GList? _questionIn(GTerm v) {
  final p = questionAt(v);
  if (p != null) return p;
  final kids = v is GStruct ? v.args : v is GList ? v.items : const <GTerm>[];
  for (final a in kids) {
    final q = _questionIn(a);
    if (q != null) return q;
  }
  return null;
}

class _Phone {
  final String name;
  final SuperAppHost host;
  _Phone(this.name, this.host);
  UiRuntime get ui => host.ui;
  String get key => host.key;

  Future<void> until(bool Function() test, {int seconds = 120}) async {
    final end = DateTime.now().add(Duration(seconds: seconds));
    while (!test()) {
      if (DateTime.now().isAfter(end)) throw StateError('$name: timed out');
      await Future<void>.delayed(const Duration(milliseconds: 100));
    }
  }

  OpenConstruct? _find(UiRuntime r, bool Function(OpenConstruct c) p) {
    for (final c in r.bridge.constructs) {
      if (c.id != 0 && p(c)) return c;
    }
    return null;
  }

  OpenConstruct? form() => _find(ui, (c) => formatTerm(c.widget).startsWith('input_box(menu('));
  void request(GTerm r) => ui.bridge.grant(form()!.id, questionAt(form()!.view)!, r);
  OpenConstruct? card(String kind, [String? has]) => _find(
      ui,
      (c) =>
          formatTerm(c.widget).startsWith('form($kind,') &&
          _questionIn(c.view) != null &&
          (has == null || formatTerm(c.view).contains(has)));
  void answer(OpenConstruct c, String a) => ui.bridge.grant(c.id, _questionIn(c.view)!, GAtom(a));
  List<String> notices() {
    final v = ui.bridge.construct(0)?.view;
    return [if (v is GList) for (final m in v.items) formatTerm(m)];
  }

  UiRuntime? app(String a) => host.apps[a];
}

Future<void> _fonts() async {
  Future<ByteData> b(String p) async => ByteData.view(File(p).readAsBytesSync().buffer);
  final mat = '${Platform.environment['FLUTTER_ROOT'] ?? '/home/claude/flutter'}/bin/cache/artifacts/material_fonts';
  final r = FontLoader('Roboto')
    ..addFont(b('$mat/Roboto-Regular.ttf'))
    ..addFont(b('$mat/Roboto-Bold.ttf'))
    ..addFont(b('$mat/Roboto-Medium.ttf'));
  await r.load();
  final a = FontLoader('AppFont')
    ..addFont(b('$mat/Roboto-Regular.ttf'))
    ..addFont(b('$mat/Roboto-Bold.ttf'));
  await a.load();
  await (FontLoader('MaterialIcons')..addFont(b('$mat/MaterialIcons-Regular.otf'))).load();
}

void main() {
  final programs = programsDir();
  final shots = Platform.environment['DEMO_SHOTS'];

  testWidgets('app home walk: home is App; Alice meets a bot, befriends it, installs Friendship it offers, and they use it', (tester) async {
    await _fonts();
    tester.view.physicalSize = const Size(820, 800);
    tester.view.devicePixelRatio = 1.0;
    addTearDown(tester.view.reset);

    await tester.runAsync(() async {
      final out = await Process.run(
          'bash', ['-c', "printf ':artefact ../programs/apps/gsg ../programs/social/graph/core\\n:artefact ../programs/apps/app ../programs/social/graph/core\\n:artefact ../programs/apps/gsn ../programs/social/graph/core\\n:quit\\n' | bin/glpc"],
          workingDirectory: Directory('$programs/../glp_runtime').absolute.path);
      expect('${out.stdout}${out.stderr}', contains('gsg.glpw'));
    });

    final air = Air();
    final policies = <AppHome>[];
    final bots = <AppBot>[];
    Future<_Phone> phone(String name, {bool bot = false}) async {
      final host = SuperAppHost(
        agentId: name,
        program: '$programs/social/graph/core',
        rootSelfGlpPath: '$programs/self.glp',
        network: AirNetwork(generateKeyPair(), air),
        manifest: superappManifest,
        installedApp: air.application,
      );
      await host.start();
      final p = _Phone(name, host);
      if (bot) {
        final b = AppBot(host)..onAct = (w) => print('$name BOT: $w');
        bots.add(b);
        b.start();
      } else {
        final policy = AppHome(host)..onAct = (w) => print('$name POLICY: $w');
        policies.add(policy);
        policy.start();
      }
      await p.until(() => p.form() != null);
      return p;
    }

    final alice = (await tester.runAsync(() => phone('alice')))!;
    final bob = (await tester.runAsync(() => phone('bob', bot: true)))!;
    final look = Looks.readSync('$programs/self.glp').of(superappContract);
    final described = CarriedDescriptions.read(programs);
    expect(described.byApp.keys, contains('friendship'));

    final shells = <String, GlobalKey<GrassrootsShellState>>{};
    Widget frame(_Phone p) => Column(children: [
          Padding(
              padding: const EdgeInsets.all(6),
              child: Text(p.name == 'alice' ? 'Alice\'s phone' : 'Bot\'s phone (a bot)',
                  style: const TextStyle(color: Colors.white, fontSize: 14, fontFamily: 'Roboto'))),
          Container(
            width: 380,
            height: 740,
            padding: const EdgeInsets.all(8),
            decoration: BoxDecoration(color: Colors.black, borderRadius: BorderRadius.circular(34)),
            child: ClipRRect(
              borderRadius: BorderRadius.circular(26),
              child: MaterialApp(
                debugShowCheckedModeBanner: false,
                theme: ThemeData(useMaterial3: true, fontFamily: 'Roboto'),
                home: Scaffold(
                  body: KeyedSubtree(
                   key: ValueKey('screens:${p.name}'),
                   child: GrassrootsShell(
                    key: shells.putIfAbsent(p.name, () => GlobalKey<GrassrootsShellState>()),
                    host: p.host,
                    described: described,
                    appHome: true,
                    system: Theme(
                        data: look.theme(fontFamily: 'AppFont'),
                        child: AgentSurface(agentId: p.name, runtime: p.ui, icon: look.icon, bare: true)),
                  ),
                  ),
                ),
              ),
            ),
          ),
        ]);

    final board = GlobalKey();
    await tester.pumpWidget(Directionality(
      textDirection: TextDirection.ltr,
      child: RepaintBoundary(
        key: board,
        child: Container(
          color: const Color(0xFF2B2B33),
          padding: const EdgeInsets.all(10),
          child: Row(mainAxisAlignment: MainAxisAlignment.spaceEvenly, children: [frame(alice), frame(bob)]),
        ),
      ),
    ));

    var n = 0;
    Future<void> shot(String what) async {
      for (var i = 0; i < 5; i++) {
        await tester.runAsync(() => Future<void>.delayed(const Duration(milliseconds: 150)));
        await tester.pump(const Duration(milliseconds: 100));
      }
      n++;
      // ignore: avoid_print
      print('STEP $n: $what');
      if (shots == null) return;
      final boundary = board.currentContext!.findRenderObject()! as RenderRepaintBoundary;
      final bytes = await tester.runAsync(() async {
        final img = await boundary.toImage(pixelRatio: 2.0);
        final d = await img.toByteData(format: ui.ImageByteFormat.png);
        return d!.buffer.asUint8List();
      });
      Directory(shots).createSync(recursive: true);
      File('$shots/${n.toString().padLeft(2, '0')}.png').writeAsBytesSync(bytes!);
    }

    // The persons' scripts are ticked here too, their timers being in the test's zone at times.
    void tickAll() {
      for (final p in policies) {
        p.tick();
      }
      for (final b in bots) {
        b.home.tick();
        b.tick();
      }
    }
    // The agents' timers run in the real zone, the network's and the screens' in the test's: each
    // tenth of a second both are let run.
    Future<void> wait(_Phone p, bool Function() t) async {
      final end = DateTime.now().add(const Duration(seconds: 120));
      while (!t()) {
        if (DateTime.now().isAfter(end)) throw StateError('${p.name}: timed out');
        await tester.runAsync(() => Future<void>.delayed(const Duration(milliseconds: 100)));
        await tester.pump(const Duration(milliseconds: 100));
        tickAll();
      }
    }
    // Where a person goes on her phone: 'home' the System program (the super-app's own screen), 'app' App's home,
    // any other an installed app, opened from home.
    Future<void> tab(_Phone p, String a) async {
      final sh = shells[p.name]!.currentState!;
      if (a == 'home') {
        sh.system();
      } else if (a == 'app') {
        sh.home();
      } else {
        sh.open(a);
      }
      await tester.pump();
    }


    // App's screen of a phone: its request form, its questions, its state.
    UiRuntime appUi(_Phone p) => p.app('app')!;
    String appView(_Phone p) => formatTerm(p.app('app')?.bridge.construct(0)?.view ?? const GList([]));
    List<GTerm> atoms(_Phone p) => AppHomeAtoms.of(p.host);
    void propose(_Phone p, String miniapp, GTerm act) {
      final r = p.app(miniapp)!.bridge.constructs.firstWhere((c) => c.id != 0 && formatTerm(c.widget).contains('social_menu'));
      p.app(miniapp)!.bridge.grant(r.id, questionAt(r.view) ?? const GList([]), GStruct('propose', [act]));
    }
    Future<void> act(_Phone p, String miniapp, GTerm a, bool Function() done) async {
      final end = DateTime.now().add(const Duration(seconds: 120));
      var last = DateTime(2000);
      while (!done()) {
        if (DateTime.now().isAfter(end)) throw StateError('${p.name}: ${formatTerm(a)} timed out');
        if (DateTime.now().difference(last) > const Duration(seconds: 5)) {
          last = DateTime.now();
          propose(p, miniapp, a);
        }
        await tester.runAsync(() => Future<void>.delayed(const Duration(milliseconds: 100)));
        await tester.pump(const Duration(milliseconds: 100));
        tickAll();
      }
    }
    OpenConstruct? asked(_Phone p, String miniapp) => p.app(miniapp)?.bridge.constructs
        .where((c) => c.id != 0 && AppHome.questionIn(c.view) != null && !formatTerm(c.widget).contains('social_menu'))
        .firstOrNull;
    Future<void> yesAll(_Phone p, String miniapp, bool Function() done) async {
      final end = DateTime.now().add(const Duration(seconds: 240));
      while (!done()) {
        if (DateTime.now().isAfter(end)) throw StateError('${p.name}: timed out');
        final q = asked(p, miniapp);
        if (q != null) p.app(miniapp)!.bridge.grant(q.id, AppHome.questionIn(q.view)!, const GAtom('yes'));
        await tester.runAsync(() => Future<void>.delayed(const Duration(milliseconds: 150)));
        await tester.pump(const Duration(milliseconds: 100));
        tickAll();
      }
    }
    bool has(_Phone p, bool Function(GTerm a) t) => atoms(p).any(t);
    bool fact(GTerm a, String f, [String? arg]) =>
        (a is GAtom && a.name == f && arg == null) ||
        (a is GStruct && a.functor == f && (arg == null || formatTerm(a).contains(arg)));


    await wait(alice, () => alice.app('app') != null && appView(alice).contains('view('));
    await shot('Alice\'s phone starts: home is App, drawn from App.ui; the super-app\'s own screen is System. Right: the bot');

    await act(alice, 'app', GStruct('establish', [GAtom(alice.key)]), () => has(alice, (a) => fact(a, 'identity')));
    await act(alice, 'app', GStruct('open_place', [GAtom(alice.key)]), () => has(alice, (a) => fact(a, 'open_place')));
    await wait(alice, () => alice.notices().any((m) => m.contains('connected') && m.contains(bob.key)));
    await shot('Alice sets up her identity and opens her place in App; the system\'s Nearby opens with it');

    await tab(alice, 'home');
    await shot('Alice\'s System screen: the bot nearby; App connects with it by itself');
    await wait(alice, () => alice.notices().any((m) => m.contains('connected') && m.contains(bob.key)));
    await tab(alice, 'app');
    await wait(alice, () => has(alice, (a) => fact(a, 'nearby', bob.key)));
    await shot('connected: App sees the bot nearby (People)');

    await act(alice, 'app', GStruct('acquaint', [GAtom(alice.key), GAtom(bob.key)]), () => has(alice, (a) => fact(a, 'knows', bob.key)));
    await wait(bob, () => has(bob, (a) => fact(a, 'knows', alice.key)));
    await act(alice, 'app', GStruct('befriend', [GAtom(alice.key), GAtom(bob.key)]), () => has(alice, (a) => fact(a, 'friend', bob.key)));
    await wait(alice, () => has(alice, (a) => fact(a, 'program', 'Friendship')));
    await shot('Make friends with the bot; it offers its apps: Available apps');

    await act(alice, 'app', GStruct('trust', [GAtom(alice.key), GAtom(bob.key)]), () => has(alice, (a) => fact(a, 'trusts_developer', bob.key)));
    final prog = atoms(alice).firstWhere((a) => a is GStruct && a.functor == 'program' && formatTerm(a).contains('Friendship')) as GStruct;
    await act(alice, 'app', GStruct('install', [GAtom(alice.key), prog.args[0], prog.args[1]]), () => has(alice, (a) => fact(a, 'installed')));
    await wait(alice, () => alice.app('friendship') != null);
    await shot('Alice trusts the bot as a developer and installs Friendship: the system installs it');

    // The bot invites her to Friendship, and she says yes, in App.
    await yesAll(alice, 'app', () => has(alice, (a) => fact(a, 'participant', bob.key) && formatTerm(a).contains('Friendship')));
    await shot('the bot invites Alice to Friendship; she says yes');

    String fv(_Phone p) => formatTerm(p.app('friendship')?.bridge.construct(0)?.view ?? const GList([]));
    await wait(bob, () => bob.app('friendship') != null);
    await tab(alice, 'friendship');
    await wait(alice, () => fv(alice).contains('view('));
    await act(alice, 'friendship', GStruct('establish', [GAtom(alice.key)]), () => fv(alice).contains('identity'));
    await act(alice, 'friendship', GStruct('acquaint', [GAtom(alice.key), GAtom(bob.key)]), () => fv(alice).contains('knows(') && fv(alice).contains(bob.key));
    await shot('In Friendship: Alice asks to know the bot; it said yes');

    await tab(alice, 'app');
    await shot('back on Home: Friendship under Apps');

    await tester.pumpWidget(const SizedBox());
    for (final p in policies) {
      p.dispose();
    }
    for (final b in bots) {
      b.dispose();
    }
    alice.host.dispose();
    bob.host.dispose();
    await tester.runAsync(() => Future<void>.delayed(const Duration(milliseconds: 300)));
  }, timeout: const Timeout(Duration(minutes: 10)));
}
