/// A demo walk of the Grassroots App on two phones in one process (as superapp_apps_test.dart),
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
import 'package:glp_multiagent/grassroots_shell.dart';
import 'package:glp_multiagent/superapp_described.dart';
import 'package:glp_multiagent/superapp_host.dart';
import 'package:glp_multiagent/ui_runtime/agent_surface.dart';
import 'package:glp_multiagent/ui_runtime/bridge.dart';
import 'package:glp_multiagent/ui_runtime/look.dart';
import 'package:glp_multiagent/ui_runtime/runtime.dart';
import 'package:glp_multiagent/ui_runtime/term.dart';
import 'package:glp_runtime/multiagent/simulation_network.dart' show generateKeyPair;

import 'helpers/carried.dart';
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
          formatTerm(c.widget).contains('form($kind, ') &&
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

  testWidgets('demo walk: two phones befriend, install Friendship, invite, and know each other', (tester) async {
    await _fonts();
    tester.view.physicalSize = const Size(820, 800);
    tester.view.devicePixelRatio = 1.0;
    addTearDown(tester.view.reset);

    await tester.runAsync(() async {
      final out = await Process.run(
          'bash', ['-c', "printf ':artefact ../programs/apps/gsg ../programs/social/graph/core\\n:quit\\n' | bin/glpc"],
          workingDirectory: Directory('$programs/../glp_runtime').absolute.path);
      expect('${out.stdout}${out.stderr}', contains('gsg.glpw'));
    });

    final air = Air();
    Future<_Phone> phone(String name) async {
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
      await p.until(() => p.form() != null);
      return p;
    }

    final alice = (await tester.runAsync(() => phone('alice')))!;
    final bob = (await tester.runAsync(() => phone('bob')))!;
    final look = Looks.readSync('$programs/self.glp').of(superappContract);
    final described = CarriedDescriptions.read(programs);
    expect(described.byApp.keys, contains('friendship'));

    final shells = <String, GlobalKey<GrassrootsShellState>>{};
    Widget frame(_Phone p) => Column(children: [
          Padding(
              padding: const EdgeInsets.all(6),
              child: Text(p.name == 'alice' ? 'Alice\'s phone' : 'Bob\'s phone',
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
                    appHome: false,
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

    // The agents' timers run in the real zone, the network's and the screens' in the test's: each
    // tenth of a second both are let run.
    Future<void> wait(_Phone p, bool Function() t) async {
      final end = DateTime.now().add(const Duration(seconds: 120));
      while (!t()) {
        if (DateTime.now().isAfter(end)) throw StateError('${p.name}: timed out');
        await tester.runAsync(() => Future<void>.delayed(const Duration(milliseconds: 100)));
        await tester.pump(const Duration(milliseconds: 100));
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

    await shot('both phones start: home');

    alice.request(const GAtom('open_place'));
    bob.request(const GAtom('open_place'));
    await wait(alice, () => alice.card('nearby', bob.key) != null);
    await shot('each opens Nearby; Alice sees Bob nearby');

    alice.answer(alice.card('nearby', bob.key)!, 'befriend');
    await wait(bob, () => bob.card('from') != null);
    await shot('Alice picks befriend; Bob is asked');

    bob.answer(bob.card('from')!, 'yes');
    await wait(alice, () => alice.notices().any((m) => m.contains('connected') && m.contains(bob.key)));
    await wait(bob, () => bob.notices().any((m) => m.contains('connected') && m.contains(alice.key)));
    await shot('Bob says yes: they are friends');

    for (final p in [alice, bob]) {
      installCarried(programs, 'friendship').forEach(p.request);
    }
    await wait(alice, () => alice.app('friendship') != null);
    await wait(bob, () => bob.app('friendship') != null);
    await wait(alice, () => alice.card('invitation', 'friendship') != null);
    await shot('each installs Friendship: a tab appears; Alice sees an invite card for Bob');

    alice.answer(alice.card('invitation', 'friendship')!, 'invite');
    await wait(bob, () => bob.card('invited') != null);
    await shot('Alice invites Bob; Bob is asked');

    bob.answer(bob.card('invited')!, 'yes');
    String viewOf(_Phone p) => formatTerm(p.app('friendship')?.bridge.construct(0)?.view ?? const GList([]));
    await wait(alice, () => viewOf(alice).contains('view('));
    await wait(bob, () => viewOf(bob).contains('view('));
    await tab(alice, 'friendship');
    await tab(bob, 'friendship');
    await shot('Bob accepts; each opens the Friendship tab');

    OpenConstruct menu(_Phone p) => p.app('friendship')!.bridge.constructs
        .firstWhere((c) => c.id != 0 && formatTerm(c.widget).contains('social_menu'));
    void propose(_Phone p, GTerm act) {
      final r = menu(p);
      p.app('friendship')!.bridge.grant(r.id, questionAt(r.view) ?? const GList([]), GStruct('propose', [act]));
    }

    for (final p in [alice, bob]) {
      propose(p, GStruct('establish', [GAtom(p.key)]));
    }
    await wait(alice, () => viewOf(alice).contains('identity'));
    await wait(bob, () => viewOf(bob).contains('identity'));
    await shot('each sets up an identity in Friendship');

    propose(alice, GStruct('acquaint', [GAtom(alice.key), GAtom(bob.key)]));
    OpenConstruct? asked() => bob.app('friendship')!.bridge.constructs
        .where((c) => c.id != 0 && _questionIn(c.view) != null && !formatTerm(c.widget).contains('social_menu'))
        .firstOrNull;
    await wait(bob, () => asked() != null);
    await shot('Alice asks to know Bob; Bob is asked on his Friendship screen');

    final q = asked()!;
    bob.app('friendship')!.bridge.grant(q.id, _questionIn(q.view)!, const GAtom('yes'));
    await wait(alice, () => viewOf(alice).contains('knows') && viewOf(alice).contains(bob.key) && viewOf(bob).contains('knows'));
    await shot('Bob says yes: each knows the other');

    await tab(alice, 'home');
    await tab(bob, 'home');
    await shot('back on home');

    await tester.pumpWidget(const SizedBox());
    alice.host.dispose();
    bob.host.dispose();
    await tester.runAsync(() => Future<void>.delayed(const Duration(milliseconds: 300)));
  }, timeout: const Timeout(Duration(minutes: 8)));
}
