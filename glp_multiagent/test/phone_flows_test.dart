/// The person's flows on the phone, by taps alone (grassroots_shell.dart, described.dart): Alice's phone and a bot's
/// in one process; she sets up her identity and lets people nearby see her, choosing the rule for her identity;
/// finds the bot under People, makes friends with it, choosing the rule for friends; trusts its apps, installs Chess
/// from the Store, opens it from home, says yes to the bot's invitations, and plays: in Chess her identity and the
/// friendship are taken by her rules (ui_runtime/routing.dart).  Each step is one PNG where DEMO_SHOTS names a
/// directory.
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
import 'package:glp_multiagent/ui_runtime/described_names.dart';
import 'package:glp_multiagent/ui_runtime/routing.dart';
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
  await (FontLoader('ChessGlyphs')..addFont(b('assets/fonts/ChessGlyphs.ttf'))).load();
  await (FontLoader('MaterialIcons')..addFont(b('$mat/MaterialIcons-Regular.otf'))).load();
}

void main() {
  final programs = programsDir();
  final shots = Platform.environment['DEMO_SHOTS'];

  testWidgets('phone flows: Alice, by taps alone, meets the bot, befriends it, installs an app and opens it', (tester) async {
    await _fonts();
    keyName = personName;
    addTearDown(() => keyName = null);
    tester.view.physicalSize = const Size(420, 780);
    tester.view.devicePixelRatio = 1.0;
    addTearDown(tester.view.reset);

    await tester.runAsync(() async {
      final out = await Process.run(
          'bash', ['-c', "printf ':artefact ../programs/apps/gsg ../programs/social/graph/core\\n:artefact ../programs/apps/app ../programs/social/graph/core\\n:artefact ../programs/apps/gsn ../programs/social/graph/core\\n:artefact ../programs/apps/chess ../programs/social/graph/core\\n:artefact ../programs/apps/chat ../programs/social/graph/core\\n:quit\\n' | bin/glpc"],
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
    final looks = Looks.readSync('$programs/self.glp');
    final look = looks.of(superappContract);
    final described = CarriedDescriptions.read(programs);
    // Alice's routing rules, empty at first: nothing is taken for her until she chooses a rule.
    final rules = RoutingRules();
    final routing = RoutingScript(rules)..onAct = (app, w) => print('alice RULE in $app: $w');
    final shell = GlobalKey<GrassrootsShellState>();
    final board = GlobalKey();
    await tester.pumpWidget(RepaintBoundary(
      key: board,
      child: Container(
        color: const Color(0xFF2B2B33),
        padding: const EdgeInsets.all(10),
        child: Container(
          padding: const EdgeInsets.all(8),
          decoration: BoxDecoration(color: Colors.black, borderRadius: BorderRadius.circular(34)),
          child: ClipRRect(
            borderRadius: BorderRadius.circular(26),
            child: MaterialApp(
              debugShowCheckedModeBanner: false,
              theme: ThemeData(useMaterial3: true, fontFamily: 'Roboto'),
              home: Scaffold(
                body: GrassrootsShell(
                  key: shell,
                  host: alice.host,
                  described: described,
                  rules: rules,
                  appHome: true,
                  looks: looks,
                  system: Theme(
                      data: look.theme(fontFamily: 'AppFont'),
                      child: AgentSurface(agentId: 'alice', runtime: alice.ui, icon: look.icon, bare: true)),
                ),
              ),
            ),
          ),
        ),
      ),
    ));

    void tickAll() {
      for (final p in policies) {
        p.tick();
      }
      routing.runAll(alice.host.apps, described.byApp, together: policies.first.together);
      for (final b in bots) {
        b.home.tick();
        b.tick();
      }
    }

    Future<void> settle([int n = 5]) async {
      for (var i = 0; i < n; i++) {
        await tester.runAsync(() => Future<void>.delayed(const Duration(milliseconds: 150)));
        await tester.pump(const Duration(milliseconds: 100));
        tickAll();
      }
    }

    var n = 0;
    Future<void> shot(String what) async {
      await settle();
      n++;
      // ignore: avoid_print
      print('STEP $n: $what');
      if (shots == null) return;
      final boundary = board.currentContext!.findRenderObject()! as RenderRepaintBoundary;
      final bytes = await tester.runAsync(() async {
        final img = await boundary.toImage(pixelRatio: 1.5);
        final d = await img.toByteData(format: ui.ImageByteFormat.png);
        return d!.buffer.asUint8List();
      });
      Directory(shots).createSync(recursive: true);
      File('$shots/${n.toString().padLeft(2, '0')}.png').writeAsBytesSync(bytes!);
    }

    Future<void> until(String what, bool Function() t, {int seconds = 90}) async {
      final end = DateTime.now().add(Duration(seconds: seconds));
      while (!t()) {
        if (DateTime.now().isAfter(end)) {
          await shot('TIMED OUT: $what');
          throw StateError('timed out: $what');
        }
        await settle(1);
      }
    }

    bool seen(Finder f) => f.evaluate().isNotEmpty;
    Future<void> tap(Finder f, String what) async {
      await until('to see $what', () => seen(f));
      await tester.ensureVisible(f.last);
      await tester.pump();
      await tester.tap(f.last);
      await settle(3);
    }
    Finder key(String k) => find.byKey(ValueKey('ui:$k'));
    Finder text(String t) => find.text(t);

    final botName = PersonNames.of(GAtom(bob.key)) ?? bob.key;

    await until('home', () => seen(key('landmark:People')));
    await shot('home: the apps and the places of the phone');

    // Her identity and her place, by her own taps in Settings; the rule for her identity offered once, and taken.
    bool holds(String f) => AppHomeAtoms.of(alice.host).any((a) => (a is GAtom && a.name == f) || (a is GStruct && a.functor == f));
    await tap(key('landmark:Settings'), 'Settings');
    await tap(text('Set up my identity'), 'Set up my identity');
    await until('her identity', () => holds('identity'));
    await until('the rule for her identity', () => seen(key('rule')));
    await shot('Settings: identity set up; the rule offered');
    await tap(key('rule:yes'), 'yes to the rule');
    expect(rules.value, {'establish': true});
    await tap(text('Let people nearby see me'), 'Let people nearby see me');
    await until('her place open', () => holds('open_place'));
    await tap(key('back'), 'back home');

    await tap(key('landmark:People'), 'People');
    await until('the bot nearby', () => seen(text(botName)));
    await shot('People: the bot is nearby');

    await tap(text('Make friends'), 'Make friends');
    await shot('Make friends: who?');
    await tap(find.descendant(of: find.byType(BottomSheet), matching: text(botName)), 'the bot in the chooser');
    bool has(String f, String arg) => AppHomeAtoms.of(alice.host).any((a) => a is GStruct && a.functor == f && formatTerm(a).contains(arg));
    await until('the bot a friend', () => has('friend', bob.key));
    await until('the joint rule', () => seen(key('rule')));
    await shot('friends with the bot; the rule for friends offered');
    await tap(key('rule:yes'), 'yes to the joint rule');
    expect(rules.joined, ['befriend']);

    await tap(find.byKey(ValueKey('ui:item:${bob.key}')).evaluate().isEmpty ? text(botName) : find.byKey(ValueKey('ui:item:${bob.key}')), 'the bot');
    await shot('the bot\'s page');
    await tap(text('Trust their apps'), 'Trust their apps');
    await shot('trusts the bot\'s apps');
    // Trust is hers alone, not taken with the bot: no rule is offered for it.
    await settle(5);
    expect(seen(key('rule')), isFalse);

    await tap(key('back'), 'back');
    await tap(key('back'), 'back home');
    await tap(key('landmark:Store'), 'Store');
    await until('Chess offered', () => seen(text('Chess')));
    await shot('Store: the apps the bot sent');
    await tap(text('Chess'), 'Chess');
    await shot('Chess\'s sheet');
    await tap(text('Install'), 'Install');
    await until('Chess installed', () => alice.app('chess') != null);
    await shot('Chess installed: home');

    await tap(key('landmark:Settings'), 'Settings');
    await shot('Settings');
    await tap(key('back'), 'back home');
    await tap(key('device:System'), 'System');
    await shot('System');
    await tap(find.byKey(const ValueKey('shell:home')), 'home');
    await tap(text('Chess'), 'Chess icon');
    await until('Chess open', () => seen(text('Opening Chess…')) == false);
    await shot('Chess open');

    // Her identity in Chess, by her rule.
    String cv() => formatTerm(alice.app('chess')?.bridge.construct(0)?.view ?? const GList([]));
    await until('her identity in Chess, by her rule', () => cv().contains('identity'));
    // The bot invites her to Chess; she says yes on home.
    shell.currentState!.home();
    await settle();
    // The bot invites her to its apps, one at a time; she says yes to each on home, till she is in Chess with it.
    bool inChess() => AppHomeAtoms.of(alice.host)
        .any((a) => a is GStruct && a.functor == 'participant' && formatTerm(a).contains('Chess') && formatTerm(a).contains(bob.key));
    var asked = 0;
    final end = DateTime.now().add(const Duration(seconds: 150));
    while (!inChess()) {
      if (DateTime.now().isAfter(end)) throw StateError('timed out: in Chess with the bot');
      if (seen(text('yes'))) {
        if (asked++ == 0) await shot('home: the bot invites her to one of its apps');
        await tap(text('yes'), 'yes to an invitation');
      }
      await settle(2);
    }
    shell.currentState!.open('chess');
    await settle();
    // Friends in Chess, by her joint rule: the bot came to know her and befriended her there, as on home.
    bool friendsInChess() => (AppHome.atomsOfView(alice.app('chess')?.bridge.construct(0)?.view) ?? const <GTerm>[])
        .any((a) => a is GStruct && a.functor == 'friend' && formatTerm(a).contains(bob.key));
    await until('friends in Chess, by her rule', friendsInChess, seconds: 90);
    await shot('Chess: friends with the bot, by her rule');

    await tap(text('New game'), 'New game');
    await shot('New game sheet');
    await tap(key('submit'), 'start');
    await until('the game screen', () => seen(text('Game1')));
    await shot('a game with the bot');

    String? caption() {
      final f = find.byWidgetPredicate((w) => w.key is ValueKey<String> && (w.key as ValueKey<String>).value.endsWith(':caption') && (w.key as ValueKey<String>).value.startsWith('ui:pic:') && !(w.key as ValueKey<String>).value.contains('sheet:'));
      return f.evaluate().isEmpty ? null : (f.evaluate().first.widget as Text).data;
    }
    // A move: two taps on the game's own board, the square it is from and the square it goes to.
    Future<void> move(String from, String to) async {
      int sq(String a) => (int.parse(a[1]) - 1) * 8 + (a.codeUnitAt(0) - 97);
      await tap(find.byKey(ValueKey('ui:pic:Board:${sq(from)}')), from);
      await shot('picked $from on the board');
      await tap(find.byKey(ValueKey('ui:pic:Board:${sq(to)}')), to);
      await settle();
    }

    final before = caption();
    await move('e2', 'e4');
    await until('the bot answers', () => caption() != null && caption() != before && caption()!.startsWith('White'), seconds: 60);
    await shot('after e4 and the bot\'s answer: ${caption()}');
    final mid = caption();
    await move('d2', 'd4');
    await until('the bot answers again', () => caption() != mid && caption()!.startsWith('White'), seconds: 60);
    await shot('after d4 and the bot\'s answer: ${caption()}');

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
