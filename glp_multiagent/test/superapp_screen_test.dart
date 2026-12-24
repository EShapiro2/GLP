/// The Grassroots App's own screen: a person trusts a compiler, installs a
/// certified mini-app, opens her place, befriends a friend nearby and invites
/// him to the mini-app --- every act willed on the screen, through the
/// construct the Dart bridge draws for each question of `home.vglp`.
///
/// alice and bob are two phones over one [Air] (helpers/superapp_phone.dart),
/// each at the entry of the released app, `superapp`, as in
/// superapp_nearby_test.dart, since the operating system opens a channel only
/// to a peer the layer attests (GSA T14, 2026-12-24 14:05 UTC).  alice's
/// screen is drawn by the shell the app has, [AgentSurface]; bob's person
/// acts on his constructs with no screen.  The compiled program's dispatcher
/// draws each construct, `draw(Id, W, V)`; the bridge draws it as the default
/// widget of its interactive type (vGLP, Definition "Widget Declaration,
/// Default Widget"), and alice's submissions on it go back as her grants,
/// `input(Id, P, R)` (vGLP, sections/elicitation.tex, the paragraph "The
/// implementation"); what the App tells her comes back on the same channel as
/// the thread of construct 0, each notice drawn by the widget of the reserved
/// type Output ::= Notice.  No term is hand-fed.
///
/// The hosts' events are real, so what waits on them runs under
/// [WidgetTester.runAsync].
library;

import 'dart:io';
import 'dart:ui' as ui;

import 'package:flutter/material.dart';
import 'package:flutter/rendering.dart';
import 'package:flutter/services.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/ui_runtime/agent_surface.dart';
import 'package:glp_multiagent/ui_runtime/look.dart';
import 'package:glp_multiagent/ui_runtime/bridge.dart';
import 'package:glp_multiagent/ui_runtime/construct_family.dart';
import 'package:glp_multiagent/ui_runtime/term.dart';
import 'helpers/air.dart';
import 'helpers/superapp_phone.dart';
import 'programs_dir.dart';

Future<void> _loadFonts() async {
  Future<void> add(FontLoader l, String p) async =>
      l.addFont(Future.value(ByteData.view(File(p).readAsBytesSync().buffer)));
  final f = FontLoader('AppFont');
  await add(f, '/System/Library/Fonts/Supplemental/Arial.ttf');
  await add(f, '/System/Library/Fonts/Supplemental/Arial Bold.ttf');
  await f.load();
  final mi = FontLoader('MaterialIcons');
  await add(mi,
      '/opt/homebrew/share/flutter/bin/cache/artifacts/material_fonts/MaterialIcons-Regular.otf');
  await mi.load();
}

Widget _phoneApp(Widget surface) => Directionality(
      textDirection: TextDirection.ltr,
      child: Container(
        color: const Color(0xFF2B2B33),
        child: Center(
          child: RepaintBoundary(
            child: Container(
              width: 360,
              height: 740,
              padding: const EdgeInsets.all(10),
              decoration: BoxDecoration(
                  color: Colors.black, borderRadius: BorderRadius.circular(40)),
              child: ClipRRect(
                borderRadius: BorderRadius.circular(30),
                child: Container(
                  color: Colors.white,
                  child: MaterialApp(
                    debugShowCheckedModeBanner: false,
                    theme: Looks.readSync('${programsDir()}/self.glp')
                        .of(superappContract)
                        .theme(fontFamily: 'AppFont'),
                    home: surface,
                  ),
                ),
              ),
            ),
          ),
        ),
      ),
    );

Future<void> _shot(WidgetTester tester, String path) async {
  final boundary = tester.renderObject<RenderRepaintBoundary>(
      find.byType(RepaintBoundary).first);
  final bytes = await tester.runAsync(() async {
    final img = await boundary.toImage(pixelRatio: 3.0);
    final data = await img.toByteData(format: ui.ImageByteFormat.png);
    return data!.buffer.asUint8List();
  });
  File(path).writeAsBytesSync(bytes!);
}

void main() {
  testWidgets('the super-app: trust, install, befriend in Nearby, invite', (tester) async {
    await _loadFonts();
    tester.view.physicalSize = const Size(420, 860);
    tester.view.devicePixelRatio = 1.0;
    addTearDown(tester.view.reset);

    final repo = Directory('../programs').existsSync()
        ? Directory('../programs').absolute.path
        : '/Users/udi/Grassroots/GLP/programs';
    final core = '$repo/social/graph/core';

    // The certified mini-app the super-app installs, and the key it is
    // certified under. `.glpw` is a build product (gitignored), written by the
    // REPL's `:artefact` from Currencies' program into the super-app's own
    // directory, where `load_file/2` reads it — the route superapp_plays.glp
    // documents. The key comes from the same command rather than from the
    // container's bytes, so this test assumes nothing about its format.
    final key = await tester.runAsync(() => _writeArtefact(repo, core));
    expect(key, isNotNull);
    expect(File('$core/currency.glpw').existsSync(), isTrue);

    /// [body] in real time, where the hosts' events come, and then the screen
    /// drawn as they left it.
    Future<void> live(Future<void> Function() body) async {
      await tester.runAsync(body);
      expect(tester.takeException(), isNull);
      await tester.pumpAndSettle();
    }

    final air = Air();
    late final SuperAppPhone alice, bob;
    await live(() async {
      alice = await SuperAppPhone.start('alice', air, repo);
      bob = await SuperAppPhone.start('bob', air, repo);
    });
    addTearDown(() {
      alice.host.dispose();
      bob.host.dispose();
    });
    final r = alice.ui;

    // The person interface asks its question as soon as it runs, before the
    // person has done anything: the stream of her requests, one construct,
    // drawn as the default widget of Stream(Request)? --- an input box of a
    // menu of the eleven alternatives of Request ::= trust(CompilerKey) ;
    // install(AppName, Artefact) ; invite(AppName, Friend) ; open_place ;
    // close_place ; ..., the forms each field labelled by the name of its
    // declared type, a Key a peer field and a String a text field, and the
    // two constants, Open place and Close place (GPE:1), a button each, Invite
    // by link (GRV:2) a button, and the opening of a link a form with the
    // link's text (GDS's implementation pragma Contact), and List and List
    // unlisted forms with the email address and the name, and Unlist a
    // button (GDS's interface pragma Listing), and Acquaint, a person picked
    // (Knowledge:2's interface pragma, programs/gsc/Knowledge.txt).  No
    // form connects with a person by a key typed: a person is befriended by
    // picking them in Nearby (GSA #2, 2026-11-08 08:07 UTC, item 2).
    const requestForm = "input_box(menu([form(trust, [field('CompilerKey', peer)]), "
        "form(install, [field('AppName', text), field('Artefact', text)]), "
        "form(invite, [field('AppName', text), field('Friend', peer)]), "
        "button(open_place), "
        "button(close_place), "
        "button(invite_link), "
        "form(open_link, [field('Link', text)]), "
        "form(list, [field('Email', text), field('Name', text)]), "
        "form(list_unlisted, [field('Email', text), field('Name', text)]), "
        "button(unlist), "
        "form(acquaint, [field('Person', peer)])]))";
    // What the super-app tells its person reaches her only as the thread of
    // construct 0, each notice by the widget of the reserved type Output ::=
    // Notice; the questions are numbered from 1 (vGLP 169b008, Definition
    // "Canonical Compilation"; vGLP, 2026-10-13 19:25 UTC, items 2 and 3;
    // GSG, 2026-10-13 20:16 UTC).
    expect(formatTerm(r.bridge.construct(0)!.widget),
        startsWith('thread(form(msg, '));
    List<OpenConstruct> questions() =>
        [for (final c in r.bridge.constructs) if (c.id != 0) c];

    // No one is nearby before the place is open, so the request form is the
    // one question.
    expect(questions().map((c) => formatTerm(c.widget)), [requestForm]);
    final form = questions().single;
    expect(formatTerm(form.view), 'input([])');

    await tester.pumpWidget(_phoneApp(AgentSurface(agentId: 'alice', runtime: r)));
    await tester.pumpAndSettle();

    /// Tap [f], which sends alice's agent an act, and wait until the agent has
    /// taken it.  The tap is in real time too: an act begun in the test's own
    /// time goes on only when the test pumps.
    Future<void> act(Finder f) => live(() async {
          await tester.tap(f);
          await alice.host.idle;
        });

    Finder inForm(Finder f) =>
        find.descendant(of: find.byKey(constructKey(form.id)), matching: f);

    /// Bring [f] on screen: the surface scrolls, the output thread above the
    /// questions growing with every notice.  What is not built is looked for
    /// from the top down.
    Future<void> show(Finder f) async {
      if (f.evaluate().isEmpty) {
        final surface = find.byType(Scrollable).first;
        tester.state<ScrollableState>(surface).position.jumpTo(0);
        await tester.pumpAndSettle();
        await tester.scrollUntilVisible(f, 200, scrollable: surface);
      }
      await tester.ensureVisible(f);
      await tester.pumpAndSettle();
    }

    /// Choose one of the menu's forms, fill its fields, and send it: one
    /// request on the request form, one element of the stream.
    Future<void> request(String alternative, Map<List<int>, (String, String)> fields,
        {String? formShot}) async {
      await show(inForm(find.widgetWithText(ChoiceChip, alternative)));
      await tester.tap(inForm(find.widgetWithText(ChoiceChip, alternative)));
      await tester.pumpAndSettle();
      expect(inForm(find.byType(TextField)), findsNWidgets(fields.length));
      for (final e in fields.entries) {
        final (kind, text) = e.value;
        await tester.enterText(
            find.descendant(
                of: find.byKey(nodeKey(form.id, kind, e.key)),
                matching: find.byType(TextField)),
            text);
      }
      await tester.pumpAndSettle();
      await show(find.byKey(constructKey(form.id)));
      if (formShot != null) await _shot(tester, formShot);
      await show(find.byKey(submitKey(form.id, const [])));
      await act(find.byKey(submitKey(form.id, const [])));
    }

    // The form offers the eleven acts of the person's own super-app, a menu of
    // their forms and buttons, and only those: the alternatives of Request
    // (programs/social/graph/core/home.vglp): trust and install (GAS), invite
    // (GPE), the place (GPE:1), the links (GRV:2), the listings (GDS:2) and
    // acquaint (Knowledge:2).
    for (final label in [
      'trust', 'install', 'invite', 'open_place', 'close_place',
      'invite_link', 'open_link', 'list', 'list_unlisted', 'unlist',
      'acquaint'
    ]) {
      expect(inForm(find.widgetWithText(ChoiceChip, label)), findsOneWidget);
    }
    expect(inForm(find.byType(ChoiceChip)), findsNWidgets(11));
    await _shot(tester, '/private/tmp/superapp-forms.png');

    // --- Trust the compiler that certified the mini-app: its key, a Key and
    // so a peer field. ---------------------------------------------------------
    await request('trust', {
      [1]: ('peer', key!)
    }, formShot: '/private/tmp/superapp-trust-form.png');

    // --- Install it: the name it takes, and the file load_file/2 reads. -----
    await request('install', {
      [1]: ('text', 'currency'),
      [2]: ('text', 'currency.glpw'),
    }, formShot: '/private/tmp/superapp-install-form.png');
    expect(alice.host.apps.keys, ['currency']);

    // --- Open the place, as bob does on his phone; they meet, and home draws
    // bob's card in Nearby with the button befriend (home.vglp,
    // befriend_card/3). ------------------------------------------------------
    await request('open_place', const {});
    await live(() async {
      bob.request(const GAtom('open_place'));
      await alice.until(() => alice.nearbyCard(bob.key) != null);
    });
    final card = alice.nearbyCard(bob.key)!;
    expect(formatTerm(card.widget),
        "form(nearby, [field('Friend', shown), field('Befriend', button(befriend))])");
    expect(alice.notices(), contains('nearby([${bob.key}])'));

    // --- Befriend bob by picking him in Nearby, no key typed; he
    // says yes on his card, and each is told of the other. -------------------
    final befriend = find.descendant(
        of: find.byKey(constructKey(card.id)),
        matching: find.byKey(nodeKey(card.id, 'button', const [2])));
    await show(befriend);
    await act(befriend);
    await live(() async {
      await bob.until(() => bob.card() != null);
      bob.yes();
      await alice.until(
          () => alice.notices().contains('connected(${bob.key})'));
      await bob.until(
          () => bob.notices().contains('connected(${alice.key})'));
    });
    expect(r.store.lists, isEmpty);
    await _shot(tester, '/private/tmp/superapp-connected.png');

    // --- Invite him to the mini-app now that they are friends. -------------
    await request('invite', {
      [1]: ('text', 'currency'),
      [2]: ('peer', bob.key),
    });
    // The notice reads with its functor and its labelled field.
    expect(find.text('FRIENDS'), findsNothing);
    await show(find.descendant(
        of: find.byKey(constructKey(0)), matching: find.text('connected')));
    expect(
        find.descendant(
            of: find.byKey(constructKey(0)), matching: find.text('Constant')),
        findsWidgets);
    await _shot(tester, '/private/tmp/superapp-invited.png');

    // The question stands: a stream question takes one element per
    // submission and stays open while its stream does (vGLP, Remark
    // "Persistence"), so the same construct takes every request.  Beside it
    // is the card of bob and the mini-app alice installed, with the button
    // invite (home.vglp, invite_card/4).
    expect(questions().map((c) => formatTerm(c.widget)), [
      requestForm,
      "form(invitation, [field('Friend', shown), field('MiniApp', shown), "
          "field('Invite', button(invite))])"
    ]);
    expect(questions().first.id, form.id);
    await show(find.byKey(constructKey(form.id)));
    expect(find.byKey(constructKey(form.id)), findsOneWidget);
    expect(alice.errors, isEmpty);
    expect(bob.errors, isEmpty);
  }, timeout: const Timeout(Duration(minutes: 3)));
}

/// Write the currency's certified artefact into the super-app's directory and
/// return the compiler's key it is certified under — what the person trusts.
///
/// This is the REPL's `:artefact <program> <to>`, the one route that produces
/// a `.glpw`, run here so the test carries its own fixture.
Future<String?> _writeArtefact(String repo, String core) async {
  final runtime = Directory('$repo/../glp_runtime').absolute.path;
  final out = await Process.run(
    'bash',
    [
      '-c',
      "printf ':artefact $repo/currencies/coins/currency $core\n:quit\n' | bin/glpc"
    ],
    workingDirectory: runtime,
  );
  final m = RegExp(r'certified under ([0-9a-f]{64})')
      .firstMatch('${out.stdout}${out.stderr}');
  return m?.group(1);
}
