// Home's request question drawn by its declared widget home_actions
// (programs/social/graph/core/home.vglp, `Stream(Request)? =::=
// home_actions.`; lib/ui_runtime/home_actions.dart): the acts a person takes
// most, each in words, one tap or one field, each granting the request it
// names at the question's position, and the default widget of the request
// type under More.  Since 2026-12-24 (dan/browser-integration).
import 'dart:io';

import 'package:flutter/material.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/ui_runtime/bridge.dart';
import 'package:glp_multiagent/ui_runtime/construct_family.dart';
import 'package:glp_multiagent/ui_runtime/home_actions.dart';
import 'package:glp_multiagent/ui_runtime/term.dart';

import 'fixture_term.dart';
import 'programs_dir.dart';

/// The widget of home's request question, as home.glp draws it: the second
/// argument of its run_stream_request_r/7 call.
String _requestWidget() {
  final src = File('${programsDir()}/social/graph/core/home.glp').readAsStringSync();
  const head = 'run_stream_request_r(Id?, ';
  final i = src.indexOf(head);
  expect(i, isNot(-1));
  final j = src.indexOf(', [input([])], Done?', i);
  expect(j, isNot(-1));
  return src.substring(i + head.length, j);
}

void main() {
  late Bridge bridge;
  late List<String> grants;

  Future<void> pump(WidgetTester tester, {VoidCallback? scanBrowser}) async {
    final widget = _requestWidget();
    expect(widget, startsWith('named(home_actions, input_box(menu(['));
    grants = <String>[];
    bridge = Bridge(onGrant: (g) => grants.add(formatTerm(g)));
    expect(bridge.read(fixtureTerm('draw(1, $widget, stream_request_r(input([])))')), isTrue);
    final c = bridge.construct(1)!;
    await tester.pumpWidget(MaterialApp(
      home: Scaffold(
        body: HomeActionsScope(
          scanBrowser: scanBrowser,
          child: SingleChildScrollView(
            child: ConstructView(
              construct: c,
              family: ConstructFamily.standard,
              grant: (p, r) => bridge.grant(c.id, p, r),
            ),
          ),
        ),
      ),
    ));
    await tester.pumpAndSettle();
  }

  testWidgets('one tap adds tic-tac-toe, and one invites by link', (tester) async {
    await pump(tester);
    await tester.tap(find.byKey(homeActionKey(1, 'add_game')));
    await tester.pumpAndSettle();
    await tester.tap(find.byKey(homeActionKey(1, 'invite_link')));
    await tester.pumpAndSettle();
    expect(grants, ['input(1, [], add_game(tic_tac_toe))', 'input(1, [], invite_link)']);
  });

  testWidgets('an invitation link pasted and opened', (tester) async {
    await pump(tester);
    await tester.tap(find.byKey(homeActionKey(1, 'open_link')));
    await tester.pumpAndSettle();
    await tester.enterText(find.byKey(const ValueKey('1:home_action:open_link:field')),
        'https://example.org/l/abc');
    await tester.pumpAndSettle();
    await tester.tap(find.byKey(const ValueKey('1:home_action:open_link:send')));
    await tester.pumpAndSettle();
    expect(grants, ["input(1, [], open_link('https://example.org/l/abc'))"]);
  });

  testWidgets('a browser made a ward by the code it shows, and nothing for a code that is no key',
      (tester) async {
    await pump(tester);
    await tester.tap(find.byKey(homeActionKey(1, 'ward')));
    await tester.pumpAndSettle();
    final field = find.byKey(const ValueKey('1:home_action:ward:field'));
    final send = find.byKey(const ValueKey('1:home_action:ward:send'));
    await tester.enterText(field, 'not a key!');
    await tester.pumpAndSettle();
    expect(tester.widget<FilledButton>(send).onPressed, isNull);
    await tester.enterText(field, 'ab12cd');
    await tester.pumpAndSettle();
    await tester.tap(send);
    await tester.pumpAndSettle();
    expect(grants, ['input(1, [], make_this_browser_my_ward(ab12cd))']);
  });

  testWidgets('every other act under More, as the default widget draws it', (tester) async {
    await pump(tester);
    expect(find.widgetWithText(ChoiceChip, 'trust'), findsNothing);
    await tester.tap(find.byKey(const ValueKey('1:home_action:more')));
    await tester.pumpAndSettle();
    for (final label in ['trust', 'install', 'install_any', 'invite', 'acquaint']) {
      expect(find.widgetWithText(ChoiceChip, label), findsOneWidget);
    }
  });

  testWidgets('in the app, the browser tile reads Scan a browser\'s code and opens the scanner, granting nothing itself',
      (tester) async {
    var scans = 0;
    await pump(tester, scanBrowser: () => scans++);
    expect(find.text('Scan a browser\'s code'), findsOneWidget);
    await tester.tap(find.byKey(homeActionKey(1, 'ward')));
    await tester.pumpAndSettle();
    expect(scans, 1);
    expect(grants, isEmpty);
  });
}
