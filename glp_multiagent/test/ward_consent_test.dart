// The guardian's consent form (programs/social/graph/core/home.vglp,
// `WardRequest =::= ward_consent.`; lib/ui_runtime/ward_consent.dart): one
// game of a mini-app between her browser and a friend, ward_play(W, B, App),
// drawn as a form naming what it covers, as home.glp draws it, and its Allow
// granting yes at the card's question.  Since 2026-12-24
// (dan/browser-integration).
import 'dart:io';

import 'package:flutter/material.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/ui_runtime/bridge.dart';
import 'package:glp_multiagent/ui_runtime/construct_family.dart';
import 'package:glp_multiagent/ui_runtime/term.dart';
import 'package:glp_multiagent/ui_runtime/ward_consent.dart';

import 'fixture_term.dart';
import 'programs_dir.dart';

/// The widget of the guardian's card, as home.glp draws it: the second
/// argument of its run_wardRequest_w/7 call.
String _wardRequestWidget() {
  final src = File('${programsDir()}/social/graph/core/home.glp').readAsStringSync();
  const head = 'run_wardRequest_w(Id?, ';
  final i = src.indexOf(head);
  expect(i, isNot(-1));
  final j = src.indexOf(', Vs?, Done?', i);
  expect(j, isNot(-1));
  return src.substring(i + head.length, j);
}

void main() {
  testWidgets('one game with her browser: the form says what it covers, and Allow grants yes',
      (tester) async {
    final widget = _wardRequestWidget();
    expect(widget, startsWith('named(ward_consent, '));
    final grants = <String>[];
    final bridge = Bridge(onGrant: (g) => grants.add(formatTerm(g)));
    expect(
        bridge.read(fixtureTerm('draw(4, $widget, wardRequest_w(approval(ward_play(wendy, bob, ttt), '
            '[person(bob), text(" asks to play "), text("Tic-tac-toe"), text(" with your browser "), person(wendy)], '
            'input([3]))))')),
        isTrue);
    final c = bridge.construct(4)!;
    await tester.pumpWidget(MaterialApp(
      home: Scaffold(
        body: SingleChildScrollView(
          child: ConstructView(
            construct: c,
            family: ConstructFamily.standard,
            grant: (p, r) => bridge.grant(c.id, p, r),
          ),
        ),
      ),
    ));
    await tester.pumpAndSettle();
    expect(find.text('Bob asks to play Tic-tac-toe with your browser Wendy.'), findsOneWidget);
    expect(find.text('One game of Tic-tac-toe, with Bob only.'), findsOneWidget);
    expect(find.text('The next game, or any other app, is asked again.'), findsOneWidget);
    await tester.tap(find.byKey(wardConsentButtonKey(4, 'yes')));
    await tester.pumpAndSettle();
    expect(grants, ['input(4, [3], yes)']);
  });
}
