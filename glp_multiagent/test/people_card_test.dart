// Home's cards about people (programs/social/graph/core/home.vglp,
// `NearbyPerson =::= people_card.` and the four like it;
// lib/ui_runtime/people_card.dart): one sentence and one labelled button
// each, as home.glp draws them, the button granting the card's act.  Since
// 2026-12-24 (dan/browser-integration).
import 'dart:io';

import 'package:flutter/material.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/ui_runtime/bridge.dart';
import 'package:glp_multiagent/ui_runtime/construct_family.dart';
import 'package:glp_multiagent/ui_runtime/people_card.dart';
import 'package:glp_multiagent/ui_runtime/term.dart';

import 'fixture_term.dart';
import 'programs_dir.dart';

/// The widget home.glp draws for the question [q]: the second argument of
/// its run_<q>_w/7 call.
String _widget(String q) {
  final src = File('${programsDir()}/social/graph/core/home.glp').readAsStringSync();
  final head = 'run_${q}_w(Id?, ';
  final i = src.indexOf(head);
  expect(i, isNot(-1));
  final j = src.indexOf(', Vs?, Done?', i);
  expect(j, isNot(-1));
  return src.substring(i + head.length, j);
}

Future<List<String>> _show(WidgetTester tester, String q, String value) async {
  final widget = _widget(q);
  expect(widget, startsWith('named(people_card, '));
  final grants = <String>[];
  final bridge = Bridge(onGrant: (g) => grants.add(formatTerm(g)));
  expect(bridge.read(fixtureTerm('draw(5, $widget, ${q}_w($value))')), isTrue);
  final c = bridge.construct(5)!;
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
  return grants;
}

void main() {
  testWidgets('a person nearby: one sentence, and Befriend grants befriend', (tester) async {
    final grants = await _show(tester, 'nearbyPerson', 'nearby(bob, input([2]))');
    expect(find.text('Bob is nearby'), findsOneWidget);
    expect(find.text('List(Word)'), findsNothing);
    await tester.tap(find.byKey(peopleCardButtonKey(5, 'befriend')));
    await tester.pumpAndSettle();
    expect(grants, ['input(5, [2], befriend)']);
  });

  testWidgets('introducing her browser: home\'s words, and Introduce grants introduce',
      (tester) async {
    final grants = await _show(tester, 'wardIntroduction',
        'ward_introduction(wendy, bob, [text("Introduce your browser "), person(wendy), '
        'text(" to "), person(bob)], input([4]))');
    expect(find.text('Introduce your browser Wendy to Bob'), findsOneWidget);
    await tester.tap(find.byKey(peopleCardButtonKey(5, 'introduce')));
    await tester.pumpAndSettle();
    expect(grants, ['input(5, [4], introduce)']);
  });

  testWidgets('a friend request: home\'s words, Accept and Decline', (tester) async {
    final grants = await _show(tester, 'friendRequest',
        'from(bob, [person(bob), text(" asks to be your friend")], input([1]))');
    expect(find.text('Bob asks to be your friend'), findsOneWidget);
    expect(find.text('Accept'), findsOneWidget);
    expect(find.text('Decline'), findsOneWidget);
    await tester.tap(find.byKey(peopleCardButtonKey(5, 'no')));
    await tester.pumpAndSettle();
    expect(grants, ['input(5, [1], no)']);
  });

  testWidgets('an invitation: names the game', (tester) async {
    await _show(tester, 'invitation', 'invitation(bob, ttt, [person(bob)], input([6]))');
    expect(find.text('Invite Bob to Tic-tac-toe'), findsOneWidget);
    expect(find.text('Invite'), findsOneWidget);
  });
}
