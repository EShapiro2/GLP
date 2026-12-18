// The guardian's act Retire ward, GnW Retire (programs/gsc/Guardians.txt:
// "Those who decide for Wendy may retire Wendy", its interface pragma
// "Retire: Decider [Retire]"; docs/superpowers/specs/
// 2026-12-11-vouched-browser-design.md, "Messages": "unward(W): GnW Retire
// committed", and Test plan, Devices, 5: "Retire the ward: Bob drops the
// browser at once").  Since Task 10d (2026-12-18): home draws, for each of
// the person's wards, a card with the words "Retire your browser W" and the
// button retire_ward, "Retire ward" in the plain look, beside "Make this
// browser my ward" (programs/social/graph/core/home.vglp, WardRetirement and
// ward_retire_card/4); picking it is her act unward(W), which Section SG's
// play_retire/7 follows to the operating system.
//
// The test: the card's widget as home.glp, the program's own compilation,
// draws it, shows its words on one line and the button Retire ward, and the
// button grants retire_ward at the card's question.
import 'dart:io';

import 'package:flutter/material.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/ui_runtime/bridge.dart';
import 'package:glp_multiagent/ui_runtime/construct_family.dart';
import 'package:glp_multiagent/ui_runtime/plain_look.dart';
import 'package:glp_multiagent/ui_runtime/term.dart';

import 'fixture_term.dart';
import 'programs_dir.dart';

/// The widget of the card of a ward, as programs/social/graph/core/home.glp
/// draws it: the second argument of its run_wardRetirement_w/7 call.
String _wardRetirementWidget() {
  final src = File('${programsDir()}/social/graph/core/home.glp').readAsStringSync();
  const head = 'run_wardRetirement_w(Id?, ';
  final i = src.indexOf(head);
  expect(i, isNot(-1), reason: 'home.glp draws the card of a ward with Retire ward');
  final j = src.indexOf(', Vs?, Done?', i);
  expect(j, isNot(-1));
  return src.substring(i + head.length, j);
}

void main() {
  tearDown(() => plainLook.value = false);

  testWidgets('a ward\'s card reads "Retire your browser" and its button Retire ward grants retire_ward',
      (tester) async {
    plainLook.value = true;
    final widget = _wardRetirementWidget();
    final grants = <String>[];
    final bridge = Bridge(onGrant: (g) => grants.add(formatTerm(g)));
    expect(
        bridge.read(fixtureTerm('draw(1, $widget, wardRetirement_w(ward_retirement(wendy, '
            '[text("Retire your browser "), person(wendy)], input([3]))))')),
        isTrue);
    final c = bridge.construct(1)!;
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
    expect(find.text('Retire your browser Wendy'), findsOneWidget);
    // The button reads Retire ward, as the field's label does.
    final button = find.widgetWithText(ElevatedButton, 'Retire ward');
    expect(button, findsOneWidget);
    await tester.tap(button);
    await tester.pumpAndSettle();
    expect(grants, ['input(1, [3], retire_ward)']);
  });
}
