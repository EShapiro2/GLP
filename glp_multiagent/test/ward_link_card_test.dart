// A vouched browser by link (docs/superpowers/specs/
// 2026-12-11-vouched-browser-design.md, "Meeting and befriending", "A
// vouched browser by link"; Test plan, case 10).  Since Task 10e
// (2026-12-18): a vouched browser that opens an invitation link hands it to
// its guardian, and the guardian is asked on a card of her own, "Your
// browser W asks to meet I by his invitation.  Meet him?"
// (programs/social/graph/core/home.vglp, WardLinkRequest and
// respond_ward_link/6); her yes is her act ward_meet(W, L), which Section
// SG's play_ward_link/5 follows to the operating system.
//
// The test: the card's widget as home.glp, the program's own compilation,
// draws it, shows its words on one line, and its button yes grants yes at
// the card's question.
import 'dart:io';

import 'package:flutter/material.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/ui_runtime/bridge.dart';
import 'package:glp_multiagent/ui_runtime/construct_family.dart';
import 'package:glp_multiagent/ui_runtime/term.dart';

import 'fixture_term.dart';
import 'programs_dir.dart';

/// The widget of the card of a ward's link, as
/// programs/social/graph/core/home.glp draws it: the second argument of its
/// run_wardLinkRequest_w/7 call.
String _wardLinkWidget() {
  final src = File('${programsDir()}/social/graph/core/home.glp').readAsStringSync();
  const head = 'run_wardLinkRequest_w(Id?, ';
  final i = src.indexOf(head);
  expect(i, isNot(-1), reason: 'home.glp draws the card of a ward\'s link');
  final j = src.indexOf(', Vs?, Done?', i);
  expect(j, isNot(-1));
  return src.substring(i + head.length, j);
}

void main() {
  testWidgets('a ward\'s link card reads "Your browser W asks to meet I" and its button yes grants yes',
      (tester) async {
    final widget = _wardLinkWidget();
    final grants = <String>[];
    final bridge = Bridge(onGrant: (g) => grants.add(formatTerm(g)));
    expect(
        bridge.read(fixtureTerm('draw(1, $widget, wardLinkRequest_w(approval(ward_link(wendy, bob), '
            '[text("Your browser "), person(wendy), text(" asks to meet "), person(bob), '
            'text(" by his invitation.  Meet him?")], input([3]))))')),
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
    expect(find.text('Your browser Wendy asks to meet Bob by his invitation.  Meet him?'), findsOneWidget);
    // The button shows its constant, yes, the card's type giving it no label
    // (named_widgets.dart, _answers).
    final yes = find.widgetWithText(ElevatedButton, 'yes');
    expect(yes, findsOneWidget);
    await tester.tap(yes);
    await tester.pumpAndSettle();
    expect(grants, ['input(1, [3], yes)']);
  });
}
