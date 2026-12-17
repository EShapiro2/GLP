// A card's words on the screen (the browser design,
// docs/superpowers/specs/2026-12-11-vouched-browser-design.md, "Screens" and
// "Marks"): home writes the words naming a person with her mark into the
// card, each `text(S)` or `person(K)` (programs/social/graph/core/home.vglp,
// named/5), and the card draws them as one line, a person by name, as
// approval_sentence draws the approval question's words
// (lib/ui_runtime/named_widgets.dart).
//
// The test: a `from` card, a friend who asks to connect, carrying the words
// of a browser vouched for, shows the mark's text on one line.
import 'package:flutter/material.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/ui_runtime/bridge.dart';
import 'package:glp_multiagent/ui_runtime/construct_family.dart';
import 'package:glp_multiagent/ui_runtime/term.dart';

/// The from card, as programs/social/graph/core/home.glp draws it.
const _fromCard = "form(from, [field('Friend', shown), field('List(Word)', "
    "thread(menu([form(text, [field('String', shown)]), form(person, [field('Key', shown)])]))), "
    "field('Decision', buttons([yes, no]))])";

void main() {
  testWidgets('a from card carrying words shows the mark\'s text on one line', (tester) async {
    final grants = <String>[];
    final bridge = Bridge(onGrant: (g) => grants.add(formatTerm(g)));
    final draw = tryParseTerm('draw(1, $_fromCard, friendRequest_w(from(wendy, '
        '[person(wendy), text(", browser, vouched for by "), person(alice), text(", unverified")], input([3]))))');
    expect(bridge.read(draw!), isTrue);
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
    expect(find.text('Wendy, browser, vouched for by Alice, unverified'), findsOneWidget);
  });
}
