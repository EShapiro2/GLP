// Tic-tac-toe's declared widgets (programs/social/graph/tttapp/game.vglp;
// lib/ui_runtime/ttt_widgets.dart): ttt_board, the person's move, each empty
// cell tapped granting that cell at the question; ttt_again, Play again and
// Not now; and ttt_games, each opponent's latest board in words.  Since
// 2026-12-24 (dan/browser-integration).
import 'package:flutter/material.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/ui_runtime/bridge.dart';
import 'package:glp_multiagent/ui_runtime/construct_family.dart';
import 'package:glp_multiagent/ui_runtime/term.dart';
import 'package:glp_multiagent/ui_runtime/ttt_widgets.dart';

import 'fixture_term.dart';

void main() {
  Future<(Bridge, List<String>)> pump(WidgetTester tester, String draw, int id) async {
    final grants = <String>[];
    final bridge = Bridge(onGrant: (g) => grants.add(formatTerm(g)));
    expect(bridge.read(fixtureTerm(draw)), isTrue);
    final c = bridge.construct(id)!;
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
    return (bridge, grants);
  }

  testWidgets('the board: a taken cell does nothing, an empty one is the move', (tester) async {
    final (_, grants) = await pump(
        tester,
        'draw(2, named(ttt_board, form(turn, [])), '
        'tttTurn_w(turn(bob, o, b(x, e, e, e, e, e, e, e, e), input([4]))))',
        2);
    expect(find.text('Your move against Bob. You play O.'), findsOneWidget);
    await tester.tap(find.byKey(tttCellKey(2, 1)));
    await tester.tap(find.byKey(tttCellKey(2, 5)));
    await tester.pumpAndSettle();
    expect(grants, ['input(2, [4], c5)']);
  });

  testWidgets('play again or not', (tester) async {
    final (_, grants) = await pump(
        tester,
        'draw(3, named(ttt_again, form(again, [])), '
        'tttAgain_w(again(bob, lost, input([3]))))',
        3);
    expect(find.text('Bob won this one.'), findsOneWidget);
    await tester.tap(find.byKey(tttAgainButtonKey(3, 'yes')));
    await tester.pumpAndSettle();
    expect(grants, ['input(3, [3], yes)']);
  });
}
