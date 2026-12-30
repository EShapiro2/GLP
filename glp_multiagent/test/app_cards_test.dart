// The cards of the apps (lib/app_cards.dart), programs/gce/ui/apps.json.
import 'dart:io';

import 'package:flutter/material.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/app_cards.dart';
import 'package:glp_multiagent/ui_runtime/described.dart';

import 'programs_dir.dart';

void main() {
  test('every app that apps.json names has its card, Friendship and Groups among them', () {
    final cards = AppCards.readSync('${programsDir()}/self.glp', onFault: (e, _) => fail('$e'));
    expect(cards.cards.keys, containsAll(['friendship', 'groups']));
    expect(cards.cards['friendship']!.screens.keys, containsAll(['Home', 'Person']));
    expect(cards.cards['groups']!.screens.keys, containsAll(['Chats', 'Group']));
  });

  test('a card that cannot be read is told, and the others are read', () {
    final dir = Directory.systemTemp.createTempSync('cards_');
    addTearDown(() => dir.deleteSync(recursive: true));
    Directory('${dir.path}/gce/ui').createSync(recursive: true);
    File('${dir.path}/gce/ui/apps.json')
        .writeAsStringSync('{"friendship": "Friendship.ui.json", "groups": "Groups.ui.json", "chess": "none.json"}');
    File('${programsDir()}/gce/ui/Friendship.ui.json').copySync('${dir.path}/gce/ui/Friendship.ui.json');
    File('${dir.path}/gce/ui/Groups.ui.json').writeAsStringSync('{');
    final faults = <Object>[];
    final cards = AppCards.readSync('${dir.path}/self.glp', onFault: (e, _) => faults.add(e));
    expect(cards.cards.keys, ['friendship']);
    expect(faults, hasLength(2));
  });

  testWidgets('an app with no card is drawn as its platform draws it', (tester) async {
    final cards = AppCards.readSync('${programsDir()}/self.glp');
    const surface = Text('surface');
    expect(cards.screen('coins', 'Coins', surface, () {}), same(surface));
    await tester.pumpWidget(MaterialApp(home: cards.screen('friendship', 'Friendship', surface, () {})));
    expect(find.byType(DescribedUi), findsOneWidget);
    expect(find.text('surface'), findsOneWidget);
  });
}
