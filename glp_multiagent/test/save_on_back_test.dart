/// Android's Back on the app's screen saves the agent's state before the app
/// ends (lib/save_on_back.dart; IGLP, Implementation Notes, "Persistence";
/// GLP issue 221).
///
/// A Back is the platform's, as the framework is told of it
/// (`handlePopRoute`), and the app's end is the call `SystemNavigator.pop` on
/// the platform's channel, which the test records with the saves.
library;

import 'dart:async';

import 'package:flutter/material.dart';
import 'package:flutter/services.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/save_on_back.dart';

void main() {
  late List<String> did;

  setUp(() {
    did = [];
    TestWidgetsFlutterBinding.ensureInitialized();
    TestDefaultBinaryMessengerBinding.instance.defaultBinaryMessenger
        .setMockMethodCallHandler(SystemChannels.platform, (call) async {
      if (call.method == 'SystemNavigator.pop') did.add('end');
      return null;
    });
  });

  tearDown(() => TestDefaultBinaryMessengerBinding
      .instance.defaultBinaryMessenger
      .setMockMethodCallHandler(SystemChannels.platform, null));

  Future<void> show(WidgetTester tester, Future<bool> Function()? save) =>
      tester.pumpWidget(MaterialApp(
          home: SaveOnBack(save: save, child: const Scaffold())));

  Future<void> back(WidgetTester tester) async {
    await tester.binding.handlePopRoute();
    await tester.pump();
  }

  testWidgets('the app ends once the save has ended, and a second Back during '
      'it does nothing', (tester) async {
    final saved = Completer<bool>();
    await show(tester, () {
      did.add('save');
      return saved.future;
    });
    await back(tester);
    await back(tester);
    expect(did, ['save']);
    saved.complete(true);
    await tester.pump();
    expect(did, ['save', 'end']);
  });

  testWidgets('a save that fails ends the app too', (tester) async {
    await show(tester, () async {
      did.add('save');
      return false;
    });
    await back(tester);
    expect(did, ['save', 'end']);
  });

  testWidgets('with no agent, Back ends the app at once', (tester) async {
    await show(tester, null);
    await back(tester);
    expect(did, ['end']);
  });

  testWidgets('Back on a dialog closes the dialog, and saves nothing',
      (tester) async {
    await show(tester, () async {
      did.add('save');
      return true;
    });
    unawaited(showDialog<void>(
        context: tester.element(find.byType(Scaffold)),
        builder: (_) => const AlertDialog(content: Text('a question'))));
    await tester.pumpAndSettle();
    await back(tester);
    await tester.pumpAndSettle();
    expect(find.text('a question'), findsNothing);
    expect(did, isEmpty);
  });
}
