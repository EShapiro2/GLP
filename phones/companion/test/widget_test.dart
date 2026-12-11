// Smoke widget test: the companion app boots and shows its navigation.

import 'package:companion/main.dart';
import 'package:flutter/material.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:shared_preferences/shared_preferences.dart';

void main() {
  testWidgets('app boots and shows the four tabs', (tester) async {
    // Settings reads shared_preferences at boot; give it an empty mock store so
    // no platform channel is called in the test.
    SharedPreferences.setMockInitialValues(<String, Object>{});

    await tester.pumpWidget(const CompanionApp());
    await tester.pump();

    expect(find.byType(NavigationBar), findsOneWidget);
    expect(find.text('Browser'), findsOneWidget);
    expect(find.text('Attacks'), findsOneWidget);
    expect(find.text('Log'), findsOneWidget);
    expect(find.text('Settings'), findsOneWidget);
  });
}
