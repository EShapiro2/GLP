// A value the screen shows is selectable, and a link has a button that copies
// it and, on a phone, one that opens the share sheet
// (lib/ui_runtime/shown_value.dart; GLP issue 80).
import 'package:flutter/material.dart';
import 'package:flutter/services.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/ui_runtime/bridge.dart';
import 'package:glp_multiagent/ui_runtime/construct_family.dart';
import 'package:glp_multiagent/ui_runtime/shown_value.dart';

import 'fixture_term.dart';

/// An invitation link's address, of the length the issue names.
final _link = 'https://peoplesweb.org/i#${'a1b2c3d4' * 80}';

/// The notice an app draws for the person's invite_link: the link the last of
/// its fields.
String _notice(String value) =>
    "draw(1, form(msg, [field('From', shown), field('Link', shown)]), "
    "msg(agent, '$value'))";

Future<void> _draw(WidgetTester tester, String value) async {
  final bridge = Bridge(onGrant: (_) {});
  expect(bridge.read(fixtureTerm(_notice(value))), isTrue);
  await tester.pumpWidget(MaterialApp(
    home: Scaffold(
      body: SingleChildScrollView(
        child: ConstructView(
          key: UniqueKey(),
          construct: bridge.construct(1)!,
          family: ConstructFamily.standard,
          grant: (p, r) => bridge.grant(1, p, r),
        ),
      ),
    ),
  ));
}

void main() {
  final copy = find.byKey(const ValueKey('link:copy'));
  final share = find.byKey(const ValueKey('link:share'));
  const shareChannel = MethodChannel('dev.fluttercommunity.plus/share');

  test('a link is an http or https address and nothing else', () {
    expect(isLink(_link), isTrue);
    expect(isLink('http://example.org'), isTrue);
    for (final t in [
      'alice', '', 'https', 'https://', 'see https://example.org',
      'ftp://example.org', 'javascript:alert(1)', '12:30',
    ]) {
      expect(isLink(t), isFalse, reason: t);
    }
  });

  testWidgets('a value is selectable, and one that is no link has no button',
      (tester) async {
    await _draw(tester, 'hello');
    expect(find.widgetWithText(SelectableText, 'hello'), findsOneWidget);
    expect(copy, findsNothing);
    expect(share, findsNothing);
  });

  testWidgets('a link is selectable, and Copy puts it whole on the clipboard',
      (tester) async {
    String? copied;
    tester.binding.defaultBinaryMessenger.setMockMethodCallHandler(
        SystemChannels.platform, (call) async {
      if (call.method == 'Clipboard.setData') {
        copied = (call.arguments as Map)['text'] as String;
      }
      return null;
    });
    await _draw(tester, _link);
    expect(find.widgetWithText(SelectableText, _link), findsOneWidget);
    await tester.tap(copy);
    await tester.pumpAndSettle();
    expect(copied, _link);
  }, variant: TargetPlatformVariant.all());

  testWidgets('on a phone Share opens the share sheet with the link',
      (tester) async {
    final shared = <Object?>[];
    tester.binding.defaultBinaryMessenger.setMockMethodCallHandler(
        shareChannel, (call) async {
      shared.add((call.arguments as Map)['text']);
      return 'done';
    });
    await _draw(tester, _link);
    await tester.tap(share);
    await tester.pumpAndSettle();
    expect(shared, [_link]);
  },
      variant: const TargetPlatformVariant(
          {TargetPlatform.android, TargetPlatform.iOS}));

  testWidgets('on a computer a link has no Share button', (tester) async {
    await _draw(tester, _link);
    expect(copy, findsOneWidget);
    expect(share, findsNothing);
  }, variant: TargetPlatformVariant.desktop());
}
