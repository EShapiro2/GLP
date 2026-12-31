/// The app in the background (lib/app_background.dart; IGLP 585c476,
/// Implementation Notes, "Persistence", When): the agent saved when the app
/// goes there, resumed when it comes to the screen, and started with word of
/// whether the app is there.
///
/// A change is the platform's, as the framework is told of it
/// (`handleAppLifecycleStateChanged`).  An app that iOS starts in the
/// background is told nothing, or that it is inactive.  The first is
/// `resetInternalState`.  From Dan Bachar's test of GLP pull request 277.
library;

import 'package:flutter/services.dart';
import 'package:flutter/widgets.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/app_background.dart';

void main() {
  late List<String> did;
  late List<Object> faults;

  AppBackground watch(
      {Future<bool> Function()? save, Future<bool?> Function()? inBackground}) {
    final watching = AppBackground(
      inBackground: inBackground ?? () async => null,
      save: save ??
          () async {
            did.add('save');
            return true;
          },
      resume: () async => did.add('resume'),
      onFault: (e, _) => faults.add(e),
    );
    addTearDown(watching.dispose);
    return watching;
  }

  Future<void> start({required bool inBackground}) async =>
      did.add(inBackground ? 'start in the background' : 'start');

  void platform(WidgetTester tester, AppLifecycleState state) =>
      tester.binding.handleAppLifecycleStateChanged(state);

  const toBackground = [
    AppLifecycleState.inactive,
    AppLifecycleState.hidden,
    AppLifecycleState.paused,
  ];
  const toScreen = [
    AppLifecycleState.hidden,
    AppLifecycleState.inactive,
    AppLifecycleState.resumed,
  ];

  setUp(() {
    did = [];
    faults = [];
  });

  testWidgets('an app that iOS started in the background, told that it is '
      'inactive, starts its agent there, and resumes it at the screen',
      (tester) async {
    tester.binding.resetInternalState();
    final watching = watch(inBackground: () async => true);
    platform(tester, AppLifecycleState.inactive);
    await watching.starting(start);
    expect(did, ['start in the background']);
    platform(tester, AppLifecycleState.resumed);
    expect(did, ['start in the background', 'resume']);
  });

  testWidgets('an app that comes to the screen while the platform is asked '
      'is on the screen', (tester) async {
    tester.binding.resetInternalState();
    final watching = watch(inBackground: () async {
      platform(tester, AppLifecycleState.resumed);
      return true;
    });
    platform(tester, AppLifecycleState.inactive);
    await watching.starting(start);
    expect(did, ['resume', 'start']);
  });

  testWidgets('an app the platform says is not in the background, or says '
      'nothing of, is on the screen', (tester) async {
    tester.binding.resetInternalState();
    await watch(inBackground: () async => false).starting(start);
    await watch().starting(start);
    platform(tester, AppLifecycleState.inactive);
    await watch().starting(start);
    expect(did, ['start', 'start', 'start']);
  });

  testWidgets('an app of a platform that says nothing, told that it is paused, '
      'is in the background', (tester) async {
    platform(tester, AppLifecycleState.resumed);
    for (final state in toBackground) {
      platform(tester, state);
    }
    await watch().starting(start);
    expect(did, ['start in the background']);
    for (final state in toScreen) {
      platform(tester, state);
    }
  });

  testWidgets('an app that goes to the background saves, and resumes when it '
      'comes back', (tester) async {
    platform(tester, AppLifecycleState.resumed);
    watch();
    for (final state in toBackground) {
      platform(tester, state);
    }
    expect(did, ['save']);
    for (final state in toScreen) {
      platform(tester, state);
    }
    expect(did, ['save', 'resume']);
  });

  testWidgets('an error of a save, or of the question, is reported',
      (tester) async {
    platform(tester, AppLifecycleState.resumed);
    final watching = watch(
        save: () => Future.error(StateError('no store')),
        inBackground: () => Future.error(StateError('no answer')));
    for (final state in toBackground) {
      platform(tester, state);
    }
    await tester.pump();
    expect(faults, hasLength(1));
    for (final state in toScreen) {
      platform(tester, state);
    }
    await watching.starting(start);
    expect(faults, hasLength(2));
    expect(did, ['resume', 'start']);
  });

  testWidgets('the platform\'s answer is its channel\'s, and none where it has '
      'no channel', (tester) async {
    const channel = MethodChannel('grassroots/app_state_test');
    final messenger = tester.binding.defaultBinaryMessenger;
    // What the engine answers for a channel with no handler.
    messenger.setMockMessageHandler(channel.name, (_) async => null);
    expect(await platformInBackground(channel: channel), isNull);
    messenger.setMockMethodCallHandler(
        channel, (call) async => call.method == 'inBackground');
    addTearDown(() => messenger.setMockMethodCallHandler(channel, null));
    expect(await platformInBackground(channel: channel), isTrue);
  });
}
