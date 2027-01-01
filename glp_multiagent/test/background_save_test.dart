/// The app's saves at the changes of its place on the screen
/// (lib/background_save.dart; IGLP, Implementation Notes, "Persistence",
/// When).
///
/// A change is the platform's, as the framework is told of it
/// (`handleAppLifecycleStateChanged`).  An app that iOS starts in the
/// background is told nothing, and its state is none: `resetInternalState`.
library;

import 'package:flutter/services.dart';
import 'package:flutter/widgets.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/background_save.dart';

void main() {
  late List<String> did;
  late List<Object> faults;

  BackgroundSave watch(
      {Future<bool> Function()? save, Future<bool?> Function()? inBackground}) {
    final watching = BackgroundSave(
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

  void platform(WidgetTester tester, AppLifecycleState state) =>
      tester.binding.handleAppLifecycleStateChanged(state);

  setUp(() {
    did = [];
    faults = [];
  });

  testWidgets('an app that the platform started in the background saves once '
      'its agent has started, and resumes when it comes to the screen',
      (tester) async {
    tester.binding.resetInternalState();
    final watching = watch();
    expect(did, isEmpty, reason: 'the agent has not started');
    await watching.started();
    expect(did, ['save']);
    platform(tester, AppLifecycleState.resumed);
    expect(did, ['save', 'resume']);
  });

  testWidgets('an app that iOS started in the background, told that it is '
      'inactive as its view is made, saves once its agent has started',
      (tester) async {
    tester.binding.resetInternalState();
    final watching = watch(inBackground: () async => true);
    platform(tester, AppLifecycleState.inactive);
    await watching.started();
    expect(did, ['save']);
    platform(tester, AppLifecycleState.resumed);
    expect(did, ['save', 'resume']);
  });

  testWidgets('an app that comes to the screen while the platform is asked '
      'saves nothing, so that its agent is not left suspended',
      (tester) async {
    tester.binding.resetInternalState();
    final watching = watch(inBackground: () async {
      platform(tester, AppLifecycleState.resumed);
      return true;
    });
    platform(tester, AppLifecycleState.inactive);
    await watching.started();
    expect(did, ['resume']);
  });

  testWidgets('an app the platform says is not in the background saves '
      'nothing at its agent\'s start', (tester) async {
    tester.binding.resetInternalState();
    final watching = watch(inBackground: () async => false);
    await watching.started();
    expect(did, isEmpty);
    platform(tester, AppLifecycleState.resumed);
  });

  testWidgets('an app that comes to the screen while its agent starts saves '
      'nothing', (tester) async {
    tester.binding.resetInternalState();
    final watching = watch();
    platform(tester, AppLifecycleState.resumed);
    did.clear();
    await watching.started();
    expect(did, isEmpty);
  });

  testWidgets('an app on the screen, behind a question of the system\'s, saves '
      'nothing at its agent\'s start', (tester) async {
    platform(tester, AppLifecycleState.resumed);
    final watching = watch();
    platform(tester, AppLifecycleState.inactive);
    await watching.started();
    expect(did, isEmpty);
  });

  testWidgets('an app that goes to the background saves, and resumes when it '
      'comes back', (tester) async {
    platform(tester, AppLifecycleState.resumed);
    final watching = watch();
    await watching.started();
    for (final state in const [
      AppLifecycleState.inactive,
      AppLifecycleState.hidden,
      AppLifecycleState.paused,
    ]) {
      platform(tester, state);
    }
    expect(did, ['save']);
    for (final state in const [
      AppLifecycleState.hidden,
      AppLifecycleState.inactive,
      AppLifecycleState.resumed,
    ]) {
      platform(tester, state);
    }
    expect(did, ['save', 'resume']);
  });

  testWidgets('an error of a save is reported', (tester) async {
    tester.binding.resetInternalState();
    final watching = watch(save: () => Future.error(StateError('no store')));
    await watching.started();
    expect(faults, hasLength(1));
    platform(tester, AppLifecycleState.resumed);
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
