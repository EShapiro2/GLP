/// The app in the background: the agent's state saved when the app goes there,
/// and the agent resumed when the app comes to the screen.
///
/// "A phone ends an application in the background with no notice, so on a phone
/// the host saves the state when the application goes to the background, and
/// the agent takes no event while the application is in the background, also
/// when the phone starts it there" (IGLP 585c476, Implementation Notes,
/// "Persistence", When).  iOS starts the app in the background for a Bluetooth
/// event or the crossing of a place's border (Dan Bachar, GLP pull request 277).
library;

import 'dart:async';

import 'package:flutter/services.dart';
import 'package:flutter/widgets.dart';

/// The channel by which iOS says whether the app is in the background: the
/// Runner's (ios/Runner/AppDelegate.swift).
const MethodChannel appStateChannel = MethodChannel('grassroots/app_state');

/// Whether the platform has the app in the background now, or null where it
/// has no channel to say so, as Android and a desktop.
Future<bool?> platformInBackground(
    {MethodChannel channel = appStateChannel}) async {
  try {
    return await channel.invokeMethod<bool>('inBackground');
  } on MissingPluginException {
    return null;
  }
}

/// Watches the app's place on the screen from its making until [dispose]: at
/// `AppLifecycleState.paused` it calls [save], and at
/// `AppLifecycleState.resumed` [resume].  An error of either goes to
/// [onFault].
class AppBackground {
  final Future<bool> Function() save;
  final Future<void> Function() resume;

  /// Whether the platform has the app in the background, or null where it does
  /// not say ([platformInBackground]).
  final Future<bool?> Function() inBackground;
  final void Function(Object error, StackTrace stack) onFault;
  late final AppLifecycleListener _listener;

  AppBackground(
      {required this.save,
      required this.resume,
      required this.onFault,
      this.inBackground = platformInBackground}) {
    _listener = AppLifecycleListener(onStateChange: (state) {
      if (state == AppLifecycleState.paused) {
        unawaited(_caught(save));
      } else if (state == AppLifecycleState.resumed) {
        unawaited(_caught(resume));
      }
    });
  }

  Future<void> _caught(Future<Object?> Function() call) async {
    try {
      await call();
    } catch (e, stack) {
      onFault(e, stack);
    }
  }

  /// [start] the agent, telling it whether the app is in the background.
  ///
  /// The framework's state does not tell an app that iOS started there from
  /// one on the screen: iOS makes the app's view in the background too, and
  /// Flutter then reports `inactive`, as it does behind a question of the
  /// system's.  So the platform is asked, and the framework's state decides
  /// where the platform does not say.  An app that has come to the screen by
  /// the answer is not in the background.  Any later resumption calls
  /// [resume], since nothing is awaited between the framework's state and the
  /// start.
  Future<void> starting(
      Future<void> Function({required bool inBackground}) start) async {
    bool? there;
    try {
      there = await inBackground();
    } catch (e, stack) {
      onFault(e, stack);
      there = false;
    }
    final state = WidgetsBinding.instance.lifecycleState;
    await start(
        inBackground: state != AppLifecycleState.resumed &&
            (there ?? state == AppLifecycleState.paused));
  }

  void dispose() => _listener.dispose();
}
