/// The agent's state saved when the app is in the background, and the agent
/// resumed when the app comes to the screen.
///
/// "A phone ends an application in the background with no notice, so on a phone
/// the host saves the state when the application goes to the background" (IGLP,
/// Implementation Notes, "Persistence", When).  A crash erases the local state:
/// the agent restarts afresh, under the same key pair, in the next incarnation
/// (Persistence, Restart).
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
/// `AppLifecycleState.resumed` [resume], by which the agent takes events again
/// and the running mark is set (IGLP db0a117, Persistence, When).  An error of
/// either goes to [onFault].
class BackgroundSave {
  final Future<bool> Function() save;

  /// Whether the platform has the app in the background, or null where it does
  /// not say ([platformInBackground]).
  final Future<bool?> Function() inBackground;
  final Future<void> Function() resume;
  final void Function(Object error, StackTrace stack) onFault;
  late final AppLifecycleListener _listener;

  BackgroundSave(
      {required this.save,
      required this.resume,
      required this.inBackground,
      required this.onFault}) {
    _listener = AppLifecycleListener(onStateChange: (state) {
      if (state == AppLifecycleState.paused) {
        unawaited(_save());
      } else if (state == AppLifecycleState.resumed) {
        resume().catchError(onFault);
      }
    });
  }

  Future<void> _save() async {
    try {
      await save();
    } catch (e, stack) {
      onFault(e, stack);
    }
  }

  /// The agent has started.  An app that the platform started in the
  /// background, as iOS does for a Bluetooth event, is told of no `paused`
  /// until it has been on the screen, and may be ended before: its state is
  /// saved now, and the agent waits as in any app in the background.
  ///
  /// The framework's state does not tell such an app from one on the screen:
  /// iOS makes the app's view in the background too, and Flutter then reports
  /// `inactive`, as it does behind a question of the system's.  So the
  /// platform is asked, and the framework's state decides where it does not
  /// say.  An app that has come to the screen by the answer saves nothing: its
  /// resumption is past, and none would end the suspension.
  Future<void> started() async {
    try {
      final background = await inBackground();
      final state = WidgetsBinding.instance.lifecycleState;
      if (state == AppLifecycleState.resumed) return;
      if (!(background ?? state != AppLifecycleState.inactive)) return;
    } catch (e, stack) {
      onFault(e, stack);
      return;
    }
    await _save();
  }

  void dispose() => _listener.dispose();
}
