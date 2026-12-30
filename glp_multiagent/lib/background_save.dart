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

import 'package:flutter/widgets.dart';

/// Watches the app's place on the screen from its making until [dispose]: at
/// `AppLifecycleState.paused` it calls [save], and at
/// `AppLifecycleState.resumed` [resume], by which the agent takes events again
/// and the running mark is set (IGLP db0a117, Persistence, When).  An error of
/// either goes to [onFault].
class BackgroundSave {
  final Future<bool> Function() save;
  final Future<void> Function() resume;
  final void Function(Object error, StackTrace stack) onFault;
  late final AppLifecycleListener _listener;

  BackgroundSave(
      {required this.save, required this.resume, required this.onFault}) {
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
  /// background, as iOS does for a Bluetooth event, is told of no change until
  /// it comes to the screen, and may be ended before: its state is saved now,
  /// and the agent waits as in any app in the background.
  Future<void> started() async {
    final state = WidgetsBinding.instance.lifecycleState;
    if (state == AppLifecycleState.resumed ||
        state == AppLifecycleState.inactive) {
      return;
    }
    await _save();
  }

  void dispose() => _listener.dispose();
}
