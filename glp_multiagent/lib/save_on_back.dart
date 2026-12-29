/// The end of the app by Android's Back: a graceful exit, so the agent's state
/// is saved first.
///
/// "The host saves the state at a graceful exit of the application", and an
/// application "exits gracefully when it ends after the runtime has saved the
/// local state of its agent, the agent having taken no transition since the
/// save" (IGLP, Implementation Notes, "Persistence", and Definition "Graceful
/// Exit, Crash").  Back on the app's one screen ends the app: the platform
/// announces that it goes to the background and, 6 ms later on a Pixel, that it
/// ends, before the save made at the first announcement is on the disc.  So
/// until 2026-12-29 the next start found the running mark set, and followed a
/// crash (GLP issue 221).  Home and the other apps leave the app in the
/// background, and the save made there has its time.
library;

import 'package:flutter/services.dart';
import 'package:flutter/widgets.dart';

/// [child], the app's screen, on which Back saves the agent's state by [save]
/// and, once that has ended, ends the app; with no [save], where no agent runs,
/// Back ends the app at once.  A save that fails ends the app too, the store
/// keeping the state saved before it: the runtime reports the failure
/// (`AgentRuntime.save`).
class SaveOnBack extends StatefulWidget {
  final Future<bool> Function()? save;
  final Widget child;

  const SaveOnBack({super.key, required this.save, required this.child});

  @override
  State<SaveOnBack> createState() => _SaveOnBackState();
}

class _SaveOnBackState extends State<SaveOnBack> {
  /// Whether a Back is being taken: another, before the app ends, does nothing.
  bool _ending = false;

  Future<void> _end() async {
    final save = widget.save;
    if (save == null || _ending) return;
    _ending = true;
    try {
      await save();
    } finally {
      _ending = false;
      await SystemNavigator.pop();
    }
  }

  @override
  Widget build(BuildContext context) => PopScope<Object?>(
        canPop: widget.save == null,
        onPopInvokedWithResult: (popped, _) {
          if (!popped) _end();
        },
        child: widget.child,
      );
}
