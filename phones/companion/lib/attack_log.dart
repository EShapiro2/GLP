import 'package:flutter/foundation.dart';

/// One recorded outcome.
class LogEntry {
  LogEntry(this.time, this.message);

  final DateTime time;
  final String message;

  @override
  String toString() => '${time.toIso8601String()}  $message';
}

/// Collects every attack outcome, notifies listeners (the log screen and each
/// attack row), and prints each line to the device log tagged `COMPANION`
/// (Android logcat and iOS device log via debugPrint), as the design requires.
class AttackLog extends ChangeNotifier {
  AttackLog._();

  static final AttackLog instance = AttackLog._();

  final List<LogEntry> _entries = <LogEntry>[];

  List<LogEntry> get entries => List.unmodifiable(_entries);

  /// Records [message]: appends it, prints `COMPANION <message>`, and notifies.
  void log(String message) {
    _entries.add(LogEntry(DateTime.now(), message));
    // The tag the design names; on Android this shows in logcat, on iOS in the
    // device log. debugPrint is throttled but preserves every line.
    debugPrint('COMPANION $message');
    notifyListeners();
  }

  /// The whole log as text, newest last, for the "copy all" button.
  String asText() => _entries.map((e) => e.toString()).join('\n');

  void clear() {
    _entries.clear();
    notifyListeners();
  }
}
