/// The alarms of a Sphere App: the phone of a person sounds each day at the
/// times that the person set.
///
/// The program holds the alarms and shows them in the list that the sphere's
/// file names, `Alarm: Alarms`.  This file gives them to the phone's own clock
/// (phone_clock.dart).
library;

import 'package:flutter/foundation.dart';

import 'phone_clock.dart';
import 'sphere_host.dart';

/// Keeps [_clock] at the alarms that the program shows.
class SphereAlarms {
  final SphereView _view;
  final PhoneClock _clock;
  final void Function(Object error, StackTrace stack) _failed;
  Set<DayTime>? _last;
  Future<void> _turn = Future.value();

  SphereAlarms(this._view, this._clock, this._failed) {
    _view.addListener(_follow);
    _follow();
  }

  /// The alarms of the owner that [screen] shows.
  static Set<DayTime> of(SphereScreenTerm screen, String list) => {
        for (final l in screen.lists)
          if (l.name == list)
            for (final row in l.rows)
              for (final w in row)
                if (w.value case final v?)
                  if (dayTimeOf(textOf(v)) case final t?) t,
      };

  void _follow() {
    final screen = _view.screen, list = _view.sphere.alarms;
    // Before the first screen the phone keeps the alarms that it has.
    if (screen == null || list == null) return;
    final now = of(screen, list);
    if (setEquals(now, _last)) return;
    _last = now;
    // One change after the other, and only the newest.
    _turn = _turn.then((_) async {
      if (identical(now, _last)) await _clock.keep(now);
    }).catchError((Object e, StackTrace s) {
      // The next screen tries again.
      if (identical(now, _last)) _last = null;
      _failed(e, s);
    });
  }

  void stop() => _view.removeListener(_follow);
}
