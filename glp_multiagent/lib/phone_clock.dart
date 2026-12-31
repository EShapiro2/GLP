/// The phone's own clock, which sounds at the alarms that an app gives it, also
/// when the app is closed, in the quiet hours and in silence.
library;

import 'dart:io';

import 'package:flutter/foundation.dart';
import 'package:flutter_alarmkit/flutter_alarmkit.dart';
import 'package:flutter_local_notifications/flutter_local_notifications.dart';
import 'package:flutter_timezone/flutter_timezone.dart';
import 'package:timezone/data/latest_all.dart' as zones;
import 'package:timezone/timezone.dart' as tz;

/// A time of day, in minutes from midnight.
typedef DayTime = int;

/// The time of day that [text] says, as `7:00` or `19:30`, or null.
DayTime? dayTimeOf(String text) {
  final m = RegExp(r'^\s*(\d{1,2})[:.](\d{2})\s*$').firstMatch(text);
  if (m == null) return null;
  final h = int.parse(m[1]!), min = int.parse(m[2]!);
  return h < 24 && min < 60 ? h * 60 + min : null;
}

/// The text of a time of day, one for each: `07:00`.
String dayTimeText(int hour, int minute) =>
    '${'$hour'.padLeft(2, '0')}:${'$minute'.padLeft(2, '0')}';

/// The time zone that the phone calls [name], as `Asia/Jerusalem`, `Etc/UTC` or
/// `Asia/Calcutta`; or, for a name that is not known here, one whose time is the
/// phone's now and half a year from now.
tz.Location zoneOf(String name) {
  zones.initializeTimeZones();
  final all = tz.timeZoneDatabase.locations;
  if (all[name] case final known?) return known;
  final now = DateTime.now(), later = now.add(const Duration(days: 182));
  bool same(tz.Location l, DateTime at) =>
      tz.TZDateTime.from(at, l).timeZoneOffset == at.timeZoneOffset;
  return all.values.firstWhere((l) => same(l, now) && same(l, later),
      orElse: () => all.values.firstWhere((l) => same(l, now),
          orElse: () => tz.UTC));
}

/// The phone's clock.
abstract class PhoneClock {
  /// Has the phone sound each day at [times] and at no other time.
  Future<void> keep(Set<DayTime> times);
}

/// The clock of this phone: the alarm clock of Android, and the alarms of an
/// iPhone from iOS 26.  An older iPhone has no alarms for apps, so there a
/// notice sounds, and is silent when the phone is.
/// [name] is the name of the app, which the alarm shows.
PhoneClock phoneClock(String name) => _Clock(name);

class _Clock implements PhoneClock {
  final String _name;
  final _notices = FlutterLocalNotificationsPlugin();
  _Clock(this._name);

  /// The notices of the alarms have the numbers from here on, by their time.
  static const _first = 0x70000000;

  /// Android's flag by which a notice sounds until the person sees it.
  static const _insistent = 4;

  @override
  Future<void> keep(Set<DayTime> times) async {
    if (Platform.isIOS && await _keepOnIPhone(times)) return;
    if (!Platform.isAndroid && !Platform.isIOS) return;
    final here =
        zoneOf((await FlutterTimezone.getLocalTimezone()).identifier);
    for (final n in await _notices.pendingNotificationRequests()) {
      final t = n.id - _first;
      if (t >= 0 && t < 24 * 60 && !times.contains(t)) {
        await _notices.cancel(n.id);
      }
    }
    final now = tz.TZDateTime.now(here);
    for (final t in times) {
      var next = tz.TZDateTime(
          here, now.year, now.month, now.day, t ~/ 60, t % 60);
      if (!next.isAfter(now)) {
        next = tz.TZDateTime(
            here, now.year, now.month, now.day + 1, t ~/ 60, t % 60);
      }
      // Set again at each start: the phone may be in another time zone.
      await _notices.zonedSchedule(
          _first + t,
          _name,
          '⏰ ${dayTimeText(t ~/ 60, t % 60)}',
          next,
          NotificationDetails(
              android: AndroidNotificationDetails('alarms', 'Alarms',
                  importance: Importance.max,
                  priority: Priority.max,
                  category: AndroidNotificationCategory.alarm,
                  visibility: NotificationVisibility.public,
                  sound: const UriAndroidNotificationSound(
                      'content://settings/system/alarm_alert'),
                  audioAttributesUsage: AudioAttributesUsage.alarm,
                  additionalFlags: Int32List.fromList(const [_insistent]),
                  timeoutAfter: const Duration(minutes: 10).inMilliseconds),
              iOS: const DarwinNotificationDetails(
                  presentSound: true,
                  interruptionLevel: InterruptionLevel.timeSensitive)),
          androidScheduleMode: AndroidScheduleMode.alarmClock,
          matchDateTimeComponents: DateTimeComponents.time);
    }
  }

  /// Whether the iPhone has alarms for apps, and its person gave the leave.
  Future<bool> _keepOnIPhone(Set<DayTime> times) async {
    final major = int.tryParse(
        RegExp(r'\d+').firstMatch(Platform.operatingSystemVersion)?[0] ?? '');
    if (major == null || major < 26) return false;
    final clock = FlutterAlarmkit();
    // The leave is asked for with the first alarm, and not before.
    if (times.isNotEmpty && !await clock.requestAuthorization()) return false;
    final there = <DayTime>{};
    for (final a in await clock.getAlarms()) {
      final t = switch (a.schedule) {
        RelativeAlarmSchedule(:final hour, :final minute) => hour * 60 + minute,
        _ => -1,
      };
      if (times.contains(t) && there.add(t)) continue;
      await clock.cancelAlarm(alarmId: a.id);
    }
    for (final t in times.difference(there)) {
      await clock.scheduleRecurrentAlarm(
          weekdays: Weekday.values.toSet(),
          hour: t ~/ 60,
          minute: t % 60,
          label: _name);
    }
    return true;
  }
}
