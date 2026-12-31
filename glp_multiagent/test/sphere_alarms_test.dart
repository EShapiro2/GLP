// The alarms of a Sphere App (lib/sphere_alarms.dart): what the program shows
// is what the phone's clock keeps, and a time of day is picked on the screen.
import 'dart:async';

import 'package:flutter/material.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/phone_clock.dart';
import 'package:glp_multiagent/sphere_alarms.dart';
import 'package:glp_multiagent/sphere_host.dart';
import 'package:glp_multiagent/sphere_screen.dart';
import 'package:glp_multiagent/ui_runtime/term.dart';
import 'package:timezone/timezone.dart' as tz;

import 'fixture_term.dart';

final _me = 'a' * 64;

final _sphere = SphereFile.parse('Name: Childhood\nPages: Alarms ⏰, Friends 🤝\n'
    'On Alarms: Set alarm\nAlarm: Alarms\n');

/// A screen with the alarms [hours], and the button that sets one.
GTerm _screen(List<String> hours, {String list = 'Alarms'}) =>
    GStruct('screens', [
      fixtureTerm("screen(yes, [rel(child, [args(['$_me'])])], "
          "[button('Quiet Hours', 'Set alarm', 'Set alarm', [], "
          "[fld(hour, value, 'time of day')])], [], [], [], [], [], [], [], "
          "[listed('Quiet Hours', '$list', "
          "[${[
        for (final h in hours)
          "[shown('$_me'), word('has the alarm'), shown('$h')]"
      ].join(', ')}])])")
    ]);

class _Kept implements PhoneClock {
  final List<Set<int>> all = [];
  Object? fails;
  Completer<void>? holds;
  @override
  Future<void> keep(Set<DayTime> times) async {
    await holds?.future;
    if (fails case final e?) throw e;
    all.add(times);
  }
}

(SphereView, List<String>) _view() {
  final sent = <String>[];
  return (
    SphereView(
        me: _me,
        sphere: _sphere,
        send: (act) async => sent.add(formatTerm(act))),
    sent
  );
}

void main() {
  test('a time of day', () {
    expect(dayTimeOf('7:00'), 420);
    expect(dayTimeOf('07:05'), 425);
    expect(dayTimeOf('23:59'), 1439);
    for (final no in ['24:00', '7:60', '7', '', 'seven', '7:0', '17:000']) {
      expect(dayTimeOf(no), isNull, reason: no);
    }
    for (var t = 0; t < 1440; t++) {
      expect(dayTimeOf(dayTimeText(t ~/ 60, t % 60)), t);
    }
  });

  test('a time zone by each name that a phone may give', () {
    for (final name in ['Etc/UTC', 'Asia/Jerusalem', 'Asia/Calcutta', 'GMT']) {
      expect(zoneOf(name).name, name);
    }
    final now = DateTime.now();
    expect(tz.TZDateTime.from(now, zoneOf('No/Such')).timeZoneOffset,
        now.timeZoneOffset);
  });

  test('the clock keeps the alarms that the program shows', () async {
    final (view, _) = _view();
    final clock = _Kept();
    SphereAlarms(view, clock, (e, _) => fail('$e'));
    await pumpEventQueue();
    expect(clock.all, isEmpty, reason: 'no screen yet: the phone keeps its own');
    view.handle(_screen(['07:00', '19:30']));
    await pumpEventQueue();
    view.handle(_screen(['07:00', '19:30']));
    await pumpEventQueue();
    view.handle(_screen(['19:30']));
    await pumpEventQueue();
    view.handle(_screen([]));
    await pumpEventQueue();
    expect(clock.all, [
      {420, 1170},
      {1170},
      <int>{},
    ]);
  });

  test('only the newest of quick changes, and again after a fault', () async {
    final (view, _) = _view();
    final clock = _Kept()..holds = Completer();
    final faults = <Object>[];
    SphereAlarms(view, clock, (e, _) => faults.add(e));
    for (final h in ['01:00', '02:00', '03:00']) {
      view.handle(_screen([h]));
      await pumpEventQueue();
    }
    clock.holds!.complete();
    await pumpEventQueue();
    expect(clock.all, [
      {60},
      {180},
    ]);
    clock.fails = 'no leave';
    view.handle(_screen(['04:00']));
    await pumpEventQueue();
    expect(faults, ['no leave']);
    clock.fails = null;
    view.handle(_screen(['04:00']));
    await pumpEventQueue();
    expect(clock.all.last, {240});
  });

  test('another list with a time is no alarm', () async {
    final (view, _) = _view();
    final clock = _Kept();
    SphereAlarms(view, clock, (e, _) => fail('$e'));
    view.handle(_screen(['07:00'], list: 'Quiet hours'));
    await pumpEventQueue();
    expect(clock.all, [<int>{}]);
  });

  testWidgets('the child picks a time and sets the alarm', (t) async {
    final (view, sent) = _view();
    view.handle(_screen(['19:30']));
    await t.pumpWidget(
        MaterialApp(home: SphereSurface(view: view, sphere: _sphere)));
    await t.pumpAndSettle();
    expect(find.text('19:30'), findsOneWidget);
    await t.tap(find.byKey(const Key('field Set alarm')));
    await t.pumpAndSettle();
    await t.tap(find.text('OK'));
    await t.pumpAndSettle();
    expect(find.text('07:00'), findsOneWidget);
    await t.tap(find.text('Set alarm'));
    await t.pumpAndSettle();
    expect(sent, ["presses('Set alarm', [], ['07:00'])"]);
  });
}
