/// The time at which wait/1 and wait_until/1 succeed, on a clock that the test
/// controls (GLP paper 9b2cef0, sections/appendix-guards.tex, the time guards:
/// "wait(D) suspends until the clock reads D milliseconds more than it read
/// when the wait began, then succeeds.  wait_until(T) suspends until the clock
/// reads T or more, then succeeds").  Both take a Number, so a Real too, and the
/// clock reads whole milliseconds.  Until 2026-12-31 wait/1 cut the fraction
/// off, and wait(0.5) did not wait (Udi's chat, audit pull request 368).
///
/// Fixture: programs/tests/time_guards.
library;

import 'dart:async';
import 'dart:io';

import 'package:glp_runtime/engine/glp_engine.dart';
import 'package:glp_runtime/runtime/scheduler.dart' show ExecutionStatus;
import 'package:glp_runtime/runtime/terms.dart' as rt;
import 'package:test/test.dart';

const _start = 1000000;
const _look = Duration(milliseconds: 10);

/// The milliseconds the clock goes on in the run of [goal], whose answer T is
/// the clock's time at its end.  The timer of a guard moves the clock by its
/// duration, and the engine's look for work while a timer is pending, each ten
/// milliseconds ([_look]), does not.
Future<int> _passed(String goal) {
  var clock = _start;
  return runZoned(() async {
    final engine =
        GlpEngine(rootSelfGlpPath: File('../programs/self.glp').absolute.path);
    engine.runtime.systemClock = () => clock;
    expect(
        engine.loadProgram(
            Directory('../programs/tests/time_guards').absolute.path),
        isTrue);
    final r = await engine.runGoal(goal);
    expect(r.status, ExecutionStatus.succeeded, reason: '${r.error}');
    final t = engine.runtime.heap.dereference(r.bindings['T']!) as rt.ConstTerm;
    return (t.value as int) - _start;
  }, zoneSpecification: ZoneSpecification(
      createTimer: (self, parent, zone, duration, fire) =>
          parent.createTimer(zone, Duration.zero, () {
            if (duration != _look) clock += duration.inMilliseconds;
            fire();
          })));
}

void main() {
  for (final (d, passed) in const [
    ('0', 0),
    ('0.0', 0),
    ('0.5', 1),
    ('1', 1),
    ('1.0', 1),
    ('1.5', 2),
    ('250', 250),
  ]) {
    test('wait($d) succeeds when the clock has gone on by $passed', () async {
      expect(await _passed('waited($d, T).'), passed);
    });
  }

  for (final (t, passed) in const [
    ('999999.5', 0),
    ('1000000', 0),
    ('1000000.5', 1),
    ('1000001', 1),
    ('1000250.5', 251),
  ]) {
    test('wait_until($t) succeeds when the clock has gone on by $passed',
        () async {
      expect(await _passed('waited_until($t, T).'), passed);
    });
  }
}
