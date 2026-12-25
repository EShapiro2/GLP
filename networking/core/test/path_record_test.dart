import 'package:test/test.dart';

import 'package:grassroots_networking_core/grassroots_networking_core.dart';
import 'package:grassroots_networking_core/src/paths/path_record.dart';

/// The record of one path to a peer and the arithmetic of its score (GNA,
/// decision 45): pure values, with time passed in.
void main() {
  final t0 = DateTime.utc(2026, 1, 1);
  const wan = PathRecord(
    underlay: Underlay.wan,
    address: '203.0.113.7:4000',
    source: PathSource.glp,
  );

  PathRecord window(PathRecord record, {required int acked, required int of}) {
    var after = record;
    for (var i = 0; i < of; i++) {
      after = after.withTransmission(acknowledged: i < acked);
    }
    return after;
  }

  test('a new record stands at the initial score, with nothing counted', () {
    expect(wan.score, 50);
    expect(wan.misses, 0);
    expect(wan.lastAnsweredAt, isNull);
    expect((wan.sent, wan.acked), (0, 0));
  });

  test('a completed session and two clean windows go 50, 70, 82, 89', () {
    final connected = wan.withSessionCompleted();
    expect(connected.score, closeTo(70, 1e-9));
    final first = window(connected, acked: 30, of: 30);
    expect(first.score, closeTo(82, 1e-9));
    final second = window(first, acked: 30, of: 30);
    expect(second.score, closeTo(89.2, 1e-9));
  });

  test('three counted failures from 89 go 54, 32, 19, and count in a row', () {
    var record = const PathRecord(underlay: Underlay.pan, score: 89.2);
    final scores = <int>[];
    for (var i = 1; i <= 3; i++) {
      record = record.withMiss();
      expect(record.misses, i);
      scores.add(record.score.round());
    }
    expect(scores, [54, 32, 19]);
  });

  test('a window closes at 30 transmissions, with the percentage acknowledged',
      () {
    final open = window(wan, acked: 15, of: 29);
    expect((open.sent, open.acked), (29, 15));
    expect(open.score, 50, reason: 'an open window changes no score');
    final closed = open.withTransmission(acknowledged: false);
    expect((closed.sent, closed.acked), (0, 0));
    // 15 of 30 is a sample of 50, which leaves a score of 50 where it is.
    expect(closed.score, closeTo(50, 1e-9));
    expect(window(wan, acked: 0, of: 30).score, closeTo(30, 1e-9));
  });

  test('a partial window counts from 10 transmissions and is dropped below',
      () {
    final short = window(wan, acked: 0, of: 9).withWindowEnded();
    expect(short.score, 50);
    expect((short.sent, short.acked), (0, 0));
    final long = window(wan, acked: 10, of: 10).withWindowEnded();
    expect(long.score, closeTo(70, 1e-9));
    expect((long.sent, long.acked), (0, 0));
  });

  test('an authenticated answer clears the failures and moves no score', () {
    final missed = wan.withMiss().withMiss();
    final answered = missed.withAnswer(t0);
    expect(answered.misses, 0);
    expect(answered.lastAnsweredAt, t0);
    expect(answered.score, missed.score);
  });

  test('a reset keeps the address, its source and its last answer', () {
    final used = window(
        wan.withSessionCompleted().withAnswer(t0).withMiss(),
        acked: 3,
        of: 5);
    final reset = used.withReset();
    expect(reset.score, 50);
    expect(reset.misses, 0);
    expect((reset.sent, reset.acked), (0, 0));
    expect(reset.address, wan.address);
    expect(reset.source, PathSource.glp);
    expect(reset.lastAnsweredAt, t0);
  });

  test('the same samples give the same score on every underlay', () {
    double scoreOn(Underlay underlay) => window(
            PathRecord(underlay: underlay).withSessionCompleted(),
            acked: 24,
            of: 30)
        .withMiss()
        .score;
    expect(scoreOn(Underlay.pan), scoreOn(Underlay.lan));
    expect(scoreOn(Underlay.pan), scoreOn(Underlay.wan));
  });
}
