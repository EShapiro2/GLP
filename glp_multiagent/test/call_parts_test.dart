/// The parts of a voice and of a picture in a call (lib/call_parts.dart).
library;

import 'dart:math';
import 'dart:typed_data';

import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/call_parts.dart';

/// A tone, as the microphone gives it.
Int16List tone(int parts) => Int16List.fromList([
      for (var i = 0; i < parts * voicePart; i++)
        (9000 * sin(2 * pi * 440 * i / voiceRate)).round()
    ]);

/// The difference of two sounds, in decibels under the first.
double noise(Int16List a, Int16List b) {
  var signal = 0.0, wrong = 0.0;
  for (var i = 0; i < a.length; i++) {
    signal += a[i] * a[i];
    wrong += pow(a[i] - b[i], 2);
  }
  return 10 * log(signal / wrong) / ln10;
}

List<Uint8List> cut(Int16List samples, {bool Function()? slow}) {
  final parts = <Uint8List>[], out = VoiceOut(parts.add, slow: slow);
  final bytes = samples.buffer.asUint8List();
  // In pieces of an odd length, as a microphone may give.
  for (var i = 0; i < bytes.length; i += 777) {
    out.add(Uint8List.sublistView(bytes, i, min(i + 777, bytes.length)));
  }
  return parts;
}

void main() {
  test('a voice comes through, each part in one packet', () {
    final said = tone(20), parts = cut(said);
    expect(parts, hasLength(20));
    expect(parts.every((p) => p.length == 246), isTrue);
    final into = VoiceIn();
    final heard = <int>[];
    for (final p in parts) {
      into.add(p);
      if (heard.isNotEmpty || p == parts[VoiceIn.held - 1]) heard.addAll(into.next());
    }
    // The first parts were held back.
    final some = Int16List.fromList(heard.sublist(voicePart));
    expect(noise(Int16List.sublistView(said, voicePart, heard.length), some),
        greaterThan(25));
  });

  test('over Bluetooth half as many parts, and a voice that changes its way', () {
    final said = tone(20), slow = cut(said, slow: () => true);
    expect(slow, hasLength(10));
    expect(slow.every((p) => p.length == 246), isTrue);
    var asked = 0;
    // Eight parts of 30 ms by Bluetooth, and then by an IP network.
    final both = cut(said, slow: () => asked++ < 4);
    expect(both, hasLength(4 + 12));
    for (final parts in [slow, both]) {
      final into = VoiceIn(), heard = <int>[];
      for (final p in parts) {
        into.add(p);
        if (into.waits >= VoiceIn.held || heard.isNotEmpty) {
          heard.addAll(into.next());
          if (p[0] != parts.last[0] || parts == slow) heard.addAll(into.next());
        }
      }
      // The filter and the middles make it four samples late.
      final some = Int16List.fromList(heard.sublist(voicePart, 7 * voicePart));
      expect(
          noise(Int16List.sublistView(said, voicePart - 4, 7 * voicePart - 4),
              some),
          greaterThan(20));
    }
  });

  test('parts in another order are played in their own, one lost is softened',
      () {
    final said = tone(6), parts = cut(said), into = VoiceIn();
    for (final i in [2, 0, 1, 5, 4]) {
      into.add(parts[i]);
    }
    final heard = [for (var i = 0; i < 6; i++) into.next()];
    for (final i in [1, 2, 4, 5]) {
      expect(
          noise(Int16List.sublistView(said, i * voicePart, (i + 1) * voicePart),
              heard[i]),
          greaterThan(25),
          reason: 'part $i');
    }
    expect(heard[3].reduce(max), closeTo(heard[2].reduce(max) / 2, 2));
    // One that comes when its turn is over is not played.
    into.add(parts[3]);
    expect(into.next().reduce(max), lessThan(heard[5].reduce(max)));
  });

  test('a voice that was silent goes on, and one that began again too', () {
    final parts = cut(tone(10)), into = VoiceIn();
    parts.take(4).forEach(into.add);
    for (var i = 0; i < 12; i++) {
      into.next();
    }
    expect(into.next().every((s) => s == 0), isTrue);
    parts.skip(5).take(VoiceIn.held).forEach(into.add);
    expect(into.next().reduce(max), greaterThan(8000));
    // The same numbers again, from a phone whose call began anew, far behind.
    final far = VoiceIn();
    void as(int n, Uint8List p) => far.add(Uint8List.fromList(p)
      ..[1] = n >> 8
      ..[2] = n & 255);
    for (var i = 0; i < VoiceIn.held; i++) {
      as(5000 + i, parts[i]);
    }
    far.next();
    parts.take(VoiceIn.held).forEach(far.add);
    expect(far.next().reduce(max), greaterThan(8000));
  });

  test('no more than a few parts wait, so the voice is never far behind', () {
    final parts = cut(tone(40)), into = VoiceIn();
    parts.forEach(into.add);
    var n = 0;
    while (into.next().reduce(max) > 5000) {
      n++;
    }
    expect(n, VoiceIn.most);
  });

  test('a muted voice is silence', () {
    final parts = <Uint8List>[], out = VoiceOut(parts.add)..muted = true;
    out.add(tone(VoiceIn.held).buffer.asUint8List());
    final into = VoiceIn();
    parts.forEach(into.add);
    expect(into.next().every((s) => s.abs() < 8), isTrue);
  });

  test('a picture comes through whole, or not at all', () {
    final r = Random(1);
    Uint8List picture(int n) =>
        Uint8List.fromList([for (var i = 0; i < n; i++) r.nextInt(256)]);
    final parts = <Uint8List>[], out = PictureOut(parts.add);
    final a = picture(3500), b = picture(1000), c = picture(2001);
    [a, b, c].forEach(out.add);
    expect(parts.map((p) => p.length), everyElement(lessThanOrEqualTo(1005)));
    expect(parts, hasLength(4 + 1 + 3));
    final into = PictureIn();
    // The second part of the first is lost; the parts of the last are turned.
    final shown = [
      for (final i in [0, 2, 3, 4, 7, 5, 6, 6])
        if (into.add(parts[i]) case final p?) p
    ];
    expect(shown, [b, c]);
    out.off();
    expect(CallPart.of(parts.last), CallPart.noPicture);
    expect(CallPart.of(Uint8List(0)), isNull);
  });
}
