/// A picture of the camera made small and upright (lib/call_picture.dart).
library;

import 'dart:typed_data';

import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/call_picture.dart';
import 'package:image/image.dart' as img;

const int _w = 640, _h = 480;

/// The scene stands upright with its top half red and its bottom half blue; the
/// left quarter of the top is white.  [turn] is how the camera is turned.
int _scene(double x, double y) =>
    y > .5 ? 0x0000ff : (x < .25 ? 0xffffff : 0xff0000);

RawPicture _raw({required bool yuv, required int turn}) {
  int at(int cx, int cy) {
    final a = cx / _w, b = cy / _h;
    return switch (turn) {
      90 => _scene(1 - b, a),
      180 => _scene(1 - a, 1 - b),
      270 => _scene(b, 1 - a),
      _ => _scene(a, b),
    };
  }

  if (!yuv) {
    const row = _w * 4 + 32;
    final b = Uint8List(row * _h);
    for (var y = 0; y < _h; y++) {
      for (var x = 0; x < _w; x++) {
        final c = at(x, y), i = y * row + x * 4;
        b[i] = c & 255;
        b[i + 1] = c >> 8 & 255;
        b[i + 2] = c >> 16;
      }
    }
    return (yuv: false, width: _w, height: _h, turn: turn,
        planes: [(bytes: b, row: row, pixel: 4)]);
  }
  const row = _w + 64;
  final l = Uint8List(row * _h),
      u = Uint8List(row * _h ~/ 2),
      v = Uint8List(row * _h ~/ 2);
  for (var y = 0; y < _h; y++) {
    for (var x = 0; x < _w; x++) {
      final c = at(x, y), r = c >> 16, g = c >> 8 & 255, b = c & 255;
      l[y * row + x] = (.299 * r + .587 * g + .114 * b).round();
      final i = (y >> 1) * row + (x >> 1) * 2;
      u[i] = (128 - .169 * r - .331 * g + .5 * b).round().clamp(0, 255);
      v[i] = (128 + .5 * r - .419 * g - .081 * b).round().clamp(0, 255);
    }
  }
  return (yuv: true, width: _w, height: _h, turn: turn, planes: [
    (bytes: l, row: row, pixel: 1),
    (bytes: u, row: row, pixel: 2),
    (bytes: v, row: row, pixel: 2),
  ]);
}

void main() {
  for (final yuv in [true, false]) {
    for (final turn in [0, 90, 180, 270]) {
      test('upright, from ${yuv ? 'yuv420' : 'bgra8888'} turned $turn', () {
        final jpeg = callPicture(_raw(yuv: yuv, turn: turn));
        final p = img.decodeJpg(jpeg)!;
        expect((p.width, p.height),
            turn % 180 == 0 ? (240, 180) : (240, 320));
        void colour(double x, double y, int r, int g, int b) {
          final c = p.getPixel((x * p.width).toInt(), (y * p.height).toInt());
          expect(c.r, closeTo(r, 25));
          expect(c.g, closeTo(g, 25));
          expect(c.b, closeTo(b, 25));
        }

        colour(.1, .2, 255, 255, 255);
        colour(.7, .2, 255, 0, 0);
        colour(.1, .8, 0, 0, 255);
        colour(.9, .8, 0, 0, 255);
      });
    }
  }

  test('a small picture is not made larger', () {
    final p = img.decodeJpg(callPicture((
      yuv: false,
      width: 100,
      height: 50,
      turn: 0,
      planes: [(bytes: Uint8List(100 * 50 * 4), row: 400, pixel: 4)]
    )))!;
    expect((p.width, p.height), (100, 50));
  });
}
