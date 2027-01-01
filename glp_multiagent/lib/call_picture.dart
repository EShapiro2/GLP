/// A picture of the phone's camera made small, upright and a JPEG, for a call.
library;

import 'dart:typed_data';

import 'package:image/image.dart' as img;

/// A picture as the camera gives it: `yuv420`, of three planes, or `bgra8888`,
/// of one, with the length of a row and of a pixel in each.
typedef RawPicture = ({
  bool yuv,
  int width,
  int height,
  List<({Uint8List bytes, int row, int pixel})> planes,

  /// How far to turn it to the right, 0, 90, 180 or 270, to stand upright.
  int turn,
});

/// The width of a picture of a call.
const int callPictureWidth = 240;

/// [raw] as a JPEG, upright, [callPictureWidth] wide.
Uint8List callPicture(RawPicture raw) {
  final side = raw.turn % 180 != 0;
  final fullWide = side ? raw.height : raw.width;
  final fullHigh = side ? raw.width : raw.height;
  final wide = fullWide < callPictureWidth ? fullWide : callPictureWidth;
  final high = fullHigh * wide ~/ fullWide;
  final out = img.Image(width: wide, height: high);
  final p = raw.planes;
  for (var y = 0; y < high; y++) {
    for (var x = 0; x < wide; x++) {
      // The place in the upright picture of full size, then in the camera's.
      final u = x * fullWide ~/ wide, v = y * fullHigh ~/ high;
      final (cx, cy) = switch (raw.turn) {
        90 => (v, raw.height - 1 - u),
        180 => (raw.width - 1 - u, raw.height - 1 - v),
        270 => (raw.width - 1 - v, u),
        _ => (u, v),
      };
      if (raw.yuv) {
        final l = p[0].bytes[cy * p[0].row + cx * p[0].pixel];
        final cb =
            p[1].bytes[(cy >> 1) * p[1].row + (cx >> 1) * p[1].pixel] - 128;
        final cr =
            p[2].bytes[(cy >> 1) * p[2].row + (cx >> 1) * p[2].pixel] - 128;
        out.setPixelRgb(
            x,
            y,
            (l + 1.402 * cr).round().clamp(0, 255),
            (l - .344 * cb - .714 * cr).round().clamp(0, 255),
            (l + 1.772 * cb).round().clamp(0, 255));
      } else {
        final i = cy * p[0].row + cx * 4, b = p[0].bytes;
        out.setPixelRgb(x, y, b[i + 2], b[i + 1], b[i]);
      }
    }
  }
  return img.encodeJpg(out, quality: 45);
}
