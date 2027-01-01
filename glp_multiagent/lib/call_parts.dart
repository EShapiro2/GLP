/// What two phones send each other in a call: the parts of a voice and of a
/// picture, each of which fits one packet and may be lost.
///
/// A voice is 16,000 samples a second, sent in parts of 30 ms, each packed to a
/// quarter by IMA ADPCM with its own first state, so that a lost part spoils no
/// other.  Bluetooth has room for fewer parts: there a voice is 8,000 samples a
/// second, in parts of 60 ms and as many bytes.  A picture is a JPEG, sent in as many parts as it needs; one with a
/// lost part is not shown.
library;

import 'dart:math';
import 'dart:typed_data';

/// The samples of a voice in a second, and in a part.
const int voiceRate = 16000, voicePart = 480;

/// The most bytes of a picture in a part, so that a part fits one packet.
const int picturePart = 1000;

const int _voice = 1, _picture = 2, _noPicture = 3, _slowVoice = 4;

const List<int> _steps = [
  7, 8, 9, 10, 11, 12, 13, 14, 16, 17, 19, 21, 23, 25, 28, 31, 34, 37, 41, 45, //
  50, 55, 60, 66, 73, 80, 88, 97, 107, 118, 130, 143, 157, 173, 190, 209, 230,
  253, 279, 307, 337, 371, 408, 449, 494, 544, 598, 658, 724, 796, 876, 963,
  1060, 1166, 1282, 1411, 1552, 1707, 1878, 2066, 2272, 2499, 2749, 3024, 3327,
  3660, 4026, 4428, 4871, 5358, 5894, 6484, 7132, 7845, 8630, 9493, 10442,
  11487, 12635, 13899, 15289, 16818, 18500, 20350, 22385, 24623, 27086, 29794,
  32767,
];
const List<int> _moves = [-1, -1, -1, -1, 2, 4, 6, 8];

/// The state of the packing: the last sample as the other phone has it, and the
/// place of the step.
class _Adpcm {
  int last, step;
  _Adpcm(this.last, this.step);

  int unpack(int code) {
    final s = _steps[step];
    var d = s >> 3;
    if (code & 4 != 0) d += s;
    if (code & 2 != 0) d += s >> 1;
    if (code & 1 != 0) d += s >> 2;
    last = (code & 8 != 0 ? last - d : last + d).clamp(-32768, 32767);
    step = (step + _moves[code & 7]).clamp(0, _steps.length - 1);
    return last;
  }

  int pack(int sample) {
    var d = sample - last, code = 0;
    if (d < 0) {
      code = 8;
      d = -d;
    }
    var s = _steps[step];
    for (final bit in const [4, 2, 1]) {
      if (d >= s) {
        code |= bit;
        d -= s;
      }
      s >>= 1;
    }
    unpack(code);
    return code;
  }
}

/// Cuts a voice into parts to send, of 16-bit samples as the microphone gives
/// them, in pieces of any length.
class VoiceOut {
  final void Function(Uint8List part) _send;
  final _samples = Int16List(voicePart);
  final _state = _Adpcm(0, 0);
  int _filled = 0, _number = 0;

  /// The low half of a sample whose high half is in the next piece.
  int? _half;

  /// Whether the person is silent for the other: the parts then carry silence.
  bool muted = false;

  /// Whether the way to the other phone is slow, asked at each part.
  final bool Function() _slow;

  VoiceOut(this._send, {bool Function()? slow}) : _slow = slow ?? (() => false);

  /// The newest samples before the part, for the filter, and the half that a
  /// slow part has already, or null.
  final _tail = Int16List(6);
  Int16List? _slowHalf;

  void add(Uint8List bytes) {
    for (final b in bytes) {
      final low = _half;
      if (low == null) {
        _half = b;
        continue;
      }
      _half = null;
      _samples[_filled++] = muted ? 0 : low | b << 8;
      if (_filled == voicePart) _flush();
    }
  }

  void _flush() {
    _filled = 0;
    final number = _number;
    _number = _number + 1 & 0xffff;
    final first = _slowHalf;
    if (first == null && !_slow()) {
      _tail.setRange(0, 6, _samples, voicePart - 6);
      _pack(_voice, number, _samples);
    } else if (first == null) {
      _slowHalf = _halved();
    } else {
      _slowHalf = null;
      _pack(_slowVoice, number - 1 & 0xffff,
          Int16List.fromList([...first, ..._halved()]));
    }
  }

  /// Every second sample of the part, with what is too high for them taken out.
  Int16List _halved() {
    final x = [..._tail, ..._samples];
    _tail.setRange(0, 6, _samples, voicePart - 6);
    return Int16List.fromList([
      for (var i = 0; i < voicePart; i += 2)
        ((16 * x[i + 3] + 9 * (x[i + 2] + x[i + 4]) - x[i] - x[i + 6]) >> 5)
            .clamp(-32768, 32767)
    ]);
  }

  void _pack(int kind, int number, Int16List samples) {
    final out = ByteData(6 + voicePart ~/ 2)
      ..setUint8(0, kind)
      ..setUint16(1, number)
      ..setInt16(3, _state.last)
      ..setUint8(5, _state.step);
    for (var i = 0; i < voicePart; i += 2) {
      final a = _state.pack(samples[i]), b = _state.pack(samples[i + 1]);
      out.setUint8(6 + i ~/ 2, a | b << 4);
    }
    _send(out.buffer.asUint8List());
  }
}

/// Puts the parts of a voice in their order, a few held back so that one that
/// comes late is still in time.
class VoiceIn {
  /// How many parts are held before the voice starts, and at most.
  static const int held = 4, most = 10;
  final Map<int, Int16List> _parts = {};
  int? _next;
  bool _runs = false;
  Int16List _before = Int16List(voicePart);
  int _missed = 0;

  /// The distance from [b] to [a] of numbers that go round at 65,536.
  static int _after(int a, int b) => ((a - b + 0x8000) & 0xffff) - 0x8000;

  void add(Uint8List part) {
    if (part.length != 6 + voicePart ~/ 2) return;
    final n = ByteData.sublistView(part).getUint16(1), next = _next;
    if (next != null) {
      final far = _after(n, next);
      // Come too late; or so far off that the other phone began again.
      final last = part[0] == _slowVoice ? far + 1 : far;
      if (last < 0 && far > -200) return;
      if (last < 0 || far > 200) reset();
    }
    final samples = _unpacked(part);
    if (part[0] == _slowVoice) {
      // Two parts of 30 ms: between two samples, their middle.
      var last = ByteData.sublistView(part).getInt16(3);
      final whole = Int16List(2 * voicePart);
      for (var i = 0; i < voicePart; i++) {
        whole[2 * i] = (last + samples[i]) ~/ 2;
        last = whole[2 * i + 1] = samples[i];
      }
      // Its first half may come when its turn is over.
      if (next == null || _next == null || _after(n, _next!) >= 0) {
        _parts[n] = Int16List.sublistView(whole, 0, voicePart);
      }
      _parts[n + 1 & 0xffff] = Int16List.sublistView(whole, voicePart);
    } else {
      _parts[n] = samples;
    }
    while (_parts.length > most) {
      _parts.remove(_first);
      _next = _first;
    }
  }

  /// How many parts of 30 ms wait.
  int get waits => _parts.length;

  static Int16List _unpacked(Uint8List part) {
    final data = ByteData.sublistView(part);
    final state =
        _Adpcm(data.getInt16(3), min(data.getUint8(5), _steps.length - 1));
    final out = Int16List(voicePart);
    for (var i = 0; i < voicePart; i += 2) {
      final b = part[6 + i ~/ 2];
      out[i] = state.unpack(b & 15);
      out[i + 1] = state.unpack(b >> 4);
    }
    return out;
  }

  int get _first => _parts.keys.reduce((a, b) => _after(a, b) < 0 ? a : b);

  void reset() {
    _parts.clear();
    _next = null;
    _runs = false;
    _missed = 0;
  }

  /// The next 30 ms to play: silence before the voice starts, and in place of
  /// a part that was lost the one before it, more softly.
  Int16List next() {
    if (!_runs) {
      if (_parts.length < held) return Int16List(voicePart);
      _runs = true;
      _next = _first;
    }
    final n = _next!, part = _parts.remove(n);
    _next = n + 1 & 0xffff;
    if (part == null) {
      if (_parts.isEmpty && ++_missed >= held) {
        // The voice stopped: hold a few parts again when it goes on.
        _runs = false;
        _next = null;
        _missed = 0;
      }
      return _before = Int16List.fromList(
          [for (final s in _before) s ~/ 2]);
    }
    _missed = 0;
    return _before = part;
  }
}

/// Cuts pictures into parts to send.
class PictureOut {
  final void Function(Uint8List part) _send;
  int _number = 0;
  PictureOut(this._send);

  void add(Uint8List jpeg) {
    final count = (jpeg.length + picturePart - 1) ~/ picturePart;
    if (count == 0 || count > 255) return;
    for (var i = 0; i < count; i++) {
      final from = i * picturePart;
      final some = Uint8List.sublistView(
          jpeg, from, min(from + picturePart, jpeg.length));
      _send((BytesBuilder(copy: false)
            ..add([_picture, _number >> 8, _number & 255, i, count])
            ..add(some))
          .toBytes());
    }
    _number = _number + 1 & 0xffff;
  }

  /// Tells the other phone that the camera is off.
  void off() => _send(Uint8List.fromList(const [_noPicture]));
}

/// Joins the parts of the newest picture.
class PictureIn {
  int? _number;
  List<Uint8List?> _parts = const [];

  /// The picture of which [part] is the last to come, or null.
  Uint8List? add(Uint8List part) {
    if (part.length < 6) return null;
    final n = part[1] << 8 | part[2], i = part[3], count = part[4];
    final now = _number;
    if (now == null || VoiceIn._after(n, now) > 0 ||
        VoiceIn._after(n, now) < -200) {
      _number = n;
      _parts = List.filled(count, null);
    } else if (n != now) {
      return null;
    }
    if (i >= _parts.length || count != _parts.length) return null;
    if (_parts[i] != null) return null;
    _parts[i] = Uint8List.sublistView(part, 5);
    if (_parts.contains(null)) return null;
    final out = BytesBuilder(copy: false);
    for (final p in _parts) {
      out.add(p!);
    }
    return out.toBytes();
  }
}

/// The kind of a part, or null for one of no kind known here.
enum CallPart {
  voice,
  picture,
  noPicture;

  static CallPart? of(Uint8List part) => switch (part.firstOrNull) {
        _voice || _slowVoice => voice,
        _picture => picture,
        _noPicture => noPicture,
        _ => null,
      };
}
