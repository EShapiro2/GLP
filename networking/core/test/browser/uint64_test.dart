import 'dart:typed_data';

import 'package:grassroots_networking_core/src/platform/uint64.dart';
import 'package:test/test.dart';

/// [writeUint64] and [readUint64] (plan 4 Task 4) write the bytes
/// [ByteData.setUint64] writes and read back what it reads, on the VM and in
/// both browser builds, where dart2js has no 64-bit accessors.  No @TestOn:
/// it runs on the VM with the rest of the suite, and in Chrome with
/// test/browser.
void main() {
  test('round-trips in both byte orders, with the bytes of big-endian', () {
    const values = [0, 1, 255, 4294967295, 4294967296, 9007199254740991];
    for (final value in values) {
      for (final endian in [Endian.big, Endian.little]) {
        final data = ByteData(12);
        writeUint64(data, 2, value, endian);
        expect(readUint64(data, 2, endian), value, reason: '$value $endian');
      }
    }
    final data = ByteData(8);
    writeUint64(data, 0, 4294967298);
    expect(data.buffer.asUint8List(), [0, 0, 0, 1, 0, 0, 0, 2]);
    writeUint64(data, 0, 4294967298, Endian.little);
    expect(data.buffer.asUint8List(), [2, 0, 0, 0, 1, 0, 0, 0]);
  });

  test('a value with the top bit set reads negative, as getUint64 on the VM',
      () {
    final data = ByteData.sublistView(
        Uint8List.fromList([0x80, 0, 0, 0, 0, 0, 0, 1]));
    expect(readUint64(data, 0).isNegative, isTrue);
  });
}
