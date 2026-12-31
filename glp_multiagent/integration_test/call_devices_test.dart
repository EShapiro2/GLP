/// The microphone, the speaker, the camera and the ring of a call on an Android
/// emulator (.github/workflows/call-try.yml): what the phone gives in some
/// seconds, not how it sounds.
library;

import 'dart:io';
import 'dart:math';
import 'dart:typed_data';

import 'package:flutter/material.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/call_devices.dart';
import 'package:glp_multiagent/call_parts.dart';
import 'package:glp_multiagent/sphere_host.dart';
import 'package:glp_multiagent/sphere_notices.dart';
import 'package:image/image.dart' as img;
import 'package:integration_test/integration_test.dart';

void main() {
  IntegrationTestWidgetsFlutterBinding.ensureInitialized();

  testWidgets('the phone gives voice and pictures, and takes a voice',
      (t) async {
    await t.pumpWidget(const ColoredBox(color: Colors.white));
    final errors = <Object>[];
    final devices = PhoneCallDevices((e, _) => errors.add(e));
    var bytes = 0, played = 0;
    final pictures = <Uint8List>[];
    Int16List play() => Int16List.fromList([
          for (var i = 0, n = played++ * voicePart; i < voicePart; i++)
            (8000 * sin(2 * pi * 440 * (n + i) / voiceRate)).round()
        ]);
    for (var turn = 1; turn <= 2; turn++) {
      bytes = played = 0;
      pictures.clear();
      final microphone =
          await devices.start(heard: (s) => bytes += s.length, play: play);
      expect(microphone, isTrue);
      final camera = await devices.camera(pictures.add);
      await Future<void>.delayed(const Duration(seconds: 5));
      await devices.loud(true);
      await Future<void>.delayed(const Duration(seconds: 5));
      final p = pictures.isEmpty ? null : img.decodeJpg(pictures.last);
      debugPrint('CALLTRY turn $turn: heard ${bytes / 2 / voiceRate} s, '
          'played ${played * voicePart / voiceRate} s, camera $camera, '
          '${pictures.length} pictures, ${p?.width} x ${p?.height}, '
          '${pictures.lastOrNull?.length} bytes, errors $errors');
      await devices.stop();
      final heard = bytes;
      final last = pictures.length;
      expect(heard / 2 / voiceRate, inInclusiveRange(7, 12));
      expect(played * voicePart / voiceRate, inInclusiveRange(9, 12));
      expect(camera, isTrue);
      expect(pictures.length, inInclusiveRange(10, 85));
      expect(p!.width, 240);
      expect(errors, isEmpty);
      await Future<void>.delayed(const Duration(seconds: 1));
      expect((bytes, pictures.length), (heard, last),
          reason: 'nothing comes once the call ended');
    }
  });

  testWidgets('the phone rings until the ring is taken away', (t) async {
    final notices =
        SphereNotices(const SphereFile(name: 'Childhood'), (_) {});
    await notices.start();
    await notices.ring('a' * 64);
    await notices.sound('a' * 64);
    debugPrint('CALLTRY rings');
    // run.sh looks at the phone.
    await Future<void>.delayed(const Duration(seconds: 12));
    await notices.silence();
    debugPrint('CALLTRY silent');
    await Future<void>.delayed(const Duration(seconds: 12));
  }, skip: !Platform.isAndroid);
}
