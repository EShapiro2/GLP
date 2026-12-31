/// The microphone, the speaker and the camera of the phone in a call
/// (sphere_call.dart).  Nothing is recorded: the samples and the pictures go to
/// the call and are kept nowhere.
library;

import 'dart:async';
import 'dart:io';
import 'dart:isolate';
import 'dart:typed_data';

import 'package:camera/camera.dart';
import 'package:flutter_soloud/flutter_soloud.dart';
import 'package:record/record.dart';
import 'package:wakelock_plus/wakelock_plus.dart';

import 'call_parts.dart';
import 'call_picture.dart';
import 'sphere_call.dart';

class PhoneCallDevices implements CallDevices {
  /// Hears of a fault while the call goes on.
  final void Function(Object error, StackTrace stack) _failed;
  PhoneCallDevices(this._failed);

  final _recorder = AudioRecorder();
  StreamSubscription<Uint8List>? _samples;
  void Function(Uint8List)? _heard;
  CameraController? _camera;
  Timer? _speaking;
  bool _busy = false;

  @override
  Future<bool> start(
      {required void Function(Uint8List samples) heard,
      required Int16List Function() play}) async {
    // A phone that sleeps gives its microphone to no app.
    await WakelockPlus.enable();
    await _speak(play);
    _heard = heard;
    if (!await _recorder.hasPermission()) return false;
    await _listen(loud: false);
    return true;
  }

  /// The speaker plays as a call does, so that the phone takes what it plays out
  /// of what the microphone hears.
  Future<void> _speak(Int16List Function() play) async {
    final speaker = SoLoud.instance;
    await speaker.init(
        sampleRate: voiceRate,
        bufferSize: 320,
        channels: Channels.mono,
        lowLatency: false,
        androidAAudioAttributes: AndroidAAudioAttributes.voiceCommunication);
    final voice = speaker.setBufferStream(
        bufferingType: BufferingType.released,
        bufferingTimeNeeds: .06,
        sampleRate: voiceRate,
        channels: Channels.mono,
        format: BufferType.s16le);
    var given = 0;
    void fill(Timer? _) {
      try {
        // About three parts wait in the speaker, 90 ms.
        final played = speaker.getStreamTimeConsumed(voice).inMilliseconds;
        while (given * 30 - played < 90) {
          speaker.addAudioDataStream(voice, play().buffer.asUint8List());
          given++;
        }
      } catch (e, s) {
        _speaking?.cancel();
        _failed(e, s);
      }
    }

    fill(null);
    speaker.play(voice);
    _speaking = Timer.periodic(const Duration(milliseconds: 15), fill);
  }

  Future<void> _listen({required bool loud}) async {
    await _samples?.cancel();
    _samples = null;
    if (await _recorder.isRecording()) await _recorder.stop();
    final samples = await _recorder.startStream(RecordConfig(
      encoder: AudioEncoder.pcm16bits,
      sampleRate: voiceRate,
      numChannels: 1,
      echoCancel: true,
      noiseSuppress: true,
      autoGain: true,
      // A call of the phone itself stops the microphone, and after it the
      // microphone goes on.
      audioInterruption: AudioInterruptionMode.pauseResume,
      androidConfig: AndroidRecordConfig(
          audioSource: AndroidAudioSource.voiceCommunication,
          audioManagerMode: AudioManagerMode.modeInCommunication,
          speakerphone: loud),
      iosConfig: IosRecordConfig(categoryOptions: [
        if (loud) IosAudioCategoryOption.defaultToSpeaker,
        IosAudioCategoryOption.allowBluetooth,
      ]),
    ));
    _samples = samples.listen((s) => _heard?.call(s), onError: _failed);
  }

  @override
  Future<void> loud(bool on) async {
    if (_samples != null) await _listen(loud: on);
  }

  @override
  Future<bool> camera(void Function(Uint8List jpeg)? seen) async {
    final before = _camera;
    _camera = null;
    if (before != null) await before.dispose();
    if (seen == null) return true;
    final CameraController c;
    try {
      final all = await availableCameras();
      if (all.isEmpty) return false;
      final one = all.firstWhere(
          (d) => d.lensDirection == CameraLensDirection.front,
          orElse: () => all.first);
      c = CameraController(one, ResolutionPreset.low,
          enableAudio: false,
          imageFormatGroup: Platform.isIOS
              ? ImageFormatGroup.bgra8888
              : ImageFormatGroup.yuv420);
      await c.initialize();
    } on CameraException {
      // The person gave no leave, or another app has the camera.
      return false;
    }
    _camera = c;
    final since = Stopwatch()..start();
    await c.startImageStream((picture) {
      if (_busy || _camera != c || since.elapsedMilliseconds < 125) return;
      since.reset();
      _busy = true;
      _small(picture, Platform.isIOS ? 0 : c.description.sensorOrientation)
          .then((jpeg) {
        if (_camera == c) seen(jpeg);
      }, onError: _failed).whenComplete(() => _busy = false);
    });
    return true;
  }

  static Future<Uint8List> _small(CameraImage p, int turn) {
    final raw = (
      yuv: p.planes.length > 1,
      width: p.width,
      height: p.height,
      planes: [
        for (final q in p.planes)
          (bytes: q.bytes, row: q.bytesPerRow, pixel: q.bytesPerPixel ?? 1)
      ],
      turn: turn,
    );
    return Isolate.run(() => callPicture(raw));
  }

  @override
  Future<void> stop() async {
    _heard = null;
    _speaking?.cancel();
    await camera(null);
    await _samples?.cancel();
    _samples = null;
    await _recorder.stop();
    await SoLoud.instance.deinitAsync();
    await WakelockPlus.disable();
  }
}
