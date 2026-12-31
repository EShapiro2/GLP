/// A picture in a message or a post.  The contracts say that a message is what a
/// person sends, so the program holds a picture as it holds a text: a message
/// with a picture is the picture as `data:image/jpeg;base64,...` and, on the
/// lines after it, the words that go with it.  What takes a message back takes
/// its picture back too.
///
/// The phone makes the picture small before it sends it, and leaves out what
/// the camera wrote beside it, as the place where it was taken.
library;

import 'dart:convert';
import 'dart:io';
import 'dart:isolate';
import 'dart:typed_data';

import 'package:flutter/material.dart';
import 'package:image/image.dart' as img;
import 'package:image_picker/image_picker.dart';

const String _head = 'data:image/jpeg;base64,';

/// The longest side of a picture, in points, and the most bytes that the phone
/// sends and shows.
const int pictureSide = 960, pictureMost = 80000, pictureShown = 400000;

/// A message with the picture [jpeg] and the words [words].
String messageWith(Uint8List jpeg, String words) =>
    '$_head${base64Encode(jpeg)}${words.isEmpty ? '' : '\n$words'}';

/// The pictures read last, by their messages.
final Map<String, Uint8List> _read = {};

/// The picture of [message], or null if it has none that this phone shows.
Uint8List? pictureOf(String message) {
  if (!message.startsWith(_head)) return null;
  if (_read.remove(message) case final p?) return _read[message] = p;
  final end = message.indexOf('\n');
  final code = message.substring(_head.length, end < 0 ? null : end);
  if (code.length > pictureShown * 4 ~/ 3 + 4) return null;
  try {
    final p = base64Decode(code);
    if (p.length < 4 || p[0] != 0xff || p[1] != 0xd8) return null;
    if (_read.length >= 40) _read.remove(_read.keys.first);
    return _read[message] = p;
  } on FormatException {
    return null;
  }
}

/// The words of [message], without its picture.
String wordsOf(String message) {
  if (!message.startsWith(_head)) return message;
  final end = message.indexOf('\n');
  return end < 0 ? '' : message.substring(end + 1);
}

/// The words of [message] with a sign for its picture, where only text stands.
String lineOf(String message) =>
    message.startsWith(_head) ? '📷 ${wordsOf(message)}'.trimRight() : message;

/// [bytes], a picture of any kind that a phone gives, as a JPEG that is upright,
/// small and has nothing but the picture; or null if it is no picture.
Uint8List? smallPicture(Uint8List bytes) {
  final img.Image? read;
  try {
    read = img.decodeImage(bytes);
  } catch (_) {
    return null;
  }
  if (read == null) return null;
  var p = img.bakeOrientation(read);
  if (p.width > pictureSide || p.height > pictureSide) {
    p = p.width >= p.height
        ? img.copyResize(p,
            width: pictureSide, interpolation: img.Interpolation.average)
        : img.copyResize(p,
            height: pictureSide, interpolation: img.Interpolation.average);
  }
  if (p.hasAlpha || p.numChannels != 3) {
    p = img.compositeImage(
        img.Image(width: p.width, height: p.height)
          ..clear(img.ColorRgb8(255, 255, 255)),
        p);
  }
  Uint8List jpeg(int quality) {
    p.exif = img.ExifData();
    p.iccProfile = null;
    p.textData = null;
    return img.encodeJpg(p, quality: quality);
  }

  for (final q in const [70, 55, 40]) {
    final out = jpeg(q);
    if (out.length <= pictureMost) return out;
  }
  while (p.width > 64) {
    p = img.copyResize(p,
        width: p.width * 3 ~/ 4, interpolation: img.Interpolation.average);
    final out = jpeg(40);
    if (out.length <= pictureMost) return out;
  }
  return jpeg(40);
}

/// Has the person take or choose a picture, and gives it small; null if the
/// person chose none.
Future<Uint8List?> pickPicture({required bool camera}) async {
  final file = await ImagePicker().pickImage(
      source: camera ? ImageSource.camera : ImageSource.gallery,
      maxWidth: pictureSide * 2.0,
      maxHeight: pictureSide * 2.0,
      requestFullMetadata: false);
  if (file == null) return null;
  final bytes = await file.readAsBytes();
  // The copy that the phone made for the app.
  await File(file.path).delete().then((_) {}, onError: (_) {});
  return Isolate.run(() => smallPicture(bytes));
}

/// A picture of a message; a tap shows it large.
class MessagePicture extends StatelessWidget {
  final Uint8List jpeg;

  /// What a screen reader says of it.
  final String label;
  final double height;
  const MessagePicture(this.jpeg,
      {super.key, required this.label, this.height = 220});

  Widget _image(BoxFit fit) => Image.memory(jpeg,
      fit: fit,
      gaplessPlayback: true,
      excludeFromSemantics: true,
      errorBuilder: (_, __, ___) => const Icon(Icons.broken_image_outlined));

  @override
  Widget build(BuildContext context) => MergeSemantics(
        child: Semantics(
          label: label,
          image: true,
          child: InkWell(
            onTap: () => Navigator.of(context).push(MaterialPageRoute<void>(
                builder: (context) => Scaffold(
                    backgroundColor: Colors.black,
                    appBar: AppBar(),
                    body: Center(
                        child: Semantics(
                            label: label,
                            image: true,
                            child: InteractiveViewer(
                                maxScale: 5,
                                child: _image(BoxFit.contain))))))),
            child: ConstrainedBox(
                constraints: BoxConstraints(
                    minWidth: 48, minHeight: 48, maxHeight: height),
                child: ClipRRect(
                    borderRadius: BorderRadius.circular(12),
                    child: _image(BoxFit.contain))),
          ),
        ),
      );
}

/// The button by which the person puts a picture in a message.
class PictureButton extends StatelessWidget {
  /// The words of the app, by their keys.
  final String Function(String key) word;
  final void Function(Uint8List jpeg) onPicture;

  /// Takes or chooses the picture: [pickPicture], but in a test.
  final Future<Uint8List?> Function({required bool camera}) pick;
  const PictureButton(
      {super.key,
      required this.word,
      required this.onPicture,
      this.pick = pickPicture});

  @override
  Widget build(BuildContext context) => IconButton(
        key: const Key('picture'),
        tooltip: word('picture'),
        icon: const Icon(Icons.photo_camera_outlined),
        onPressed: () async {
          final says = ScaffoldMessenger.maybeOf(context);
          final camera = await showModalBottomSheet<bool>(
              context: context,
              builder: (context) => SafeArea(
                      child: Column(mainAxisSize: MainAxisSize.min, children: [
                    ListTile(
                        key: const Key('take picture'),
                        leading: const Icon(Icons.photo_camera_outlined),
                        title: Text(word('take picture')),
                        onTap: () => Navigator.pop(context, true)),
                    ListTile(
                        key: const Key('choose picture'),
                        leading: const Icon(Icons.photo_library_outlined),
                        title: Text(word('choose picture')),
                        onTap: () => Navigator.pop(context, false)),
                  ])));
          if (camera == null) return;
          Uint8List? p;
          try {
            p = await pick(camera: camera);
          } catch (_) {
            // The person gave no leave, or the phone has no camera.
            says?.showSnackBar(SnackBar(content: Text(word('no picture'))));
          }
          if (p != null) onPicture(p);
        },
      );
}
