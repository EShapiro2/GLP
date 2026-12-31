/// A picture in a message (lib/message_picture.dart): small, upright, with
/// nothing beside it, sent and shown on the screen.
library;

import 'dart:convert';
import 'dart:math';
import 'dart:typed_data';

import 'package:flutter/material.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/message_picture.dart';
import 'package:glp_multiagent/sphere_host.dart';
import 'package:glp_multiagent/sphere_screen.dart';
import 'package:glp_multiagent/ui_runtime/term.dart';
import 'package:image/image.dart' as img;

import 'fixture_term.dart';

final _me = 'a' * 64, _bob = 'b' * 64;

/// A picture of much detail, red on the left and blue on the right.
img.Image _scene(int w, int h, {int channels = 3}) {
  final r = Random(1), p = img.Image(width: w, height: h, numChannels: channels);
  for (final c in p) {
    final n = r.nextInt(120);
    c.x < w / 2 ? c.setRgba(255 - n, n, n, 255) : c.setRgba(n, n, 255 - n, 255);
  }
  return p;
}

GTerm _screen({String? message, String? asks}) {
  GStruct of(String t) => GStruct('shown', [GAtom(t)]);
  const word = 'word';
  GStruct w(String t) => GStruct(word, [GString(t)]);
  final s = fixtureTerm("screen(yes, [], [button('Groups', 'Send', 'Send', "
      "[named('Bob', '$_bob')], [fld(message, value, message)])], [], [], [], "
      "[], [], [named('$_bob', 'Bob')], [], [listed('Friends', 'Friends', "
      "[[shown('$_me'), word(' and '), shown('$_bob'), "
      "word(' are friends')]])])") as GStruct;
  final args = [...s.args];
  if (message != null) {
    args[10] = GList([
      ...(args[10] as GList).items,
      GStruct('listed', [
        const GString('Groups'),
        const GString('Messages'),
        GList([
          GList([
            of(_me), w('has the message'), of(message), w('from'), of(_bob) //
          ])
        ])
      ])
    ]);
  }
  if (asks != null) {
    args[6] = GList([
      GStruct('open_q', [
        const GAtom('q'),
        const GAtom('post'),
        GList([of(_bob), w(' wants to post '), of(asks)])
      ])
    ]);
  }
  return GStruct('screens', [GStruct('screen', args)]);
}

void main() {
  test('a picture is small, upright and without the place where it was taken',
      () {
    final p = _scene(2400, 1200);
    p.exif.imageIfd.orientation = 6;
    p.exif.imageIfd.make = 'Secretphone';
    p.exif.gpsIfd.gpsLatitude = 31.5;
    p.exif.gpsIfd.gpsLongitude = 34.75;
    final full = img.encodeJpg(p);
    expect(img.decodeJpgExif(full)!.gpsIfd.gpsLatitude, isNotNull,
        reason: 'the camera wrote it');
    final small = smallPicture(full)!;
    expect(small.length, lessThanOrEqualTo(pictureMost));
    final q = img.decodeJpg(small)!;
    // Turned to the right, the red left side is on top.
    expect(q.height, greaterThan(q.width));
    expect(max(q.width, q.height), lessThanOrEqualTo(pictureSide));
    final top = q.getPixel(q.width ~/ 2, q.height ~/ 8);
    expect(top.r, greaterThan(top.b));
    expect(img.decodeJpgExif(small)?.isEmpty ?? true, isTrue);
    expect(latin1.decode(small), isNot(contains('Secretphone')));
    expect(latin1.decode(small), isNot(contains('Exif')));
  });

  test('a picture with clear parts is on white; what is no picture is none',
      () {
    final p = img.Image(width: 40, height: 40, numChannels: 4)
      ..clear(img.ColorRgba8(0, 0, 0, 0));
    final q = img.decodeJpg(smallPicture(img.encodePng(p))!)!;
    expect(q.getPixel(20, 20).r, greaterThan(250));
    expect(smallPicture(utf8.encode('no picture at all')), isNull);
    expect(smallPicture(Uint8List(0)), isNull);
  });

  test('a message holds its picture and its words', () {
    final jpeg = smallPicture(img.encodeJpg(_scene(200, 100)))!;
    final m = messageWith(jpeg, 'My cat\nand me');
    expect(pictureOf(m), jpeg);
    expect(wordsOf(m), 'My cat\nand me');
    expect(lineOf(m), '📷 My cat\nand me');
    expect(wordsOf(messageWith(jpeg, '')), '');
    expect(pictureOf('hello'), isNull);
    expect((wordsOf('hello'), lineOf('hello')), ('hello', 'hello'));
    // Nothing but a JPEG of a size that a phone sends is shown.
    const head = 'data:image/jpeg;base64,';
    for (final no in [
      '$head!!',
      head,
      '$head${base64Encode(img.encodePng(_scene(10, 10)))}',
      '$head${base64Encode(Uint8List(pictureShown + 10)..[0] = 0xff..[1] = 0xd8)}',
      'data:image/svg+xml;base64,${base64Encode(jpeg)}',
    ]) {
      expect(pictureOf(no), isNull);
      expect(lineOf(no).length < 40 || !no.startsWith(head), isTrue);
    }
  });

  testWidgets('a picture is taken, sent, shown and asked about', (t) async {
    final sent = <GTerm>[];
    final jpeg = smallPicture(img.encodeJpg(_scene(200, 100)))!;
    final asked = <bool>[];
    var fails = true;
    final v = SphereView(
        me: _me,
        send: (act) async => sent.add(act),
        pickPicture: ({required camera}) async {
          asked.add(camera);
          if (fails) throw StateError('no leave');
          return jpeg;
        });
    final sphere = SphereFile.parse('Name: Childhood\nPages: Friends 🤝\n');
    v.handle(_screen());
    await t.pumpWidget(MaterialApp(home: SphereSurface(view: v, sphere: sphere)));
    await t.tap(find.widgetWithText(ListTile, 'Bob'));
    await t.pumpAndSettle();
    Future<void> pick(String way) async {
      await t.tap(find.byKey(const Key('picture')));
      await t.pumpAndSettle();
      await t.tap(find.byKey(Key(way)));
      await t.pumpAndSettle();
    }

    await pick('take picture');
    expect(find.text('The phone gave no picture.'), findsOneWidget);
    await t.pump(const Duration(seconds: 5));
    await t.pumpAndSettle();
    fails = false;
    await pick('choose picture');
    expect(asked, [true, false]);
    expect(find.byType(MessagePicture), findsOneWidget);
    await t.tap(find.byKey(const Key('no picture')));
    await t.pumpAndSettle();
    expect(find.byType(MessagePicture), findsNothing);
    await pick('take picture');
    await t.enterText(find.byKey(const Key('field Send')), 'My cat');
    await t.pumpAndSettle();
    await expectLater(t, meetsGuideline(labeledTapTargetGuideline));
    await t.tap(find.widgetWithText(FilledButton, 'Send'));
    await t.pumpAndSettle();
    final act = sent.single as GStruct;
    expect(textOf((act.args[2] as GList).items.single),
        messageWith(jpeg, 'My cat'));
    expect(find.byType(MessagePicture), findsNothing);

    v.handle(_screen(message: messageWith(jpeg, 'My dog')));
    await t.pumpAndSettle();
    expect(find.byType(MessagePicture), findsOneWidget);
    expect(find.text('My dog'), findsOneWidget);
    await t.tap(find.byType(MessagePicture));
    await t.pumpAndSettle();
    expect(find.byType(InteractiveViewer), findsOneWidget);
    await t.pageBack();
    await t.pumpAndSettle();

    v.handle(_screen(asks: messageWith(jpeg, 'My bird')));
    await t.pumpAndSettle();
    await t.tap(find.byKey(const Key('back')));
    await t.pumpAndSettle();
    expect(find.text('Bob wants to post 📷 My bird'), findsOneWidget);
    expect(find.byType(MessagePicture), findsOneWidget);
    expect(find.textContaining('base64'), findsNothing);
  });
}
