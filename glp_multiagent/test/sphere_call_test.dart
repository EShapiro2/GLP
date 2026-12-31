/// A call of a Sphere App (lib/sphere_call.dart), between two phones in one
/// test: the ring, the voice, the picture and what is dropped.
library;

import 'dart:convert';
import 'dart:math';
import 'dart:typed_data';

import 'package:flutter/material.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/call_parts.dart';
import 'package:glp_multiagent/sphere_call.dart';
import 'package:glp_multiagent/sphere_host.dart';
import 'package:glp_multiagent/ui_runtime/term.dart';

import 'fixture_term.dart';

final _alice = 'a' * 64, _bob = 'b' * 64, _eve = 'e' * 64;

final _sphere = SphereFile.parse('Name: Childhood\nPages: Friends 🤝\n'
    'Ring: Call, Guardian call\nIn call: In a call\nOn In a call: End call\n');

String _attempt(String from, String act) =>
    "attempt(e('$from', 3, 4), $act('$from', '$_bob'))";

GTerm _screen(String me, {String? asks, String act = 'call', String? with_,
        bool ends = false}) =>
    GStruct('screens', [
      fixtureTerm("screen(yes, [], [${with_ == null ? '' : "button('Calls', "
              "'End call', 'End call', [named('Bob', '$with_')], [])"}], "
          "[${ends ? "vol('end_call', ['$me', '$with_'], 1)" : ''}], "
          "[], [], [${asks == null ? '' : "open_q(${_attempt(asks, act)}, "
              "'$act', [shown('$asks'), word(' is calling you.')])"}], [], "
          "[named('$_alice', 'Alice'), named('$_bob', 'Bob')], [], "
          "[listed('Calls', 'In a call', [${with_ == null ? '' : "[shown('$me'), "
              "word(' is in a call with '), shown('$with_')]"}])])")
    ]);

class _Bell implements Ringer {
  final List<String> log = [];
  @override
  Future<void> ring(String key) async => log.add('ring ${key[0]}');
  @override
  Future<void> silence() async => log.add('silence');
}

/// The channel between the phones: each part goes to the phone of its key.
class _Air {
  final Map<String, _Link> phones = {};
  bool wide = true;
}

class _Link implements LiveLink {
  final _Air air;
  final String me;
  final List<Uint8List> sent = [];
  void Function(String, Uint8List)? to;
  _Link(this.air, this.me) {
    air.phones[me] = this;
  }
  @override
  void sendLive(String key, Uint8List part) {
    sent.add(part);
    air.phones[key]?.to?.call(me, part);
  }

  @override
  set onLiveReceived(void Function(String, Uint8List)? f) => to = f;
  @override
  bool overIp(String key) => air.wide;
}

class _Devices implements CallDevices {
  final List<String> log = [];
  bool microphone = true, lens = true;
  void Function(Uint8List)? heard, seen;
  Int16List Function()? play;
  @override
  Future<bool> start({required heard, required play}) async {
    log.add('start');
    this.play = play;
    if (microphone) this.heard = heard;
    return microphone;
  }

  @override
  Future<void> stop() async {
    log.add('stop');
    heard = seen = play = null;
  }

  @override
  Future<void> loud(bool on) async => log.add('loud $on');
  @override
  Future<bool> camera(void Function(Uint8List)? seen) async {
    log.add('camera ${seen != null}');
    this.seen = lens ? seen : null;
    return lens;
  }
}

class _Phone {
  final String me;
  final bell = _Bell();
  final devices = _Devices();
  final List<String> acts = [];
  final List<Object> errors = [];
  late final _Link link;
  late final SphereView view;
  late final SphereCalls calls;

  /// The person presses the button of an act with the agent of [key].
  Future<void> press(String title, String key) => view.press(
      SphereButton('Calls', title.toLowerCase().replaceAll(' ', '_'), title,
          [(name: 'Bob', value: GAtom(key))], const []),
      const []);
  _Phone(_Air air, this.me) {
    link = _Link(air, me);
    view = SphereView(
        me: me,
        sphere: _sphere,
        send: (act) async => acts.add(formatTerm(act)));
    calls = SphereCalls(view, bell, link, devices, (e, _) => errors.add(e));
  }
}

/// A tone of [parts] parts, as bytes of the microphone.
Uint8List _tone(int parts) => Int16List.fromList([
      for (var i = 0; i < parts * voicePart; i++)
        (9000 * sin(2 * pi * 440 * i / voiceRate)).round()
    ]).buffer.asUint8List();

/// A picture of one point.
final _jpeg = base64Decode(
    'iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mNk+M9QDwADhgGAWjR9awAAAABJRU5ErkJggg==');

void main() {
  test('the phone rings while the question is open, and for a call alone',
      () async {
    final bob = _Phone(_Air(), _bob);
    bob.view.handle(_screen(_bob, asks: _alice, act: 'befriend'));
    await pumpEventQueue();
    expect(bob.bell.log, isEmpty);
    bob.view.handle(_screen(_bob, asks: _alice, act: 'guardian_call'));
    bob.view.handle(_screen(_bob, asks: _alice, act: 'guardian_call'));
    await pumpEventQueue();
    expect(bob.bell.log, ['ring a']);
    bob.view.handle(_screen(_bob));
    await pumpEventQueue();
    expect(bob.bell.log, ['ring a', 'silence']);
    expect(bob.devices.log, isEmpty, reason: 'no call began');
  });

  test('two phones in a call hear each other, and nobody else', () async {
    final air = _Air(), alice = _Phone(air, _alice), bob = _Phone(air, _bob);
    final eve = _Link(air, _eve);
    await alice.press('Call', _bob);
    alice.view.handle(_screen(_alice, with_: _bob));
    bob.view.handle(_screen(_bob, asks: _alice));
    bob.calls.answer(bob.view.screen!.questions.single, true);
    bob.view.handle(_screen(_bob, with_: _alice));
    await pumpEventQueue();
    alice.devices.heard!(_tone(12));
    expect([for (var i = 0; i < 4; i++) bob.devices.play!()].last.reduce(max),
        greaterThan(8000));
    expect(alice.devices.play!().every((s) => s == 0), isTrue);

    // Eve is in no call with Alice.
    VoiceOut((p) => eve.sendLive(_alice, p)).add(_tone(12));
    expect(alice.devices.play!().every((s) => s == 0), isTrue);

    alice.calls.mute(true);
    final before = alice.link.sent.length;
    alice.devices.heard!(_tone(1));
    expect(alice.link.sent.length, before + 1);
    final muted = VoiceIn();
    for (var i = 0; i < VoiceIn.held; i++) {
      alice.devices.heard!(_tone(1));
      muted.add(alice.link.sent.last);
    }
    expect(muted.next().every((s) => s.abs() < 8), isTrue);

    // The call ends on Alice's phone: it sends and plays nothing more.
    final heard = alice.devices.heard!;
    alice.view.handle(_screen(_alice));
    await pumpEventQueue();
    expect(alice.devices.log, ['start', 'stop']);
    expect(alice.calls.inCall, isNull);
    expect(heard, isNotNull);
    PictureOut((p) => eve.sendLive(_alice, p)).add(_jpeg);
    PictureOut((p) => bob.link.sendLive(_alice, p)).add(_jpeg);
    expect(alice.calls.theirs, isNull);
  });

  test('a picture goes only while the camera is on, and not by Bluetooth',
      () async {
    final air = _Air(), alice = _Phone(air, _alice), bob = _Phone(air, _bob);
    await alice.press('Call', _bob);
    alice.view.handle(_screen(_alice, with_: _bob));
    bob.view.handle(_screen(_bob, asks: _alice));
    bob.calls.answer(bob.view.screen!.questions.single, true);
    bob.view.handle(_screen(_bob, with_: _alice));
    await pumpEventQueue();
    expect(alice.devices.seen, isNull, reason: 'the camera begins off');
    await Future<void>.delayed(const Duration(milliseconds: 130));
    alice.calls.setCamera(true);
    await pumpEventQueue();
    final seen = alice.devices.seen!;
    seen(_jpeg);
    seen(_jpeg);
    expect(alice.link.sent, hasLength(1), reason: 'at most eight a second');
    expect(bob.calls.theirs, _jpeg);
    expect(alice.calls.own, _jpeg);
    alice.calls.setCamera(false);
    await pumpEventQueue();
    expect(bob.calls.theirs, isNull);
    await Future<void>.delayed(const Duration(milliseconds: 130));
    final n = alice.link.sent.length;
    seen(_jpeg);
    expect(alice.link.sent, hasLength(n));

    air.wide = false;
    alice.calls.setCamera(true);
    await pumpEventQueue();
    alice.devices.seen!(_jpeg);
    expect(alice.link.sent, hasLength(n));
    expect(alice.calls.own, _jpeg);
    alice.calls.dispose();
    bob.calls.dispose();
  });

  test('the end of a call stops the microphone and the camera at the press',
      () async {
    final air = _Air(), alice = _Phone(air, _alice);
    final waits = _screen(_alice, with_: _bob, ends: true);
    await alice.press('Call', _bob);
    alice.view.handle(_screen(_alice, with_: _bob));
    await pumpEventQueue();
    alice.calls.setCamera(true);
    await pumpEventQueue();
    final heard = alice.devices.heard!, seen = alice.devices.seen!;
    await alice.press('End call', _bob);
    await pumpEventQueue();
    // The program has not said a word yet.
    expect(alice.devices.log, ['start', 'camera true', 'stop']);
    expect(alice.calls.inCall, isNull);
    final sent = alice.link.sent.length;
    heard(_tone(4));
    await Future<void>.delayed(const Duration(milliseconds: 130));
    seen(_jpeg);
    expect(alice.link.sent, hasLength(sent));
    // The other phone is out of reach, and then there again.
    alice.view.handle(waits);
    expect(alice.calls.ending, isTrue);
    alice.view.handle(_screen(_alice, with_: _bob));
    alice.view.handle(waits);
    PictureOut((p) => _Link(air, _bob).sendLive(_alice, p)).add(_jpeg);
    expect(alice.calls.theirs, isNull);
    alice.view.handle(_screen(_alice));
    await pumpEventQueue();
    expect(alice.devices.log, ['start', 'camera true', 'stop']);
    expect((alice.calls.held, alice.calls.ending), (null, false));
    // The next call is one of its own.
    await alice.press('Call', _bob);
    alice.view.handle(_screen(_alice, with_: _bob));
    await pumpEventQueue();
    expect(alice.devices.log.last, 'start');
    // The other ends it, and then no old yes begins one.
    alice.view.handle(_screen(_alice));
    alice.view.handle(_screen(_alice, with_: _bob));
    await pumpEventQueue();
    expect(alice.devices.log.last, 'stop');
    alice.calls.dispose();
  });

  test('a call from before the app started does not start the microphone',
      () async {
    final alice = _Phone(_Air(), _alice);
    alice.view.handle(_screen(_alice, with_: _bob));
    await pumpEventQueue();
    expect(alice.devices.log, isEmpty);
    expect(textOf(alice.calls.held!), _bob);
    alice.calls.resume();
    await pumpEventQueue();
    expect(alice.devices.log, ['start']);
    alice.calls.dispose();
  });

  testWidgets('the page of a ring and of a call, with large letters',
      (tester) async {
    tester.view.physicalSize = const Size(360, 640);
    tester.view.devicePixelRatio = 1;
    addTearDown(tester.view.reset);
    final bob = _Phone(_Air(), _bob);
    bob.devices.microphone = bob.devices.lens = false;
    await tester.pumpWidget(MaterialApp(
        builder: (context, child) => MediaQuery(
            data: MediaQuery.of(context)
                .copyWith(textScaler: const TextScaler.linear(2)),
            child: SphereCallCover(calls: bob.calls, child: child!)),
        home: const Scaffold(body: Text('the app'))));
    final semantics = tester.ensureSemantics();
    expect(find.semantics.byLabel('the app'), findsOne);
    bob.view.handle(_screen(_bob, asks: _alice));
    await tester.pump();
    expect(find.text('Alice is calling you.'), findsOneWidget);
    expect(find.semantics.byLabel('the app'), findsNothing);
    await expectLater(tester, meetsGuideline(labeledTapTargetGuideline));
    await expectLater(tester, meetsGuideline(textContrastGuideline));
    await tester.tap(find.byKey(const Key('call yes')));
    await tester.pump();
    expect(bob.acts.single, startsWith('answers('));
    expect(bob.acts.single, endsWith(', yes)'));

    bob.view.handle(_screen(_bob, with_: _alice));
    await tester.pump();
    await tester.pump();
    expect(find.text('Alice'), findsOneWidget);
    expect(find.textContaining('no microphone'), findsOneWidget);
    await tester.tap(find.byKey(const Key('camera')));
    await tester.pump();
    await tester.pump();
    expect(bob.calls.camera, isFalse);
    await tester.tap(find.byKey(const Key('mute')));
    await tester.tap(find.byKey(const Key('loud')));
    await tester.pump();
    expect(bob.calls.muted && bob.calls.loud, isTrue);
    await expectLater(tester, meetsGuideline(labeledTapTargetGuideline));
    await expectLater(tester, meetsGuideline(androidTapTargetGuideline));
    await tester.tap(find.byKey(const Key('call End call')));
    await tester.pump();
    expect(bob.acts.last, startsWith('presses('));

    bob.view.handle(_screen(_bob));
    await tester.pump();
    expect(find.semantics.byLabel('the app'), findsOne);
    expect(bob.errors, isEmpty);
    semantics.dispose();
    bob.calls.dispose();
  });
}
