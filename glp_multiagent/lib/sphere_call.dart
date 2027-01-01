/// A call of a Sphere App: the phone of the one who is called rings while the
/// question is open, and while the program says that the two are in a call,
/// their phones send each other voice, and the picture of each who turned on
/// the camera.  Nothing of it is kept.
///
/// The program decides who may call and when a call begins and ends.  It shows
/// the question, and the person with whom the owner is in a call in the list
/// that the sphere's file names, `In call: In a call`; the buttons that the file
/// puts on that list, `On In a call: End call`, stand on the page of the call.
/// The parts go by the channel between the two phones ([LiveLink]), and what
/// comes from anyone else, or with no call open, is dropped.
library;

import 'dart:async';
import 'dart:typed_data';

import 'package:flutter/material.dart';

import 'call_parts.dart';
import 'sphere_host.dart';
import 'ui_runtime/term.dart';

/// Makes the phone ring.
abstract interface class Ringer {
  /// Rings for the call of the agent of [key] until [silence].
  Future<void> ring(String key);
  Future<void> silence();
}

/// The live payloads of the networking layer (GNA, Section "Point-to-Point
/// Communication"): each goes once, and may be lost.
abstract interface class LiveLink {
  void sendLive(String key, Uint8List part);
  set onLiveReceived(void Function(String sender, Uint8List part)? f);

  /// Whether the way to the peer is an IP network.  Bluetooth has no room for
  /// pictures, and a payload there is dropped while the one before it waits for
  /// the radio, so a voice goes in half as many parts.
  bool overIp(String key);
}

/// Stands in for the layer's until GNA has the two functions (its Section
/// "Point-to-Point Communication", proposed 2026-12-31): nothing goes and
/// nothing comes.
class NoLiveLink implements LiveLink {
  const NoLiveLink();
  @override
  void sendLive(String key, Uint8List part) {}
  @override
  set onLiveReceived(void Function(String sender, Uint8List part)? f) {}
  @override
  bool overIp(String key) => false;
}

/// The microphone, the speaker and the camera of the phone.
abstract interface class CallDevices {
  /// Starts the microphone, which gives its samples to [heard], and the
  /// speaker, which takes 30 ms from [play] at a time.  False if the person
  /// gave no leave for the microphone: the speaker runs all the same.
  Future<bool> start(
      {required void Function(Uint8List samples) heard,
      required Int16List Function() play});
  Future<void> stop();

  /// Turns the loudspeaker on or off.
  Future<void> loud(bool on);

  /// Turns the camera on, which gives its pictures to [seen], or off.  False if
  /// it does not run.
  Future<bool> camera(void Function(Uint8List jpeg)? seen);
}

/// Follows the program: rings, and carries the call.
///
/// The microphone and the camera run only in a call that the owner asked for
/// or agreed to since the app started, and stop when the owner ends it: at the
/// press, also while the program cannot reach the other phone.  They start
/// again only when the owner presses [resume].
class SphereCalls extends ChangeNotifier {
  final SphereView view;
  final Ringer _ringer;
  final LiveLink _link;
  final CallDevices _devices;
  final void Function(Object error, StackTrace stack) _failed;

  /// The question that rings, or null, and whom the owner is in a call with.
  SphereQuestion? rings;
  GTerm? inCall;

  /// Whom the owner is in a call with by the program, while the microphone and
  /// the camera are off, or null.
  GTerm? held;

  /// Whether the program carries out the owner's end of the call.
  bool ending = false;

  /// The keys of those with whom the owner asked for or agreed to a call.
  final Set<String> _agreed = {};

  /// Whether the other hears the owner, and what else is on.
  bool muted = false, loud = false, camera = false;

  /// Whether the phone gave no microphone, or no camera.
  bool noMicrophone = false, noCamera = false;

  /// The newest picture of the other, and of the owner.
  Uint8List? theirs, own;

  VoiceOut? _voiceOut;
  final _voiceIn = VoiceIn();
  PictureIn _pictureIn = PictureIn();
  PictureOut? _pictureOut;
  final _sincePicture = Stopwatch()..start();
  Timer? _stale;
  DateTime _lastPicture = DateTime(0);
  Future<void> _turn = Future.value();

  SphereCalls(
      this.view, this._ringer, this._link, this._devices, this._failed) {
    _link.onLiveReceived = _received;
    view.addListener(_follow);
    view.onPress = _pressed;
    _follow();
  }

  /// The owner's own act on a call, by its button.
  void _pressed(SphereButton b) {
    final others = [
      for (final v in b.shown)
        if (textOf(v.value) != view.me) textOf(v.value)
    ];
    if (_isEnd(b.title)) {
      _agreed.removeAll(others);
      _follow();
    } else if (view.sphere.rings.any((r) => _plain(r) == _plain(b.title))) {
      _agreed.addAll(others);
    }
  }

  bool _isEnd(String act) => (view.sphere.on[view.sphere.inCall] ?? const [])
      .any((t) => _plain(t) == _plain(act));

  /// The owner answers the call that rings.
  void answer(SphereQuestion q, bool yes) {
    final caller = callerOf(q);
    if (yes && caller != null) _agreed.add(textOf(caller));
    view.answer(q, yes);
  }

  /// The owner turns the microphone on again, in the call that is [held].
  void resume() {
    if (held case final person?) _agreed.add(textOf(person));
    _follow();
  }

  static String _plain(String t) => t.replaceAll('_', ' ').toLowerCase();

  /// The key of the agent who asks [q]: `attempt(e(P, K, A), G)`, P the agent.
  static GTerm? callerOf(SphereQuestion q) => switch (q.asked) {
        GStruct(functor: 'attempt', args: [GStruct(args: [final p, ...]), ...]) =>
          p,
        _ => null,
      };

  void _follow() {
    final s = view.screen;
    if (s == null) return;
    final acts = {for (final r in view.sphere.rings) _plain(r)};
    final q = s.questions.where((q) => acts.contains(_plain(q.act))).firstOrNull;
    String? id(SphereQuestion? q) => q == null ? null : formatTerm(q.asked);
    var changed = false;
    if (id(q) != id(rings)) {
      rings = q;
      changed = true;
      final caller = q == null ? null : callerOf(q);
      _then(() => q == null
          ? _ringer.silence()
          : _ringer.ring(caller == null ? '' : textOf(caller)));
    }
    final list = view.sphere.inCall;
    final row = s.lists
        .where((l) => l.name == list)
        .expand((l) => l.rows)
        .firstOrNull;
    final with_ = row == null ? null : _other(row);
    final key = with_ == null ? null : textOf(with_);
    _agreed.removeWhere((k) => inCall != null && k == textOf(inCall!) && k != key);
    final live = key != null && _agreed.contains(key) ? with_ : null;
    if ((live == null ? null : key) !=
        (inCall == null ? null : textOf(inCall!))) {
      _end();
      if (live != null) _begin(live);
      changed = true;
    }
    final off = live == null ? with_ : null;
    final ends = off != null &&
        (view.busy != null ||
            s.waiting.any((v) =>
                _isEnd(view.titleOf(v) ?? '') ||
                v is GStruct && v.args.isNotEmpty && _isEnd(textOf(v.args[0]))));
    if ((off == null ? null : key) != (held == null ? null : textOf(held!)) ||
        ends != ending) {
      held = off;
      ending = ends;
      changed = true;
    }
    if (changed) notifyListeners();
  }

  GTerm? _other(List<SphereWord> row) => row
      .map((w) => w.value)
      .nonNulls
      .where((v) => textOf(v) != view.me)
      .firstOrNull;

  /// One act of the phone after the other.
  void _then(Future<void> Function() act) =>
      _turn = _turn.then((_) => act()).catchError(_failed);

  void _begin(GTerm person) {
    inCall = person;
    final key = textOf(person);
    muted = loud = camera = noMicrophone = noCamera = false;
    _voiceIn.reset();
    _pictureIn = PictureIn();
    void send(Uint8List part) => _link.sendLive(key, part);
    final out = _voiceOut = 
        VoiceOut(send, slow: () => !_link.overIp(key));
    _pictureOut = PictureOut(send);
    _then(() async {
      if (_voiceOut != out) return;
      final heard = await _devices.start(
          // What comes from the microphone after the end goes nowhere.
          heard: (samples) {
            if (_voiceOut == out) out.add(samples);
          },
          play: _voiceIn.next);
      if (_voiceOut == out && !heard) {
        noMicrophone = true;
        notifyListeners();
      }
    });
    _stale = Timer.periodic(const Duration(seconds: 1), (_) {
      if (theirs != null &&
          DateTime.now().difference(_lastPicture).inSeconds >= 4) {
        theirs = null;
        notifyListeners();
      }
    });
  }

  void _end() {
    if (inCall == null) return;
    inCall = null;
    _voiceOut = null;
    _pictureOut = null;
    theirs = own = null;
    _stale?.cancel();
    _then(_devices.stop);
  }

  void _received(String sender, Uint8List part) {
    final person = inCall;
    if (person == null || sender != textOf(person)) return;
    switch (CallPart.of(part)) {
      case CallPart.voice:
        _voiceIn.add(part);
      case CallPart.picture:
        final whole = _pictureIn.add(part);
        if (whole == null) return;
        theirs = whole;
        _lastPicture = DateTime.now();
        notifyListeners();
      case CallPart.noPicture:
        theirs = null;
        notifyListeners();
      case null:
        return;
    }
  }

  void mute(bool on) {
    muted = on;
    _voiceOut?.muted = on;
    notifyListeners();
  }

  void setLoud(bool on) {
    loud = on;
    _then(() => _devices.loud(on));
    notifyListeners();
  }

  /// The camera is off until the owner turns it on.
  void setCamera(bool on) {
    final out = _pictureOut, person = inCall;
    if (out == null || person == null) return;
    camera = on;
    noCamera = false;
    own = null;
    notifyListeners();
    _then(() async {
      if (_pictureOut != out) return;
      final runs = await _devices.camera(on ? (p) => _seen(out, person, p) : null);
      if (_pictureOut != out) return;
      if (!on) {
        // Three times, since one may be lost.
        for (var i = 0; i < 3; i++) {
          out.off();
        }
      } else if (!runs) {
        camera = false;
        noCamera = true;
        notifyListeners();
      }
    });
  }

  /// At most eight pictures a second, and none after the camera is off.
  void _seen(PictureOut out, GTerm person, Uint8List jpeg) {
    if (_pictureOut != out || !camera) return;
    if (_sincePicture.elapsedMilliseconds < 125) return;
    _sincePicture.reset();
    own = jpeg;
    if (_link.overIp(textOf(person))) out.add(jpeg);
    notifyListeners();
  }

  @override
  void dispose() {
    view.removeListener(_follow);
    view.onPress = null;
    _link.onLiveReceived = null;
    _end();
    if (rings != null) _then(_ringer.silence);
    super.dispose();
  }
}

/// Lays the page of a call over [child] while the phone rings or its person is
/// in a call.
class SphereCallCover extends StatelessWidget {
  final SphereCalls calls;
  final Widget child;
  const SphereCallCover({super.key, required this.calls, required this.child});

  @override
  Widget build(BuildContext context) => ListenableBuilder(
      listenable: Listenable.merge([calls, calls.view]),
      builder: (context, _) {
        final held = calls.ending ? null : calls.held;
        final covered =
            calls.rings != null || calls.inCall != null || held != null;
        return Stack(children: [
          // The page under it is neither read out nor pressed.
          ExcludeSemantics(
              excluding: covered,
              child: ExcludeFocus(excluding: covered, child: child)),
          if (calls.inCall case final person?)
            Positioned.fill(child: _Call(calls: calls, person: person))
          else if (calls.rings case final q?)
            Positioned.fill(child: _Rings(calls: calls, question: q))
          else if (held != null)
            Positioned.fill(child: _Call(calls: calls, person: held)),
        ]);
      });
}

const Color _night = Color(0xFF20243A);

class _Face extends StatelessWidget {
  final String name;
  const _Face(this.name);
  @override
  Widget build(BuildContext context) => CircleAvatar(
      radius: 56,
      backgroundColor: const Color(0xFF4A54D6),
      child: Text(name.characters.firstOrNull?.toUpperCase() ?? '',
          style: const TextStyle(fontSize: 48, color: Colors.white)));
}

/// A round button with its word under it.
class _Round extends StatelessWidget {
  final Key at;
  final IconData icon;
  final String word;
  final Color colour;
  final bool? on;
  final VoidCallback? onPressed;
  const _Round(this.at, this.icon, this.word,
      {this.colour = const Color(0xFF3A4060), this.on, this.onPressed});

  @override
  Widget build(BuildContext context) => MergeSemantics(
        child: Semantics(
          toggled: on,
          child: Column(mainAxisSize: MainAxisSize.min, children: [
            IconButton.filled(
              key: at,
              iconSize: 30,
              padding: const EdgeInsets.all(16),
              style: IconButton.styleFrom(
                  backgroundColor: on == true ? Colors.white : colour,
                  foregroundColor: on == true ? _night : Colors.white),
              icon: Icon(icon),
              onPressed: onPressed,
            ),
            const SizedBox(height: 6),
            Text(word,
                textAlign: TextAlign.center,
                style: const TextStyle(color: Colors.white)),
          ]),
        ),
      );
}

class _Rings extends StatelessWidget {
  final SphereCalls calls;
  final SphereQuestion question;
  const _Rings({required this.calls, required this.question});

  @override
  Widget build(BuildContext context) {
    final view = calls.view, caller = SphereCalls.callerOf(question);
    final free = view.busy == null;
    return Material(
      color: _night,
      child: SafeArea(
        child: Column(children: [
          Expanded(
            child: Center(
              child: SingleChildScrollView(
                child: Column(mainAxisSize: MainAxisSize.min, children: [
                  if (caller != null) _Face(view.show(caller)),
                  const SizedBox(height: 24),
                  Padding(
                    padding: const EdgeInsets.symmetric(horizontal: 24),
                    child: Text(_sentence(view, question.words),
                        textAlign: TextAlign.center,
                        style: const TextStyle(
                            color: Colors.white, fontSize: 24)),
                  ),
                ]),
              ),
            ),
          ),
          Padding(
            padding: const EdgeInsets.all(24),
            child: Wrap(
                alignment: WrapAlignment.spaceEvenly,
                spacing: 72,
                runSpacing: 16,
                children: [
                  _Round(const Key('call no'), Icons.call_end, view.word('no'),
                      colour: const Color(0xFFC62F3B),
                      onPressed:
                          free ? () => calls.answer(question, false) : null),
                  _Round(const Key('call yes'), Icons.call, view.word('yes'),
                      colour: const Color(0xFF1E8E4E),
                      onPressed:
                          free ? () => calls.answer(question, true) : null),
                ]),
          ),
        ]),
      ),
    );
  }

  static String _sentence(SphereView view, List<SphereWord> words) {
    final t = [for (final w in words) w.text ?? view.show(w.value!)].join();
    return t.isEmpty ? t : t[0].toUpperCase() + t.substring(1);
  }
}

class _Call extends StatelessWidget {
  final SphereCalls calls;
  final GTerm person;
  const _Call({required this.calls, required this.person});

  @override
  Widget build(BuildContext context) {
    final view = calls.view, name = view.show(person), id = formatTerm(person);
    final buttons = [
      for (final b in view.screen?.buttons ?? const <SphereButton>[])
        if (view.sphere.tabOf(b.entry) == view.sphere.inCall &&
            b.shown.any((v) => formatTerm(v.value) == id))
          b
    ];
    return Material(
      color: _night,
      child: SafeArea(
        child: Column(children: [
          Padding(
              padding: const EdgeInsets.all(16),
              child: Text(name,
                  style: const TextStyle(color: Colors.white, fontSize: 24))),
          Expanded(
            child: Stack(children: [
              Center(
                  child: calls.theirs == null
                      ? _Face(name)
                      : Image.memory(calls.theirs!,
                          key: const Key('their picture'),
                          gaplessPlayback: true,
                          semanticLabel: name,
                          fit: BoxFit.contain,
                          width: double.infinity,
                          height: double.infinity)),
              if (calls.noMicrophone || calls.noCamera)
                Align(
                    alignment: Alignment.topCenter,
                    child: SingleChildScrollView(
                        child: Container(
                            color: _night,
                            padding: const EdgeInsets.all(8),
                            child: Text(
                                view.word(calls.noMicrophone
                                    ? 'no microphone'
                                    : 'no camera'),
                                textAlign: TextAlign.center,
                                style:
                                    const TextStyle(color: Colors.white))))),
              if (calls.own != null)
                PositionedDirectional(
                    end: 12,
                    bottom: 12,
                    child: Image.memory(calls.own!,
                        key: const Key('own picture'),
                        gaplessPlayback: true,
                        semanticLabel: view.word('you'),
                        width: 96)),
            ]),
          ),
          Padding(
            padding: const EdgeInsets.fromLTRB(12, 12, 12, 24),
            child: Wrap(
                alignment: WrapAlignment.spaceEvenly,
                spacing: 20,
                runSpacing: 16,
                children: [
                  if (calls.inCall == null)
                    _Round(const Key('resume'), Icons.call, view.word('call'),
                        colour: const Color(0xFF1E8E4E),
                        onPressed: calls.resume)
                  else ...[
                  _Round(
                      const Key('mute'),
                      calls.muted ? Icons.mic_off : Icons.mic,
                      view.word('mute'),
                      on: calls.muted,
                      onPressed: () => calls.mute(!calls.muted)),
                  _Round(const Key('loud'), Icons.volume_up, view.word('loud'),
                      on: calls.loud,
                      onPressed: () => calls.setLoud(!calls.loud)),
                  _Round(
                      const Key('camera'),
                      calls.camera ? Icons.videocam : Icons.videocam_off,
                      view.word('camera'),
                      on: calls.camera,
                      onPressed: () => calls.setCamera(!calls.camera)),
                  ],
                  for (final b in buttons)
                    _Round(Key('call ${b.title}'), Icons.call_end, b.title,
                        colour: const Color(0xFFC62F3B),
                        onPressed: view.busy != null
                            ? null
                            : () => view.press(b, const [])),
                ]),
          ),
        ]),
      ),
    );
  }
}
