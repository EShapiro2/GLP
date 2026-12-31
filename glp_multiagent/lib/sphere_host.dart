/// A Grassroots Sphere App: one agent whose program is that of a sphere, all
/// its contracts compiled together by IVMAT's compiler (IVMAT, Section 8 and
/// Appendix B; programs/vglp/cva/platform/sphere.sh), in place of the
/// Grassroots App's `programs/social/graph/core`.  There is no mini-app, no
/// store and no invitation to a program (Udi, 2026-12-31 07:21 UTC).
///
/// The host is the app's own [SuperAppHost], given the program and the first
/// act; what the program tells the person it tells as terms, which
/// [SphereView] keeps and sphere_screen.dart draws; nothing is drawn by the
/// bridge.
///
/// The person's acts, each a ground term: the first `sphere(Me, Kind, Known,
/// Services)`; then `undertakes`, `presses(Name, Shown, Fields)`,
/// `cancels(Vol)`, `answers(Asked, YesNo)`, `names(Key, Name)`, `open_place`
/// and `close_place`.  What the program tells: `look(Icon, Colours)`,
/// `asks_to_undertake(Texts)`, `place(open)` or `place(closed)`,
/// `no_value(Name, Variable)`, `starts(Key, Name)` and `screens(Screen)`; it
/// tells them again after a restart, on the runtime's `refresh`.
library;

import 'package:flutter/foundation.dart';
import 'package:glp_runtime/multiagent/agent_state_store.dart';
import 'package:glp_runtime/multiagent/glp_network.dart';
import 'package:glp_runtime/runtime/terms.dart' as rt;

import 'isolate_protocol.dart' show runtimeTermOf, screenTermOf;
import 'superapp_host.dart';
import 'ui_runtime/manifest.dart';
import 'ui_runtime/term.dart';

/// The kind of an agent whose person holds the phone, and of a ward's.
const String isPerson = 'is_person', isOperated = 'is_operated';

/// The first act of a sphere's person.
rt.Term sphereFirstAct(
        String me, String kind, List<String> known, List<Service> services) =>
    runtimeTermOf(GStruct('sphere', [
      GAtom(me),
      GAtom(kind),
      GList([for (final k in known) GAtom(k)]),
      GList([
        for (final s in services)
          GStruct(s.kind.name, [GAtom(s.key), GAtom(s.address)]),
      ]),
    ]));

/// The host of the program of a sphere at [program].
SuperAppHost sphereHost({
  required String agentId,
  required String program,
  required String rootSelfGlpPath,
  required GlpNetwork network,
  required String kind,
  List<String> known = const [],
  List<Service> services = const [],
  AgentStateStore? stateStore,
  Application? installedApp,
}) =>
    SuperAppHost(
      agentId: agentId,
      program: program,
      rootSelfGlpPath: rootSelfGlpPath,
      network: network,
      manifest: const Manifest(title: 'Sphere', panels: [], activity: []),
      services: services,
      firstAct: (me) => sphereFirstAct(me, kind, known, services),
      stateStore: stateStore,
      installedApp: installedApp,
    );

/// A word of a phrase: text, or a value shown.
class SphereWord {
  final String? text;
  final GTerm? value;
  const SphereWord.text(this.text) : value = null;
  const SphereWord.value(this.value) : text = null;
}

/// A field of a button: its name, where its value comes from (`met`,
/// `agent`, `created` or `value`), and its type.
typedef SphereField = ({String name, String from, String type});

/// A button that the screen offers.
class SphereButton {
  final String contract, name, title;
  final List<({String name, GTerm value})> shown;
  final List<SphereField> fields;

  /// Whether the act only ends something, where the program says it.
  final bool? ends;
  const SphereButton(
      this.contract, this.name, this.title, this.shown, this.fields,
      [this.ends]);
}

/// An open question: the term that names it, and its words.
typedef SphereQuestion = ({GTerm asked, List<SphereWord> words});

/// A list of the sphere: its contract, its name and its rows.
typedef SphereList = ({
  String contract,
  String name,
  List<List<SphereWord>> rows
});

/// The screen of the program (app.glp.txt, `Screen`).
class SphereScreenTerm {
  final bool undertaken;
  final List<SphereButton> buttons;

  /// The volitions that wait, each as the program wrote it.
  final List<GTerm> waiting;
  final List<GTerm> declined, refused;
  final List<SphereQuestion> questions;
  final Map<String, String> names;
  final List<SphereList> lists;
  final List<String> near, known;
  const SphereScreenTerm({
    this.undertaken = false,
    this.buttons = const [],
    this.waiting = const [],
    this.declined = const [],
    this.refused = const [],
    this.questions = const [],
    this.names = const {},
    this.lists = const [],
    this.near = const [],
    this.known = const [],
  });

  /// Reads `screen(...)`; a part that is not of its form is left out, so that
  /// one the program adds stops nothing.
  factory SphereScreenTerm.of(GStruct s) {
    GTerm at(int i) => i < s.args.length ? s.args[i] : const GList([]);
    return SphereScreenTerm(
      undertaken: textOf(at(0)) == 'yes',
      buttons: [
        for (final b in _items(at(2)))
          if (b case GStruct(functor: 'button', args: [final c, final n, final t, final sh, final fs, ...final more]))
            SphereButton(textOf(c), textOf(n), textOf(t), [
              for (final v in _items(sh))
                if (v case GStruct(functor: 'named', args: [final x, final v]))
                  (name: textOf(x), value: v),
            ], [
              for (final f in _items(fs))
                if (f case GStruct(functor: 'fld', args: [final x, final o, final ty]))
                  (name: textOf(x), from: textOf(o), type: textOf(ty)),
            ], more.isEmpty ? null : textOf(more.first) == 'ends'),
      ],
      waiting: _items(at(3)),
      declined: _items(at(4)),
      refused: _items(at(5)),
      questions: [
        for (final q in _items(at(6)))
          if (q case GStruct(functor: 'open_q', args: [final a, _, final ws]))
            (asked: a, words: _words(ws)),
      ],
      names: {
        for (final n in _items(at(8)))
          if (n case GStruct(functor: 'named', args: [final k, final v]))
            textOf(k): textOf(v),
      },
      lists: [
        for (final l in _items(at(10)))
          if (l case GStruct(functor: 'listed', args: [final c, final n, final rows]))
            (
              contract: textOf(c),
              name: textOf(n),
              rows: [for (final r in _items(rows)) _words(r)]
            ),
      ],
      near: [for (final a in _items(at(11))) textOf(a)],
      known: [for (final a in _items(at(12))) textOf(a)],
    );
  }
}

List<GTerm> _items(GTerm t) => switch (t) {
      GList(:final items) => items,
      _ => const [],
    };

List<SphereWord> _words(GTerm t) => [
      for (final w in _items(t))
        if (w case GStruct(functor: 'word', args: [final c]))
          SphereWord.text(textOf(c))
        else if (w case GStruct(functor: 'shown', args: [final v]))
          SphereWord.value(v),
    ];

/// A constant as its text.
String textOf(GTerm t) => switch (t) {
      GAtom(:final name) => name,
      GString(:final value) => value,
      GInt(:final value) => '$value',
      GReal(:final value) => '$value',
      _ => displayText(t),
    };

/// The text of a contract that the person is asked to undertake.
typedef SphereText = ({String name, List<String> lines});

/// What the program told its person last, for the screen to draw, and the
/// person's acts.
class SphereView extends ChangeNotifier {
  /// The owner's key.
  final String me;

  /// Hands an act of the person to the agent.
  final Future<void> Function(GTerm act) send;
  SphereView({required this.me, required this.send});

  String icon = '', family = '';
  List<SphereText> texts = const [];
  bool? placeOpen;
  SphereScreenTerm? screen;

  /// What the program says it cannot do, until the next act.
  String? notice;

  /// The act that waits for the program's answer, by its key, since when.
  String? busy;
  DateTime? _since;

  /// How long each act took until the screen changed, the newest last.
  final List<({String act, Duration took})> times = [];

  /// A term that the program told the person.
  void handle(GTerm t) {
    switch (t) {
      case GStruct(functor: 'look', args: [final i, final f]):
        icon = textOf(i);
        family = textOf(f);
      case GStruct(functor: 'asks_to_undertake', args: [final ts]):
        texts = [
          for (final x in _items(ts))
            if (x case GStruct(functor: 'text', args: [final n, final ls]))
              (name: textOf(n), lines: [for (final l in _items(ls)) textOf(l)]),
        ];
      case GStruct(functor: 'place', args: [final p]):
        placeOpen = textOf(p) == 'open';
        _answered();
      case GStruct(functor: 'no_value', args: [_, final x]):
        notice = 'There is no value for ${textOf(x)} now.';
        _answered();
      case final GStruct s when s.functor == 'screens' && s.args.length == 1:
        if (s.args.single case final GStruct screen) {
          this.screen = SphereScreenTerm.of(screen);
          _answered();
        }
      default:
        return;
    }
    notifyListeners();
  }

  void _answered() {
    final act = busy, since = _since;
    if (act != null && since != null) {
      times.add((act: act, took: DateTime.now().difference(since)));
      if (times.length > 200) times.removeAt(0);
    }
    busy = null;
    _since = null;
  }

  void _act(String key, GTerm act) {
    notice = null;
    busy = key;
    _since = DateTime.now();
    notifyListeners();
    // An act that changes nothing is answered by no screen: once the agent
    // took it, the button is free again.
    send(act).whenComplete(() {
      if (busy != key) return;
      _answered();
      notifyListeners();
    });
  }

  void undertake() => _act('undertake', const GAtom('undertakes'));

  /// Presses [b] with the values of its fields, in turn.
  void press(SphereButton b, List<GTerm> values) => _act(
      keyOf(b),
      GStruct('presses', [
        GAtom(b.name),
        GList([for (final v in b.shown) v.value]),
        GList(values),
      ]));

  void cancel(GTerm vol) => _act(formatTerm(vol), GStruct('cancels', [vol]));

  void answer(SphereQuestion q, bool yes) => _act(formatTerm(q.asked),
      GStruct('answers', [q.asked, GAtom(yes ? 'yes' : 'no')]));

  void giveName(String key, String name) =>
      _act('names $key', GStruct('names', [GAtom(key), GAtom(name)]));

  void place({required bool open}) =>
      _act('place', GAtom(open ? 'open_place' : 'close_place'));

  /// What the person reads for a value: "you" for the owner, an agent's name,
  /// or the first digits of its key.
  String show(GTerm v) {
    final t = textOf(v);
    if (t == me) return 'you';
    final n = screen?.names[t];
    if (n != null && n.isNotEmpty) return n;
    return isKey(t) ? t.substring(0, 8) : t;
  }

  /// Whether [t] is the key of an agent.
  static bool isKey(String t) => RegExp(r'^[0-9a-f]{64}$').hasMatch(t);

  static String keyOf(SphereButton b) =>
      '${b.name} ${b.shown.map((v) => formatTerm(v.value)).join(' ')}';
}

/// Connects [view] to the program of [host].
SphereView sphereView(SuperAppHost host) {
  final view = SphereView(
      me: host.key, send: (act) => host.act(runtimeTermOf(act)));
  final told = host.onUserOutput;
  host.onUserOutput = (term) {
    told?.call(term);
    view.handle(screenTermOf(term));
  };
  return view;
}
