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
/// `cancels(Vol)`, `answers(Asked, YesNo)`, `open_place`, `close_place`, and `chooses(Key)`, by which the holder of a new phone
/// chooses the person who creates its agent.  What the program tells:
/// `me(Key, Kind)`, `look(Icon, Colours)`, `asks_to_undertake(Texts)`,
/// `place(open)` or `place(closed)`, `chose(Key)`,
/// `web_pages(Sites)`, `names(Names)`, each `named(Key, Name)` or `by_card(Key, Name)`,
/// `other_contracts(Keys)`, `no_value(Name, Variable)`, `starts(Key, Name)` and `screens(Screen)`; it
/// tells them again after a restart, on the runtime's `refresh`
/// (programs/vglp/cva/platform/sphere.glp.txt).
library;

import 'dart:convert' show utf8;
import 'dart:math' show asin, atan2, cos, min, pi, pow, sin, sqrt;

import 'package:crypto/crypto.dart' show sha256;
import 'package:flutter/foundation.dart';
import 'package:glp_runtime/multiagent/agent_state_store.dart';
import 'package:glp_runtime/multiagent/glp_network.dart';
import 'package:glp_runtime/multiagent/stored_program.dart';
import 'package:glp_runtime/runtime/terms.dart' as rt;

import 'chess_board.dart' show ChessPosition;
import 'helpline.dart' show Helpline;
import 'isolate_protocol.dart' show runtimeTermOf, screenTermOf;
import 'message_picture.dart' as pictures;
import 'message_picture.dart' show lineOf;
import 'phone_clock.dart' show dayTimeText;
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

/// The host of the program of a sphere at [program], which runs [compiled],
/// the same program compiled at the build of the app, where it is given (IGLP,
/// Implementation Notes, "Boot").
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
  StoredProgram? compiled,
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
      compiled: compiled,
    );

/// A word of a phrase: text, or a value shown.
class SphereWord {
  final String? _text;
  final GTerm? value;

  /// The minute since 1970 that the word is.
  final int? minute;
  const SphereWord.text(this._text)
      : value = null,
        minute = null;
  const SphereWord.value(this.value)
      : _text = null,
        minute = null;
  const SphereWord.minute(this.minute)
      : _text = null,
        value = null;

  /// The word as a text, a minute by the clock of the phone; null for a value.
  String? get text => minute == null ? _text : minuteOf(minute!);
}

/// A field of a button: its name, where its value comes from (`met`,
/// `agent`, `created`, `new_phone` or `value`), and its type.
typedef SphereField = ({String name, String from, String type});

/// A motion that a field for an act of an organisation offers: the functor of
/// its term, its words, each a text or the place of an argument, counted from
/// one, with its kind ([_kindText]) or empty, and a field for each argument (IVMAT, Appendix B, "Motions").
typedef SphereMotion = ({
  String name,
  List<({String? text, int hole, String kind})> words,
  List<SphereField> fields
});

/// The hash by which a motion names an agent: SHA-256 of the text of its key,
/// in hexadecimal, as the program's `hash_of`.
String hashOfKey(String key) => '${sha256.convert(utf8.encode(key))}';

/// The term of [m] with [values], in which the hash of an agent stands for the
/// agent, as the program's `motion_term`.
GTerm motionTerm(SphereMotion m, List<GTerm> values) => GStruct(m.name, [
      for (final (i, v) in values.indexed)
        m.fields[i].from == 'agent' ? GAtom(hashOfKey(textOf(v))) : v
    ]);

/// The bylaws of an organisation with [purpose] in which any officer decides
/// each act: the purpose and 16 entries (GO, organisation.glp).
GTerm officerBylaws(String purpose) => GStruct('bylaws', [
      GAtom(purpose),
      const GStruct('rule', [GAtom('other'), GAtom('officer'), GAtom('any')]),
      for (var i = 1; i < 16; i++) const GAtom('none'),
    ]);

/// The hours between two times of day, in minutes, by the clock of the phone,
/// as the program has them, in minutes of the day in UTC; and back.
GTerm hoursTerm(int from, int to, {Duration? zone}) => GStruct('hours', [
      for (final t in [from, to]) GInt((t - _zone(zone)) % (24 * 60)),
    ]);
(int, int)? hoursOf(GTerm t, {Duration? zone}) => switch (t) {
      GStruct(
        functor: 'hours',
        args: [GInt(value: final f), GInt(value: final u)]
      ) =>
        ((f + _zone(zone)) % (24 * 60), (u + _zone(zone)) % (24 * 60)),
      _ => null,
    };
int _zone(Duration? z) => (z ?? DateTime.now().timeZoneOffset).inMinutes;

/// The number of the day of [d], from 1970-01-01, as the program counts dates.
int dayNumber(DateTime d) =>
    DateTime.utc(d.year, d.month, d.day).millisecondsSinceEpoch ~/ 86400000;

/// A button that the screen offers.
class SphereButton {
  final String contract, name, title;
  final List<({String name, GTerm value})> shown;
  final List<SphereField> fields;

  /// The heading of its line in the contract, or an empty text.
  final String heading;
  SphereButton(this.contract, this.name, this.title, this.shown, this.fields,
      [this.heading = '']);

  /// What the lines of the pages call it: its title, or the name of its act
  /// where several acts have the title, as Create of a child and of a group.
  late String entry = title;
}

/// An open question: the term that names it, its words, and the name of the act
/// that it is on.
typedef SphereQuestion = ({GTerm asked, String act, List<SphereWord> words});

/// A list of the sphere: its contract, its name and its rows, and for each row
/// of a phrase the minute since which the agent has the fact.
typedef SphereList = ({
  String contract,
  String name,
  List<List<SphereWord>> rows,
  List<int?> since
});

/// The minute at the end of [row], where it is a phrase, which starts with a
/// value: the program tells it beside the words.  In the row of an act it is
/// that of the act, and is of the words.
int? _sinceOf(List<SphereWord> row) =>
    row.length > 2 && row.first.text == null && row[row.length - 2].text == ' '
        ? row.last.minute
        : null;

SphereList _listOf(String contract, String name, List<List<SphereWord>> rows) {
  final since = [for (final r in rows) _sinceOf(r)];
  return (
    contract: contract,
    name: name,
    rows: [
      for (final (i, r) in rows.indexed)
        since[i] == null ? r : r.sublist(0, r.length - 2)
    ],
    since: since,
  );
}

/// The screen of the program (app.glp.txt, `Screen`).
class SphereScreenTerm {
  final bool undertaken;
  final List<SphereButton> buttons;

  /// The volitions that wait, each as the program wrote it.
  final List<GTerm> waiting;
  final List<GTerm> declined, refused;
  final List<SphereQuestion> questions;

  /// The motions that a field may take, and those that the state has.
  final List<SphereMotion> motions;
  final List<GStruct> standing;
  final Map<String, String> names;
  final List<SphereList> lists;

  /// The keys that a field may take: of the phones near, of the agents in the
  /// state, and of the new phones whose holder chose the owner.
  final List<String> near, known, newPhones;

  /// Whether the state says that its agent is a child.
  final bool isChild;

  /// The place where the state says that its agent is, or null.
  final GStruct? here;
  const SphereScreenTerm({
    this.isChild = false,
    this.here,
    this.undertaken = false,
    this.buttons = const [],
    this.waiting = const [],
    this.declined = const [],
    this.refused = const [],
    this.questions = const [],
    this.motions = const [],
    this.standing = const [],
    this.names = const {},
    this.lists = const [],
    this.near = const [],
    this.known = const [],
    this.newPhones = const [],
  });

  /// Reads `screen(...)`; a part that is not of its form is left out, so that
  /// one the program adds stops nothing.
  factory SphereScreenTerm.of(GStruct s) {
    GTerm at(int i) => i < s.args.length ? s.args[i] : const GList([]);
    final menus = switch (at(11)) {
      GStruct(functor: 'menus', args: final a) => [
          for (final m in a) [for (final k in _items(m)) textOf(k)]
        ],
      _ => const <List<String>>[],
    };
    List<String> menu(int i) => i < menus.length ? menus[i] : const [];
    final motions = [
      for (final m in _items(at(7)))
        if (m
            case GStruct(
              functor: 'motion',
              args: [final n, final ws, final fs]
            ))
          _motion(textOf(n), _items(ws), _items(fs)),
    ];
    final standing = <String, GStruct>{};
    void find(GTerm t) {
      switch (t) {
        case GList(:final items):
          items.forEach(find);
        case GStruct(:final functor, :final args):
          if (motions.any(
              (m) => m.name == functor && m.fields.length == args.length)) {
            standing[formatTerm(t)] = t;
          } else {
            args.forEach(find);
          }
        default:
      }
    }

    if (motions.isNotEmpty) find(at(1));
    return SphereScreenTerm(
      isChild: _items(at(1)).any((r) =>
          r is GStruct &&
          r.functor == 'rel' &&
          textOf(r.args.first) == 'child' &&
          _items(r.args.last).isNotEmpty),
      here: [
        for (final r in _items(at(1)))
          if (r case GStruct(functor: 'rel', args: [final p, final rows])
              when textOf(p) == 'is_at')
            for (final row in _items(rows))
              if (_items(row).firstOrNull case final GStruct place
                  when place.functor == 'place')
                place
      ].firstOrNull,
      undertaken: textOf(at(0)) == 'yes',
      buttons: [
        for (final b in _items(at(2)))
          if (b
              case GStruct(
                functor: 'button',
                args: [
                  final c,
                  final n,
                  final t,
                  final sh,
                  final fs,
                  ...final more
                ]
              ))
            SphereButton(
                textOf(c),
                textOf(n),
                textOf(t),
                [
                  for (final v in _items(sh))
                    if (v
                        case GStruct(
                          functor: 'named',
                          args: [final x, final v]
                        ))
                      (name: textOf(x), value: v),
                ],
                [
                  for (final f in _items(fs))
                    if (_field(f) case final f?) f,
                ],
                more.isEmpty ? '' : textOf(more.first)),
      ],
      waiting: _items(at(3)),
      declined: _items(at(4)),
      refused: _items(at(5)),
      questions: [
        for (final q in _items(at(6)))
          if (q
              case GStruct(
                functor: 'open_q',
                args: [final a, final n, final ws]
              ))
            (asked: a, act: textOf(n), words: _words(ws)),
      ],
      motions: motions,
      standing: [...standing.values],
      names: {
        for (final n in _items(at(8)))
          if (n case GStruct(functor: 'named', args: [final k, final v]))
            textOf(k): textOf(v),
      },
      lists: [
        for (final l in _items(at(10)))
          if (l
              case GStruct(
                functor: 'listed',
                args: [final c, final n, final rows]
              ))
            _listOf(textOf(c), textOf(n),
                [for (final r in _items(rows)) _words(r)]),
      ],
      near: menu(0),
      known: menu(1),
      newPhones: menu(2),
    );
  }
}

SphereField? _field(GTerm f) => switch (f) {
      GStruct(functor: 'fld', args: [final x, final o, final ty]) => (
          name: textOf(x),
          from: textOf(o),
          type: textOf(x) == 'bylaws' ? 'bylaws' : textOf(ty)
        ),
      _ => null,
    };

/// A motion of the menu.  The type of an argument that stands after the word
/// "bylaws" is bylaws, which the contract's schema calls a text.
SphereMotion _motion(String name, List<GTerm> words, List<GTerm> fields) {
  final ws = [
    for (final w in words)
      if (w case GStruct(functor: 'word', args: [final c]))
        (text: textOf(c), hole: 0, kind: '')
      else if (w case GStruct(functor: 'hole', args: [GInt(value: final n)]))
        (text: null, hole: n, kind: '')
      else if (w
          case GStruct(
            functor: 'hole_of',
            args: [final k, GInt(value: final n)]
          ))
        (text: null, hole: n, kind: textOf(k)),
  ];
  bool ofBylaws(int hole) {
    final i = ws.indexWhere((w) => w.hole == hole);
    return i > 0 && (ws[i - 1].text ?? '').trimRight().endsWith('bylaws');
  }

  return (
    name: name,
    words: ws,
    fields: [
      for (final (i, f) in fields.map(_field).nonNulls.indexed)
        ofBylaws(i + 1) ? (name: f.name, from: f.from, type: 'bylaws') : f,
    ]
  );
}

List<GTerm> _items(GTerm t) => switch (t) {
      GList(:final items) => items,
      _ => const [],
    };

/// The minute [m] since 1970 by the clock of the phone: `hh:mm` if it is of
/// today, [now], and else `yyyy-mm-dd hh:mm`.
String minuteOf(int m, [DateTime? now]) {
  final t = DateTime.fromMillisecondsSinceEpoch(m * 60000).toString();
  final today = (now ?? DateTime.now()).toString().substring(0, 10);
  return t.substring(t.startsWith(today) ? 11 : 0, 16);
}

String _ofDay(int m) {
  final t = (m + _zone(null)) % (24 * 60);
  return dayTimeText(t ~/ 60, t % 60);
}

/// The day [d] since 1970, `yyyy-mm-dd`.
String dayOf(int d) => DateTime.utc(1970, 1, 1 + d).toString().substring(0, 10);

List<SphereWord> _words(GTerm t) => [
      for (final w in _items(t))
        if (w case GStruct(functor: 'word', args: [final c]))
          SphereWord.text(textOf(c))
        else if (w case GStruct(functor: 'shown', args: [final v]))
          SphereWord.value(v)
        else if (w case GStruct(functor: 'minute', args: [final m]))
          SphereWord.minute(int.tryParse(textOf(m)) ?? 0)
        else if (w case GStruct(functor: 'day', args: [final d]))
          SphereWord.text(dayOf(int.tryParse(textOf(d)) ?? 0))
        // A time of day is in UTC, as the quiet hours are.
        else if (w case GStruct(functor: 'of_day', args: [final m]))
          SphereWord.text(_ofDay(int.tryParse(textOf(m)) ?? 0))
        // An audience: each agent by its key, or by its hash.
        else if (w case GStruct(functor: 'agents', args: [_]))
          SphereWord.value(w),
    ];

/// The value [v] of the kind [kind], as the program names it (app.glp.txt,
/// `Word`): `minute`, a minute since 1970; `day`, a day since 1970; `of_day`, a
/// minute of the day in UTC.  Null for another kind.
String? _kindText(String kind, GTerm v) {
  final n = int.tryParse(textOf(v));
  return switch (kind) {
    _ when n == null => null,
    'minute' => minuteOf(n),
    'day' => dayOf(n),
    'of_day' => _ofDay(n),
    _ => null,
  };
}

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

  /// The sphere's own file, whose words the app shows, with the lines of the
  /// pages that the program told.
  SphereFile sphere;

  /// The lines of the pages that the program told, `page_lines(Lines)`.
  GTerm? _lines;
  SphereFile? _from, _told;

  /// [file] with the lines of the pages that the program told.
  SphereFile told(SphereFile file) {
    final lines = _lines;
    if (lines == null || identical(file, sphere)) return file;
    if (!identical(file, _from)) _told = (_from = file).withLines(lines);
    return _told!;
  }

  /// Has the person take or choose a picture for a message.
  final Future<Uint8List?> Function({required bool camera}) pickPicture;
  SphereView(
      {required this.me,
      required this.send,
      this.pickPicture = pictures.pickPicture,
      this.sphere = const SphereFile()});

  /// A word of the app itself, by its key.
  String word(String key) => sphere.word(key);

  /// What the person reads for an agent, by its key: its name, or, where the
  /// name is of the agent's card, the name with the first digits of the key.
  /// An agent with no name here is shown by the digits.
  Map<String, String> names = const {};

  String icon = '', family = '';
  List<SphereText> texts = const [];

  /// Whether the place is open: closed until the program tells of it.
  bool placeOpen = false;
  SphereScreenTerm? screen;

  /// The kind of the agent, and whom the holder of its new phone chose.
  String kind = isPerson;
  String? chosen;

  /// Whether this is a new phone whose agent is not created yet.
  bool get isNew => kind != isPerson && !child;

  /// Makes the sound of an atom of the agent of a key, `sounds(Key)`.
  void Function(String key)? onSounds;

  /// The agents whose app has another version of the contract: no act is taken
  /// with them (GSA, Section 5).
  List<String> others = const [];

  /// What the person reads of each of [others].
  Iterable<String> get othersWords => others
      .map((k) => word('another version').replaceFirst('...', show(GAtom(k))));

  /// An agent is one of these, and never comes to be another.
  static const _kinds = {'person', 'child', 'organisation'};

  /// What each act asks of its agents, `kinds_of(Kinds)`, by the name of the
  /// button, and what the program learnt that an agent is, `is_a(Nameds)`: the
  /// state of one agent does not say what another is, but their acts do.
  final Map<String, List<({String name, String kind})>> _asked = {};
  final Map<String, String> _kindOf = {};

  /// Whether the agent [who] may be a [kind]: not if it is known as another.
  bool mayBe(String who, String kind) =>
      !_kinds.contains(kind) || (_kindOf[who] ?? kind) == kind;

  /// Whether each agent that [b] shows may be what its act asks, so that no
  /// child is offered where the contract wants a person.
  bool _fits(SphereButton b) =>
      (_asked[b.name] ?? const []).every((a) => b.shown
          .where((v) => v.name == a.name)
          .every((v) => mayBe(textOf(v.value), a.kind)));

  /// The sites whose pages the person may open now, which the program tells,
  /// and what opens the first page of one: null where the phone has no Browser.
  List<String> pages = const [];
  void Function(List<String> sites)? onPages;
  Future<void> Function(String site)? openPage;

  /// Whether a press on [v] opens a page.
  bool isPage(GTerm v) => openPage != null && pages.contains(textOf(v));

  /// Tells the screen that [openPage] changed.
  void pagesReady() => notifyListeners();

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
      case GStruct(functor: 'me', args: [_, final k]):
        kind = textOf(k);
      case GStruct(functor: 'chose', args: [final k]):
        chosen = textOf(k);
        _answered();
      case GStruct(functor: 'sounds', args: [final k]):
        onSounds?.call(textOf(k));
        return;
      case GStruct(functor: 'names', args: [final ns]):
        names = {
          for (final n in _items(ns))
            if (n case GStruct(:final functor, args: [final k, final v])
                when textOf(v).isNotEmpty)
              if (functor == 'named')
                textOf(k): textOf(v)
              else if (functor == 'by_card')
                textOf(k): '${textOf(v)} ${digits(textOf(k))}',
        };
      case GStruct(functor: 'kinds_of', args: [final ks]):
        for (final k in _items(ks)) {
          if (k case GStruct(functor: 'kind_of', args: [final n, final vs])) {
            _asked[textOf(n)] = [
              for (final v in _items(vs))
                if (v case GStruct(args: [final x, final p]))
                  if (_kinds.contains(textOf(p)))
                    (name: textOf(x), kind: textOf(p)),
            ];
          }
        }
      case GStruct(functor: 'is_a', args: [final ks]):
        for (final k in _items(ks)) {
          if (k case GStruct(args: [final who, final p])
              when _kinds.contains(textOf(p))) {
            _kindOf[textOf(who)] = textOf(p);
          }
        }
        screen?.buttons.removeWhere((b) => !_fits(b));
      case GStruct(functor: 'web_pages', args: [final ss]):
        pages = [for (final p in _items(ss)) textOf(p)];
        onPages?.call(pages);
      case GStruct(functor: 'look', args: [final i, final f]):
        icon = textOf(i);
        family = textOf(f);
      case GStruct(functor: 'page_lines', args: [final ls]):
        final file = sphere;
        _lines = ls;
        _from = file;
        sphere = _told = file.withLines(ls);
      case GStruct(functor: 'asks_to_undertake', args: [final ts]):
        texts = [
          for (final x in _items(ts))
            if (x case GStruct(functor: 'text', args: [final n, final ls]))
              (name: textOf(n), lines: [for (final l in _items(ls)) textOf(l)]),
        ];
      case GStruct(functor: 'place', args: [final p]):
        placeOpen = textOf(p) == 'open';
        _answered();
      case GStruct(functor: 'other_contracts', args: [final ks]):
        others = [for (final k in _items(ks)) textOf(k)];
      case GStruct(functor: 'no_value', args: [_, final x]):
        // `Word no value next: ...` is a sentence of the app for the variable X.
        final own = 'no value ${textOf(x)}';
        notice = word(own) == own
            ? word('no value').replaceFirst('...', textOf(x))
            : word(own);
        _answered();
      case final GStruct s when s.functor == 'screens' && s.args.length == 1:
        if (s.args.single case final GStruct screen) {
          final now = this.screen = SphereScreenTerm.of(screen);
          for (final b in now.buttons) {
            b.entry = sphere.entryOf(b);
            if (b.entry == sphere.help) _helpTitle = b.title;
          }
          now.buttons.removeWhere((b) => !sphere.stands(now, b) || !_fits(b));
          final waiting = {for (final v in now.waiting) formatTerm(v)};
          _titles.removeWhere((k, _) => !waiting.contains(k));
          final pressed = _pressed;
          if (pressed != null) {
            for (final v in waiting) {
              _titles.putIfAbsent(v, () => pressed);
            }
          }
          _pressed = null;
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

  Future<void> _act(String key, GTerm act) {
    notice = null;
    busy = key;
    _since = DateTime.now();
    notifyListeners();
    // An act that changes nothing is answered by no screen: once the agent
    // took it, the button is free again.
    return send(act).whenComplete(() {
      if (busy != key) return;
      _answered();
      notifyListeners();
    });
  }

  Future<void> undertake() => _act('undertake', const GAtom('undertakes'));

  /// The motions that the person gave since the app opened, the newest first.
  /// A proposal is a fact of the organisation, so the phone of an officer who
  /// proposed has none of it, and the officer takes the same motion after.
  final List<GStruct> given = [];

  /// The motions that a field offers by their words: those that the person
  /// gave, and those that the state has.
  List<GStruct> get standing => {
        for (final t in [...given, ...?screen?.standing]) formatTerm(t): t
      }.values.toList();

  /// Hears of each button that the person presses.
  void Function(SphereButton b)? onPress;

  /// Presses [b] with the values of its fields, in turn.
  Future<void> press(SphereButton b, List<GTerm> values) {
    _pressed = b;
    onPress?.call(b);
    for (final (i, f) in b.fields.indexed) {
      if (f.type != 'motion' || i >= values.length) continue;
      if (values[i] case final GStruct m) {
        given
          ..removeWhere((t) => formatTerm(t) == formatTerm(m))
          ..insert(0, m);
      }
    }
    return _act(
        keyOf(b),
        GStruct('presses', [
          GAtom(b.name),
          GList([for (final v in b.shown) v.value]),
          GList(values),
        ]));
  }

  Future<void> cancel(GTerm vol) =>
      _act(formatTerm(vol), GStruct('cancels', [vol]));

  Future<void> answer(SphereQuestion q, bool yes) => _act(formatTerm(q.asked),
      GStruct('answers', [q.asked, GAtom(yes ? 'yes' : 'no')]));

  /// Opens or closes the place of the phone, and takes the act of the contract
  /// that does so where the phone may take it: for the person they are one.
  Future<void> place({required bool open}) async {
    if (placeOpen != open) {
      await _act('place', GAtom(open ? 'open_place' : 'close_place'));
    }
    if (placeAct(open: open) case final b?) await press(b, const []);
  }

  /// The button of the contract that opens the place, or closes it.
  SphereButton? placeAct({required bool open}) => screen?.buttons
      .where((b) => b.fields.isEmpty && b.title == placeTitle(open: open))
      .firstOrNull;

  static String placeTitle({required bool open}) =>
      open ? 'Open place' : 'Close place';

  /// The holder of a new phone chooses the person who creates its agent.
  Future<void> choose(String key) =>
      _act('chooses', GStruct('chooses', [GAtom(key)]));

  /// What the person reads for a value: "you" for the owner, an agent's name,
  /// the first digits of its key, or 🧭 for a place.
  String show(GTerm v) {
    if (v case GStruct(functor: 'place', args: [_, _, _, _])) {
      return ['🧭', awayOf(v)].nonNulls.join(' ');
    }
    if (v case GStruct(functor: 'agents', args: [GList(:final items)])) {
      return items.map(_byHash).join(', ');
    }
    if (hoursOf(v) case (final from, final to)) {
      return [
        for (final t in [from, to]) dayTimeText(t ~/ 60, t % 60)
      ].join(' – ');
    }
    if (v
        case GStruct(functor: 'bylaws', args: [final purpose, ...final rest])) {
      final own = officerBylaws(textOf(purpose)) as GStruct;
      return formatTerm(own) == formatTerm(v)
          ? '${lineOf(textOf(purpose))} (${word('Any officer decides')})'
          : [
              lineOf(textOf(purpose)),
              for (final e in rest)
                if (textOf(e) != 'none') textOf(e)
            ].join(', ');
    }
    final t = textOf(v);
    if (t == me) return word('you');
    if (t.startsWith('pos(') && ChessPosition.of(t) != null) return '♟️';
    final n = names[t] ?? screen?.names[t];
    if (n != null && n.isNotEmpty) return n;
    return digits(t);
  }

  /// Where the phone is, `place(X, Latitude, Longitude, Radius)`, in millionths
  /// of a degree; or null.
  GStruct? get here => screen?.here;

  /// How far [place] is from the phone, and in which direction, `1.2 km ↗`; the
  /// word for "here" for the place where the phone is; or null where one of the
  /// two has no position.
  String? awayOf(GStruct place) {
    final from = here;
    if (from == null) return null;
    if (formatTerm(from) == formatTerm(place)) return word('here');
    (double, double, double)? of(GStruct p) => switch (p.args) {
          [_, GInt(value: final a), GInt(value: final b), GInt(value: final r)]
              when r > 0 =>
            (a / 1e6 * pi / 180, b / 1e6 * pi / 180, r.toDouble()),
          _ => null,
        };
    final a = of(from), b = of(place);
    if (a == null || b == null) return null;
    final north = b.$1 - a.$1;
    var east = b.$2 - a.$2;
    if (east > pi) east -= 2 * pi;
    if (east < -pi) east += 2 * pi;
    final h =
        pow(sin(north / 2), 2) + cos(a.$1) * cos(b.$1) * pow(sin(east / 2), 2);
    final metres = 2 * 6371000 * asin(sqrt(min(1, h.toDouble())));
    // Each place is a circle, so a shorter distance says nothing.
    if (metres < b.$3) return word('here');
    final way = atan2(sin(east) * cos(b.$1),
        cos(a.$1) * sin(b.$1) - sin(a.$1) * cos(b.$1) * cos(east));
    final arrow = '↑↗→↘↓↙←↖'[(way / (pi / 4)).round() % 8];
    final far = metres < 1000
        ? '${(metres / 100).round() * 100} m'
        : '${(metres / 1000).toStringAsFixed(metres < 10000 ? 1 : 0)} km';
    return '$far $arrow';
  }

  /// The words of the motion [m], with the values of [t], a term of it, in
  /// their places, or with "..." in each place.
  String motionWords(SphereMotion m, [GStruct? t]) => [
        for (final w in m.words)
          if (w.text case final x?)
            x
          else if (t == null)
            '...'
          else if (m.fields[w.hole - 1].from == 'agent')
            _byHash(t.args[w.hole - 1])
          else if (w.kind == 'agents')
            [
              for (final h in _items(tryParseTerm(textOf(t.args[w.hole - 1])) ??
                  t.args[w.hole - 1]))
                _byHash(h)
            ].join(', ')
          else if (_kindText(w.kind, t.args[w.hole - 1]) case final x?)
            x
          else
            show(t.args[w.hole - 1])
      ].join();

  /// The agent of the state whose hash is [h], or the digits of the hash.
  String _byHash(GTerm h) {
    for (final k in [me, ...?screen?.known]) {
      if (hashOfKey(k) == textOf(h)) return show(GAtom(k));
    }
    return show(h);
  }

  /// The name of the phone's own agent, or empty.
  String get ownName => names[me] ?? screen?.names[me] ?? '';

  /// The first digits of a key, by which two persons know their phones.
  static String digits(String t) =>
      isKey(t) ? '${t.substring(0, 4)} ${t.substring(4, 8)}' : lineOf(t);

  /// Whether the owner of the phone is a child, a ward whom another operates,
  /// by the words of the state.
  bool get child => screen?.isChild ?? false;

  /// Whether [t] is an agent, and whether it has a name.
  bool isAgent(String t) =>
      isKey(t) ||
      (screen?.known.contains(t) ?? false) ||
      (screen?.near.contains(t) ?? false) ||
      names.containsKey(t) ||
      (screen?.names.containsKey(t) ?? false);
  bool isNamed(String t) =>
      !isKey(t) ||
      names.containsKey(t) ||
      (screen?.names[t]?.isNotEmpty ?? false);

  /// The title of the button that the person pressed for a volition that waits.
  /// The screen names a volition by its act alone, so this is the act pressed
  /// last before the volition was first there.
  final Map<String, SphereButton> _titles = {};
  SphereButton? _pressed;
  String? titleOf(GTerm vol) => _titles[formatTerm(vol)]?.title;

  /// The title of the button for help, which a line may name by its act.
  String get helpTitle => _helpTitle ?? sphere.help ?? '';
  String? _helpTitle;

  /// Whether [vol] is of the button for help.
  bool isHelp(GTerm vol) =>
      sphere.help != null && _titles[formatTerm(vol)]?.entry == sphere.help;

  /// Whether [t] is the key of an agent.
  static bool isKey(String t) => RegExp(r'^[0-9a-f]{64}$').hasMatch(t);

  static String keyOf(SphereButton b) =>
      '${b.name} ${b.shown.map((v) => formatTerm(v.value)).join(' ')}';
}

/// Connects [view] to the program of [host].
SphereView sphereView(SuperAppHost host,
    [SphereFile sphere = const SphereFile()]) {
  final view = SphereView(
      me: host.key,
      send: (act) => host.act(runtimeTermOf(act)),
      sphere: sphere);
  final told = host.onUserOutput;
  host.onUserOutput = (term) {
    told?.call(term);
    view.handle(screenTermOf(term));
  };
  return view;
}

/// A tab of the sphere: the list that it is of, and its icon.
typedef SphereTab = ({String name, String icon});

/// The page of one person or thing of the lists [of], `On one of Children:
/// Call, Write child, more: Of age`: the lists and the buttons of [here] stand
/// on it in their order, and those of [more] behind the menu ⋯.
class SpherePage {
  final List<String> of, here, more;
  const SpherePage(this.of, this.here, this.more);

  bool has(String title) => here.contains(title) || more.contains(title);
}

/// What the sphere's own file, `sphere.txt`, says of its app.
///
/// Its pages are in the forms of Interface pragmas of the sphere's contract
/// (IVMAT, Appendix B, "Pages").  Where the contract has such lines the program
/// tells them, and they stand in place of these ([withLines]):
///
/// - `Pages: Children 🎈, Friends 🤝, Me 👤.`: a page for each list, in this
///   order, with its sign.  `Me` is the page of the phone's own agent, which
///   the round sign at the top right opens; each other page is a tab.
/// - `On Groups: Create, Child create.`: the buttons, and further lists, on the
///   page of the list Groups.  `more:` before some of them puts these behind
///   the menu ⋯ of that page.
/// - `On one of Children: Call, Write child, more: Of age.`: the page of one of
///   the list ([SpherePage]).  A thing in the lists of two such lines has the
///   page of the first; an agent whom none has, that of the last.  A button
///   that no line names is behind the menu.
/// - `Only on I agreed to an end: Withdraw agreement to end.`: the button stands
///   only where a row of that list names every agent and thing that it shows.
/// - `New motion: Propose.`: the acts with which a person makes a motion.  Each
///   other button that asks for a motion stands only while the state has one.
/// - `Not yet: Call.`: the app has no button of these titles, since it does not
///   do yet what the act is for.
///
/// The rest is of the app: `Name` and `Icon`; `New phone: child`, the agent,
/// not a person, that a new phone may be of; `Before: ...`, what the holder of
/// such a phone reads before the agent is created; `Alarm: Alarms`, the list
/// whose times of day the phone sounds at (sphere_alarms.dart); `Ring: Call`,
/// the acts at whose question the phone rings, and `In call: In a call`, the
/// list that names whom its person is in a call with (sphere_call.dart); `Word
/// yes: yes`, a word of the app in the language of the community, or the words
/// on the button of an act, `Word Befriend: Become friends`, or on the one that
/// shows a value or has a field, `Word Start game: Play chess`; and `Sign
/// Disallow Site: 🌐`, which tells two buttons of one title apart, by a value
/// that the button shows.  The program reads the contracts there
/// (programs/vglp/cva/platform/sphere.sh).
class SphereFile {
  final String name, icon;
  final List<SphereTab> tabs;
  final Map<String, List<String>> on;

  /// What the lines `On` have after `more:`, by the page.
  final Map<String, List<String>> onMore;

  /// The titles of the buttons that need a row of a list, by the list.
  final Map<String, List<String>> onlyOn;

  /// The titles of the acts that the app does not offer yet.
  final List<String> notYet;

  /// The titles of the acts that make a motion.
  final List<String> newMotion;
  final String? newPhone;
  final List<String> before;
  final Map<String, String> words;

  /// The page of one of a list, in the order of their lines.
  final List<SpherePage> pages;

  /// The list whose times of day the phone sounds at, `Alarm: Alarms`, or null.
  final String? alarms;

  /// The acts at whose question the phone rings, `Ring: Call, Guardian call`,
  /// and the list that names whom its person is in a call with, or null.
  final List<String> rings;
  final String? inCall;

  /// The titles of the buttons that the Browser leads to: `Help: Report`, that
  /// of its sign for help, and `Ask: Allow`, that by which the person asks for
  /// a page that is not of the sites.
  final String? help, ask;

  /// The sign of a button whose title another button has too, by the title and
  /// the name of a value that it shows: `Sign Disallow Site: 🌐`.
  final Map<String, String> signs;

  /// The values that a field of a type may take, each with its sign, by the
  /// type: `Choice freedom: Acquaintances 👋, Friendships 🤝`.
  final Map<String, List<SphereTab>> choices;

  /// The helplines for children, by the country: `Helpline IL: 1201, ERAN`.
  final Map<String, List<Helpline>> helplines;
  const SphereFile(
      {this.before = const [],
      this.pages = const [],
      this.words = const {},
      this.alarms,
      this.rings = const [],
      this.inCall,
      this.help,
      this.ask,
      this.signs = const {},
      this.choices = const {},
      this.helplines = const {},
      this.name = '',
      this.icon = '',
      this.tabs = const [],
      this.on = const {},
      this.onMore = const {},
      this.onlyOn = const {},
      this.notYet = const [],
      this.newMotion = const [],
      this.newPhone});

  /// The words that are not their own key.
  static const _words = {
    'nobody': 'Nobody is near yet.',
    'new': 'Something new',
    'menu': 'more',
    'no value': 'There is no value for ... now.',
    'another version': 'The app of ... has another version of the contract. '
        'Update both apps.',
    'no microphone': 'The phone gave no microphone, so nobody hears you.',
    'no camera': 'The phone gave no camera.',
    'mute': 'Mute',
    'loud': 'Loudspeaker',
    'camera': 'Camera',
    'call': 'Call',
    'picture': 'Picture',
    'take picture': 'Take a picture',
    'choose picture': 'Choose a picture',
    'no picture': 'The phone gave no picture.',
    'here': 'here',
    'help waits': 'It waits until the phone of ... is on.',
    'said no': '... said no.',
    'not now': 'It can not be done with ... now.',
  };

  /// The lists and the buttons of the page of the phone's own agent.
  List<String> get me => on['Me'] ?? const [];

  /// Whether a line gives the buttons of the title [title] their place.
  bool places(String title) =>
      title == help || tabOf(title) != null || pages.any((p) => p.has(title));

  /// What the lines of the pages call [b] ([SphereButton.entry]).
  String entryOf(SphereButton b) => places(b.name) ? b.name : b.title;

  /// This file with the lines of the pages that the program read in the
  /// contract (app.glp.txt, `Page_line`), in place of its own.  Its lines of
  /// pages that the contract has not, as `On Help`, stay.
  SphereFile withLines(GTerm lines) {
    List<String> names(GTerm t) => [for (final x in _items(t)) textOf(x)];
    var tabs = this.tabs, help = this.help, ask = this.ask;
    final on = {...this.on}, onMore = {...this.onMore};
    final pages = <SpherePage>[], before = <String>[];
    for (final l in _items(lines)) {
      switch (l) {
        case GStruct(functor: 'pages', args: [final ps]):
          tabs = [
            for (final p in _items(ps))
              if (p case GStruct(functor: 'page', args: [final n, final i])
                  when textOf(n) != 'Me')
                (name: textOf(n), icon: textOf(i))
          ];
        case GStruct(functor: 'on', args: [final h, final xs, final ys]):
          on[textOf(h)] = names(xs);
          onMore[textOf(h)] = names(ys);
        case GStruct(functor: 'one', args: [final hs, final xs, final ys]):
          pages.add(SpherePage(names(hs), names(xs), names(ys)));
        case GStruct(functor: 'before', args: [final t]):
          before.add(textOf(t));
        case GStruct(functor: 'help', args: [final n]):
          help = textOf(n);
        case GStruct(functor: 'links', args: [final n]):
          ask = textOf(n);
        default:
      }
    }
    return SphereFile(
        name: name,
        icon: icon,
        tabs: tabs,
        on: on,
        onMore: onMore,
        onlyOn: onlyOn,
        notYet: notYet,
        newMotion: newMotion,
        newPhone: newPhone,
        before: before.isEmpty ? this.before : before,
        pages: pages.isEmpty ? this.pages : pages,
        words: words,
        help: help,
        ask: ask,
        alarms: alarms,
        rings: rings,
        inCall: inCall,
        signs: signs,
        choices: choices,
        helplines: helplines);
  }

  /// Whether [b] may stand on the screen [s], by the lines `Only on` and
  /// `Not yet`.
  bool stands(SphereScreenTerm s, SphereButton b) =>
      !notYet.contains(b.title) &&
      (newMotion.isEmpty ||
          newMotion.contains(b.title) ||
          s.standing.isNotEmpty ||
          b.fields.every((f) => f.type != 'motion')) &&
      onlyOn.entries.where((e) => e.value.contains(b.title)).every((e) => s
          .lists
          .where((l) => l.name == e.key)
          .any((l) => l.rows.any((r) => b.shown.every((v) => r.any((w) =>
              w.value != null &&
              formatTerm(w.value!) == formatTerm(v.value))))));

  /// A word of the app itself, by its key, in the language of the sphere.
  String word(String key) => words[key] ?? _words[key] ?? key;

  /// What the person reads on [b].
  String labelOf(SphereButton b) =>
      [
        for (final n in [
          ...b.shown.map((v) => v.name),
          ...b.fields.map((f) => f.name)
        ])
          words['${b.title} $n']
      ].nonNulls.firstOrNull ??
      word(b.title);

  /// The sign of [b], or none.
  String signOf(SphereButton b) =>
      b.shown.map((v) => signs['${b.title} ${v.name}']).nonNulls.firstOrNull ??
      '';

  factory SphereFile.parse(String text) {
    var name = '', icon = '';
    var tabs = <SphereTab>[];
    final on = <String, List<String>>{}, onMore = <String, List<String>>{};
    final onlyOn = <String, List<String>>{};
    var notYet = <String>[], newMotion = <String>[];
    final words = <String, String>{};
    final signs = <String, String>{}, choices = <String, List<SphereTab>>{};
    final helplines = <String, List<Helpline>>{};
    final before = <String>[], pages = <SpherePage>[];
    var rings = <String>[];
    String? newPhone, alarms, inCall, help, ask;
    for (final line in text.split('\n')) {
      final colon = line.indexOf(':');
      if (colon < 0) continue;
      final key = line.substring(0, colon).trim();
      final value = line.substring(colon + 1).trim();
      final parts = _parts(value);
      if (key == 'Name') {
        name = value;
      } else if (key == 'Icon') {
        icon = value;
      } else if (key == 'Pages') {
        tabs = [
          for (final t in _signed(parts))
            if (t.name != 'Me') t
        ];
      } else if (key.startsWith('Choice ')) {
        choices[key.substring(7).trim()] = _signed(parts);
      } else if (key == 'New phone') {
        newPhone = value;
      } else if (key == 'Alarm') {
        alarms = value;
      } else if (key == 'Ring') {
        rings = parts;
      } else if (key == 'In call') {
        inCall = value;
      } else if (key == 'Help') {
        help = value;
      } else if (key == 'Ask') {
        ask = value;
      } else if (key == 'Before') {
        before.add(value);
      } else if (key.startsWith('Helpline ')) {
        final [number, ...name] = value.split(',');
        (helplines[key.substring(9).trim()] ??= [])
            .add((number: number.trim(), name: name.join(',').trim()));
      } else if (key.startsWith('Sign ')) {
        signs[key.substring(5).trim()] = value;
      } else if (key.startsWith('Word ')) {
        if (value.isNotEmpty) words[key.substring(5).trim()] = value;
      } else if (key.startsWith('On one of ')) {
        final [here, ...more] = value.split(RegExp(r'\bmore:'));
        pages.add(SpherePage(
            _parts(key.substring(10)), _parts(here), _parts(more.join(','))));
      } else if (key == 'Not yet') {
        notYet = parts;
      } else if (key == 'New motion') {
        newMotion = parts;
      } else if (key.startsWith('Only on ')) {
        onlyOn[key.substring(8)] = parts;
      } else if (key.startsWith('On ')) {
        final [here, ...more] = value.split(RegExp(r'\bmore:'));
        on[key.substring(3)] = _parts(here);
        onMore[key.substring(3)] = _parts(more.join(','));
      }
    }
    return SphereFile(
        name: name,
        icon: icon,
        tabs: tabs,
        on: on,
        onMore: onMore,
        onlyOn: onlyOn,
        notYet: notYet,
        newMotion: newMotion,
        newPhone: newPhone,
        before: before,
        pages: pages,
        words: words,
        help: help,
        ask: ask,
        alarms: alarms,
        rings: rings,
        inCall: inCall,
        signs: signs,
        choices: choices,
        helplines: helplines);
  }

  /// The names in [text], which commas part, with or without its full stop.
  static List<String> _parts(String text) => [
        for (final p in text.trim().replaceFirst(RegExp(r'\.$'), '').split(','))
          if (p.trim().isNotEmpty) p.trim()
      ];

  /// Each of [parts] as its name and the sign after it.
  static List<SphereTab> _signed(List<String> parts) => [
        for (final p in parts)
          if (p.lastIndexOf(' ') case final i when i > 0)
            (name: p.substring(0, i), icon: p.substring(i + 1))
          else
            (name: p, icon: '')
      ];

  /// The tab on which a button of the title [title] stands, or none.
  String? tabOf(String title) => [...on.entries, ...onMore.entries]
      .where((e) => e.value.contains(title))
      .map((e) => e.key)
      .firstOrNull;
}
