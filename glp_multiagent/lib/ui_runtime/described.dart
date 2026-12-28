/// The screens of an app drawn from an interface description in the UI language of the Grassroots UI paper,
/// in place of the screen of tabs (tab_screen.dart), where the app is given one ([DescribedUi]).
///
/// The description is written in the contract's words and compiled, with the contract, into the form read
/// here ([UiDescription]): its screens, each about nothing (the start), a person or a value, or a fact of the
/// person's; their components, the questions, the facts they show, the lists that open other screens, and the
/// actions, each an act of the contract by its schema, with a source for each place of its request but the
/// person's own: the screen's subject, a list to pick from, or a field the person fills.  An interface description
/// reads the person's state and answers her questions, and nothing else: here the last view on construct 0
/// ([SocialState]), the approval questions as the construct family draws them, and the request question, which
/// an action answers with `propose(R)` as the request widget does ([SocialAsk]).  Which bindings an action offers
/// is the platform's: the ways the person's state satisfies the act at her role ([ActInfo.ways]), kept to those
/// the action's sources allow, and a request made only where the act is not forbidden ([ActInfo.lacks],
/// [ActInfo.distinct]).
library;

import 'dart:async';
import 'dart:convert';

import 'package:flutter/foundation.dart' show setEquals;
import 'package:flutter/material.dart';
import 'package:flutter/services.dart' show Clipboard, ClipboardData;
import 'package:glp_runtime/vglp/canonical.dart' show ActCondition, DeclaredAct, DeclaredField;

import 'named_widgets.dart';
import 'picture_box.dart';
import 'pictures.dart';
import 'qr_code.dart';
import 'term.dart';

export 'pictures.dart' show Pictures;

/// A source of a place: the subject of the screen, whole or the argument at [pos]; a list to pick from, of
/// everyone or of the values of a predicate's facts; or a field the person fills.
class PlaceSource {
  final bool subject;
  final int? pos;
  final String? from;
  final bool typed;

  /// The look of a typed place: `as` long, short, slider (`from`, `to`, and `typed` for a box beside it) or date.
  final Map<String, dynamic>? look;

  /// The name the sentence gives the place, which the steps of a chain share.
  final String? name;

  /// For a place picked from a list whose name the screen's subject also has: the position of the subject's fact
  /// that holds it, to whose value the choice is kept; 0 where the name is the subject's own.
  final int? same;
  const PlaceSource({this.subject = false, this.pos, this.from, this.typed = false, this.look, this.name, this.same});

  static PlaceSource of(Map<String, dynamic> j) => j.containsKey('subject')
      ? PlaceSource(subject: true, pos: j['subject'] as int?, name: j['name'] as String?)
      : j.containsKey('from')
          ? PlaceSource(from: j['from'] as String, name: j['name'] as String?, same: j['same'] as int?)
          : PlaceSource(typed: true, look: j['look'] as Map<String, dynamic>?, name: j['name'] as String?);
}

/// A component of a screen, by its [kind]: `questions`, `show`, `thread`, `list`, `action`, or `chain`, one button
/// that takes the acts of its [steps] in turn.
class UiComponent {
  final String kind;
  final Map<String, dynamic> j;
  UiComponent(this.kind, this.j);

  List<String> get preds => [for (final p in (j['preds'] ?? j['with'] ?? const []) as List) p as String];
  String get schema => j['schema'] as String;
  String get button => j['button'] as String;

  /// What the button reads: the plain label its UI style calls it by, or its name.
  String get label => (j['label'] as String?) ?? button;

  /// The screen the person is taken to once the act is done: the start screen or a landmark.
  String? get then => j['then'] as String?;

  /// THEN IT: the screen opened once the act is done, `screen`, about the person's newest fact of `pred`, or its
  /// value where `of` is `value`, the way Back going to `from`.
  Map<String, dynamic>? get thenIt => j['thenIt'] as Map<String, dynamic>?;

  /// Whether the UI style marks the action IMPORTANT: where it is not offered, what is in its way is shown in its
  /// place, with the first step of a way to it.
  bool get important => j['important'] == true;

  /// The actions of a chain, in turn.
  List<UiComponent> get steps => [for (final x in (j['steps'] ?? const []) as List) UiComponent('action', x as Map<String, dynamic>)];
  String? get sentence => j['sentence'] as String?;
  int get me => j['me'] as int;
  int get arity => j['arity'] as int;

  /// The look of an action, `menu`, `bar` or `primary`, and of a list, `grid`, `rows`, `chips` or `icons`.
  String? get where => j['where'] as String?;

  /// STARTS: the position of the value, in each of the list's facts, that is a program the person has; a tap on
  /// the item starts it (the host opens it), and holding it opens the list's screen about it.
  int? get starts => j['starts'] as int?;

  /// The heading the UI style puts an action under among its screen's actions (UNDER "a heading").
  String? get under => j['under'] as String?;
  String? get look => j['look'] as String?;
  Map<int, PlaceSource> get places => {
        for (final e in (j['places'] as Map<String, dynamic>).entries)
          int.parse(e.key): PlaceSource.of(e.value as Map<String, dynamic>)
      };
}

class UiScreen {
  final String name;

  /// What the screen is about: null for the start screen; `fact` the predicate of a fact of the person's;
  /// `name` a person or a value.
  final String? fact;
  final bool about;
  final List<UiComponent> components;

  /// For a screen about a fact: the names its sentence gives the fact's arguments, each by its position.
  final Map<String, int> names;

  /// Whether the UI style draws the screen as a sheet (A SHEET), over the screen it is opened from.
  final bool sheet;

  /// The screen's symbol where it is drawn as an icon, a landmark among icons (MARKED "…"); null, its initial.
  final String? mark;
  const UiScreen(this.name, this.about, this.fact, this.components, [this.names = const {}, this.sheet = false, this.mark]);
}

/// What an act does to the facts of the persons it binds, from the contract's effects: the predicates of the facts
/// it adds and of those it removes; [joint], whether two persons take it together (as becoming friends).
typedef UiEffect = ({String button, List<String> adds, List<String> removes, bool joint});

/// An act that adds a fact of a predicate, and whether it adds it to the person who takes it ([UiEffect]).
typedef UiAdder = ({String schema, String button, bool mine});

/// An interface description, compiled with its contract.
class UiDescription {
  /// Each act's effects, by its schema.
  final Map<String, UiEffect> effects;

  /// The acts that add each predicate's facts.
  final Map<String, List<UiAdder>> addedBy;

  final String start;
  final Map<String, UiScreen> screens;

  /// The landmarks: the other screens about the person herself, each reached from every screen.
  final List<String> landmarks;

  /// The positions of each predicate's facts that hold persons.
  final Map<String, List<int>> personPos;

  /// The look of the whole app: `theme`, `shape`, `density`, `home`, `convo`, `questions`, `actions`.
  final Map<String, String> look;

  /// The values the UI style draws as pictures, by name, each its drawing program: "Board IS DRAWN BY chessboard".
  final Map<String, String> pictures;

  /// The numbers the UI style shows as dates, by name: "Day IS A DATE".
  final Set<String> dates;

  /// Whether a place anywhere is drawn as scanned: the person then has a code to show.
  bool get scanned => screens.values.any((sc) => sc.components.any((c) => [c, ...c.steps]
      .any((x) => (x.kind == 'action' || x.kind == 'chain') && x.j['places'] != null && x.places.values.any((p) => p.look?['as'] == 'scanned'))));

  /// The contract's phrase of each predicate, its first variable the holder: "x trusts y as a developer".
  final Map<String, ({String phrase, List<String> vars})> vocab;
  const UiDescription(this.start, this.screens, this.personPos,
      [this.look = const {}, this.landmarks = const [], this.effects = const {}, this.addedBy = const {}, this.vocab = const {},
      this.pictures = const {}, this.dates = const {}]);

  static UiDescription parse(String source) {
    final j = jsonDecode(source) as Map<String, dynamic>;
    final screens = <String, UiScreen>{};
    for (final e in (j['screens'] as Map<String, dynamic>).entries) {
      final s = e.value as Map<String, dynamic>, about = s['about'] as Map<String, dynamic>?;
      screens[e.key] = UiScreen(e.key, about != null, about?['fact'] as String?, [
        for (final c in s['components'] as List)
          UiComponent((c as Map<String, dynamic>)['kind'] as String, c)
      ], {
        for (final n in ((about?['names'] ?? const <String, dynamic>{}) as Map<String, dynamic>).entries)
          if (n.value is int) n.key: n.value as int
      }, s['look'] == 'sheet', s['mark'] as String?);
    }
    return UiDescription(j['start'] as String, screens, {
      for (final e in ((j['personPos'] ?? const <String, dynamic>{}) as Map<String, dynamic>).entries)
        e.key: [for (final p in e.value as List) p as int]
    }, {
      for (final e in ((j['look'] ?? const <String, dynamic>{}) as Map<String, dynamic>).entries) e.key: e.value as String
    }, [for (final l in (j['landmarks'] ?? const []) as List) l as String], {
      for (final e in ((j['effects'] ?? const <String, dynamic>{}) as Map<String, dynamic>).entries)
        e.key: (
          button: (e.value as Map<String, dynamic>)['button'] as String,
          adds: [for (final x in (e.value['adds'] ?? const []) as List) x as String],
          removes: [for (final x in (e.value['removes'] ?? const []) as List) x as String],
          joint: (e.value as Map<String, dynamic>)['joint'] == true,
        )
    }, {
      for (final e in ((j['addedBy'] ?? const <String, dynamic>{}) as Map<String, dynamic>).entries)
        e.key: [
          for (final x in e.value as List)
            (schema: x['schema'] as String, button: x['button'] as String, mine: x['mine'] == true)
        ]
    }, {
      for (final e in ((j['vocab'] ?? const <String, dynamic>{}) as Map<String, dynamic>).entries)
        e.key: (
          phrase: (e.value as Map<String, dynamic>)['phrase'] as String,
          vars: [for (final v in (e.value['vars'] ?? const []) as List) v as String]
        )
    }, {
      for (final e in ((j['pictures'] ?? const <String, dynamic>{}) as Map<String, dynamic>).entries) e.key: e.value as String
    }, {
      for (final d in (j['dates'] ?? const []) as List) d as String
    });
  }

  /// A fact of the person in the contract's words, where its vocabulary has a phrase: the holder read "you", a
  /// place not chosen "someone", the verb after "you" without its s ("you trust", "you have", "you are").
  String? phrase(String pred, List<String> args) {
    final v = vocab[pred];
    if (v == null || v.vars.isEmpty) return null;
    final val = {v.vars.first: 'you'};
    for (var i = 1; i < v.vars.length && i - 1 < args.length; i++) {
      val[v.vars[i]] = args[i - 1];
    }
    var out = v.phrase.replaceAllMapped(RegExp(r'\b\w+\b'), (m) => val[m[0]!] ?? m[0]!);
    out = out.replaceAllMapped(RegExp(r'^you (\w+)'), (m) {
      final w = m[1]!;
      final verb = switch (w) {
        'has' => 'have',
        'is' => 'are',
        'does' => 'do',
        _ => w.endsWith('ss') || !w.endsWith('s') ? w : w.endsWith('ies') ? '${w.substring(0, w.length - 3)}y' : w.substring(0, w.length - 1),
      };
      return 'you $verb';
    });
    return out;
  }

  /// Whether the act [schema] only removes facts, ends something: it is taken on a second tap.
  bool ends(String schema) {
    final e = effects[schema];
    return e != null && e.adds.isEmpty && e.removes.isNotEmpty;
  }

  /// The components of [screen] as drawn, each with the steps after it: a chain as its first step under its own
  /// button, label and look, its other steps asked in turn.
  static List<(UiComponent, List<UiComponent>)> drawn(UiScreen screen) => [
        for (final x in screen.components)
          if (x.kind == 'chain' && x.steps.isNotEmpty)
            (
              UiComponent('action', {
                ...x.steps.first.j,
                'button': x.button,
                'label': x.label,
                'where': x.where,
                'then': x.then,
                'thenIt': x.thenIt,
                'important': x.important,
                'chain': true,
              }),
              x.steps.sublist(1)
            )
          else
            (x, const <UiComponent>[])
      ];

  /// The key of an action as drawn ([drawn]): of its act, or of its chain.
  static String keyOf(UiComponent c) => c.j['chain'] == true ? 'chain:${c.button}' : 'act:${c.schema}';
}

/// The interface description the screens below it are drawn from.
class DescribedUi extends InheritedWidget {
  final UiDescription ui;

  /// The person's routing rules, where the host keeps them ([DescribedScreen.rules]).
  final ValueNotifier<Map<String, bool>>? rules;

  /// Where the app is, as the host names it ([DescribedScreen.where]).
  final List<String> where;
  /// The drawing programs the UI style names, where the host gives them ([Pictures]).
  final Pictures? pictures;

  /// The host's hooks, where it is a device that runs programs ([DescribedHost]).
  final DescribedHost? host;
  const DescribedUi({super.key, required this.ui, this.rules, this.where = const [], this.pictures, this.host, required super.child});

  static DescribedUi? maybeOf(BuildContext context) =>
      context.dependOnInheritedWidgetOfExactType<DescribedUi>();

  @override
  bool updateShouldNotify(DescribedUi old) => old.ui != ui || old.rules != rules || old.where != where || old.pictures != pictures || old.host != host;
}

/// A program the device itself carries, shown among the items a list STARTS: its name, its mark, and how it starts.
typedef DeviceProgram = ({String label, IconData icon, VoidCallback start});

/// What the host of a described app does for it, where the host is a device that runs programs (the super-app):
/// starts a program the person has (a list's STARTS), leaves the app for the device's home (Back on its start
/// screen), shares the app (its sheet on the device's home), and tells how many things wait in a program.
class DescribedHost {
  /// Starts the program [program], a value of a fact of the person's (STARTS).
  final void Function(GTerm program)? start;

  /// Leaves the app, back to the device's home: Back on the app's start screen.
  final VoidCallback? exit;

  /// Shares the app: the device's sheet about it, from the app's own header.
  final VoidCallback? share;

  /// How many things wait for the person in the program [program]: questions to answer, messages unread.
  final int Function(GTerm program)? waiting;

  /// The device's own programs, shown after the items of a list that STARTS.
  final List<DeviceProgram> programs;

  /// A program the device asks to show its screen of (OPENS from a list that STARTS it): set, and the screen opens
  /// about the item whose program has the same title; it is cleared once open.
  final ValueNotifier<GTerm?>? focus;

  /// A program's look: the symbol and the colour its contract gives it (its Look line); null where it has none.
  final ({String icon, Color tone})? Function(GTerm program)? lookOf;

  const DescribedHost({this.start, this.exit, this.share, this.waiting, this.programs = const [], this.focus, this.lookOf});
}

/// The key of a control of a described screen.
ValueKey<String> describedKey(String what) => ValueKey('ui:$what');

/// The screens of the description over the last view, the questions and the request question.
class DescribedScreen extends StatefulWidget {
  final UiDescription ui;
  final SocialState state;
  final SocialAsk? ask;

  /// The questions put to the person, each drawn by the construct family.
  final List<Widget> questions;

  /// The routing rules the person chose, by schema, yes or no: after she takes, on the start screen, an act of one
  /// place, herself, that every other act she may take needs (as Establish), she is asked once "Do “Establish” for
  /// you in each app you open?".  The host keeps her answers; within one app alone nothing more is done.
  final ValueNotifier<Map<String, bool>>? rules;

  /// Where the app is, as its host names it: the super-app and the app ("Grassroots", "Chess"), the first of the
  /// line that says where the person is; empty where the app runs alone.
  final List<String> where;

  /// The drawing programs, where the host gives them: a value the UI style draws is drawn by its program.
  final Pictures? pictures;

  /// The device's hooks, where the host is one ([DescribedHost]).
  final DescribedHost? host;
  const DescribedScreen(
      {super.key,
      required this.ui,
      required this.state,
      required this.ask,
      required this.questions,
      this.rules,
      this.where = const [],
      this.pictures,
      this.host});

  @override
  State<DescribedScreen> createState() => _DescribedScreenState();
}

typedef DescribedWay = Map<int, GTerm>;

/// What a described screen offers, over the person's last view and her request question: the logic of the
/// screens, apart from their drawing, so that a test can walk every screen.
class DescribedCore {
  final UiDescription ui;
  final SocialState s;
  final SocialAsk? ask;
  DescribedCore(this.ui, this.s, this.ask);

  String key(GTerm t) => formatTerm(t);
  bool same(GTerm a, GTerm b) => key(a) == key(b);

  /// A person or a value as the person reads it: a key with its underscores as spaces, capitalized.
  String show(GTerm t) {
    if (same(t, s.me)) return 'you';
    // A speech act, as a program is, by what it says: its utterance's text (App's programs).
    final said = _said(t);
    if (said != null) return said;
    final x = displayText(t).replaceAll('_', ' ');
    return x.isEmpty ? x : x[0].toUpperCase() + x.substring(1);
  }

  /// The argument [x] at [pos] of a fact a screen is about, as a row shows it: nothing where the UI style draws it
  /// as a picture (it is drawn on the fact's own screen), a date where it shows it as one, else as [show] reads it.
  String? shownAs(UiScreen? screen, int pos, GTerm x) {
    final name = screen?.names.entries.where((e) => e.value == pos).firstOrNull?.key;
    if (name != null && ui.pictures.containsKey(name)) return null;
    if (name != null && ui.dates.contains(name) && x is GInt) return dateOf(x.value);
    return show(x);
  }

  /// A day, counted from 1970, as a date.
  static String dateOf(int days) {
    final d = DateTime.fromMillisecondsSinceEpoch(days * 86400000, isUtc: true);
    const ms = ['Jan', 'Feb', 'Mar', 'Apr', 'May', 'Jun', 'Jul', 'Aug', 'Sep', 'Oct', 'Nov', 'Dec'];
    return '${d.day} ${ms[d.month - 1]} ${d.year}';
  }

  static String? _said(GTerm t) {
    if (t is GStruct && t.functor == 'speech' && t.args.length == 2) return _said(t.args[0]);
    if (t is GStruct && t.functor == 'utterance' && t.args.length == 1) {
      final u = t.args.single;
      return u is GString ? u.value : u is GAtom ? u.name : null;
    }
    return null;
  }

  /// What the person reads for a predicate: the name of the list the contract gives it, or the predicate.
  String label(String p) {
    for (final l in s.lists) {
      if (l.predicate == p) return l.name;
    }
    return p.replaceAll('_', ' ');
  }

  List<GTerm> args(GTerm a) => ctorArgs(a).$2;
  String pred(GTerm a) => ctorArgs(a).$1;

  /// Whether the fact [a] names [v]: every argument of [v] where [v] is a fact, [v] itself otherwise.
  bool names(GTerm a, GTerm v, {bool fact = false}) => fact
      ? args(v).every((x) => args(a).any((y) => same(x, y)))
      : args(a).any((y) => same(v, y));

  /// The persons named in the person's state: those she knows, and those at a person's position of a fact.
  List<GTerm> everyone() {
    final out = <String, GTerm>{};
    for (final k in s.known) {
      out[key(k)] = k;
    }
    for (final a in s.atoms) {
      final ps = ui.personPos[pred(a)] ?? const [];
      final xs = args(a);
      for (final i in ps) {
        if (i <= xs.length) out[key(xs[i - 1])] = xs[i - 1];
      }
    }
    out.remove(key(s.me));
    return out.values.toList();
  }

  List<GTerm> valuesOf(String p) {
    final out = <String, GTerm>{};
    for (final a in s.atoms) {
      if (pred(a) == p) {
        for (final x in args(a)) {
          out[key(x)] = x;
        }
      }
    }
    return out.values.toList();
  }

  /// The items of a list, on a screen about [subject].
  List<GTerm> items(UiComponent c, GTerm? subject) {
    final items = c.j['items'] as Map<String, dynamic>;
    if (items['everyone'] == true) return everyone();
    if (items['from'] != null) return valuesOf(items['from'] as String);
    final p = items['facts'] as String, keep = items['keep'] as int?;
    final kept = keep != null && subject != null && keep <= args(subject).length ? args(subject)[keep - 1] : null;
    // `unless` (fork, the home's look): a fact of the list left out where the person holds a fact of the
    // predicate named, with the same values (an app held and installed is under Apps, not Available apps).
    final unless = items['unless'] as String?;
    bool hidden(GTerm a) =>
        unless != null && s.atoms.any((b) => pred(b) == unless && key(GList(args(b))) == key(GList(args(a))));
    // Two facts the person reads alike are shown once (a program offered again, signed anew).
    final shown = <String>{};
    return [
      for (final a in s.atoms)
        if (pred(a) == p && (kept == null || names(a, kept)) && !hidden(a) && shown.add(args(a).map(show).join('|'))) a
    ];
  }

  /// The items of a list in the order its UI style gives: `newest` first, `oldest` first, or `alpha` by how they
  /// are shown; with none, as the person's facts hold them.
  List<GTerm> ordered(UiComponent c, List<GTerm> xs) => switch (c.j['order']) {
        'newest' => xs.reversed.toList(),
        'alpha' => [...xs]..sort((a, b) => show(a).compareTo(show(b))),
        _ => xs,
      };

  /// The value of the subject the source [src] takes.
  GTerm? ofSubject(PlaceSource src, GTerm? subject) {
    if (subject == null) return null;
    if (src.pos == null) return subject;
    final xs = args(subject);
    return src.pos! <= xs.length ? xs[src.pos! - 1] : null;
  }

  /// The act of [c] at the person's role, as the platform's request type declares it.
  DeclaredAct? act(UiComponent c) {
    final o = ask?.offers;
    if (o == null) return null;
    for (final b in o.buttons) {
      for (final a in b.acts) {
        if (a.schema == c.schema && a.proposer == c.me) return a;
      }
    }
    return null;
  }

  /// The ways [c] offers on a screen about [subject]: those of its act the person's state satisfies, each
  /// with the values the subject fixes, kept to those its lists allow.
  List<DescribedWay> ways(UiComponent c, DeclaredAct act, GTerm? subject) {
    final info = ActInfo(act), fixed = <int, GTerm>{};
    for (final e in c.places.entries) {
      if (e.value.subject) {
        final v = ofSubject(e.value, subject);
        if (v == null) return const [];
        fixed[e.key] = v;
      }
    }
    final ways = info.ways(s.atoms, s.me);
    final out = <DescribedWay>[];
    for (final w in ways) {
      if (fixed.entries.any((f) => w[f.key] != null && !same(w[f.key]!, f.value))) continue;
      final x = {...w, ...fixed};
      var ok = true;
      for (final e in c.places.entries) {
        final from = e.value.from;
        if (from == null || x[e.key] == null) continue;
        final allowed = from == 'everyone' ? everyone() : valuesOf(from);
        if (!allowed.any((v) => same(v, x[e.key]!))) ok = false;
        // A choice kept to the screen's own value.
        final k = e.value.same;
        // The position 0 is the subject itself, a person's screen keeping a choice to that person.
        if (k != null && subject != null) {
          final want = k == 0 ? subject : (k <= args(subject).length ? args(subject)[k - 1] : null);
          if (want == null || !same(want, x[e.key]!)) ok = false;
        }
      }
      // A way the act forbids, where the person's state determines it, is not offered (ActInfo.lacks).
      if (ok && info.lacks(s.atoms, {...x, act.proposer: s.me})) out.add(x);
    }
    return out;
  }

  /// The places of [act] the person fills: its fields, each from a list or typed.
  List<DeclaredField> fieldsOf(DeclaredAct act, DescribedWay w) {
    // A place the constraint determines is the platform's to compute, no field of the person's.
    final calc = {for (final (p, _) in ActInfo(act).calcs) p};
    return [
      for (final f in act.fields)
        if (w[f.place] == null && !calc.contains(f.place)) f
    ];
  }

  /// The value a field's text gives, as the request widget forms it.
  GTerm? textValue(DeclaredField f, String text, {String? schema}) {
    final t = text.trim();
    if (t.isEmpty) return null;
    // A speech act's text is the text signed by the person, as the request widget forms it.
    final o = ask?.offers, k = schema == null || o == null ? null : o.keyOf(schema);
    final kinds = k == null ? const <String>[] : o!.kinds[k] ?? const [];
    if (f.place <= kinds.length && kinds[f.place - 1] == 'speech') {
      return GStruct('speech', [GStruct('utterance', [GString(t)]), s.me]);
    }
    switch (f.type) {
      case 'number':
        final v = int.tryParse(t);
        return v == null ? null : GInt(v);
      case 'key':
      case 'agent':
      case 'person':
        // A person's key as a code gives it, quoted or not: its 64 hexadecimal digits, which may begin with a digit.
        final q = t.replaceAll(RegExp(r"^'|'$"), '').toLowerCase();
        if (RegExp(r'^[0-9a-f]{64}$').hasMatch(q)) return GAtom(q);
        final k = t.toLowerCase().replaceAll(' ', '_');
        return RegExp(r'^[a-z][a-z0-9_]*$').hasMatch(k) ? GAtom(k) : null;
      case 'set':
        final es = {for (final e in t.split(',')) if (e.trim().isNotEmpty) e.trim()};
        return es.isEmpty ? null : GList([for (final e in es) GString(e)]);
    }
    return GString(t);
  }

  /// Today, the date in UTC in whole days since 1970, as the platform reads it from the device.
  static int today() => DateTime.now().toUtc().millisecondsSinceEpoch ~/ 86400000;

  /// The places of the act [schema] that the UI structure marks as read off the environment, by place.
  Map<int, String> envPlaces(String schema) {
    final out = <int, String>{};
    for (final sc in ui.screens.values) {
      for (final c in sc.components) {
        for (final x in [c, ...c.steps]) {
          if (x.kind != 'action' || x.j['schema'] != schema || x.j['places'] == null) continue;
          for (final e in (x.j['places'] as Map<String, dynamic>).entries) {
            final env = (e.value as Map<String, dynamic>)['env'];
            if (env is String) out[int.parse(e.key)] = env;
          }
        }
      }
    }
    return out;
  }

  /// The request of [act] at [at], or null where a place is unfilled or the act is not allowed there.
  GTerm? request(DeclaredAct act, Map<int, GTerm> at) {
    final o = ask?.offers;
    if (o == null || ask?.at == null) return null;
    final key = o.keyOf(act.schema);
    if (key == null) return null;
    final n = int.parse(key.substring(key.lastIndexOf('/') + 1));
    at = {...at};
    // A place the constraint determines: the platform computes it when the request reaches it, so the request puts
    // a placeholder there, 0 at a number's place and '' at a constant's (named_widgets.dart, the request form).
    for (final (p, k) in ActInfo(act).calcs) {
      at.putIfAbsent(p, () => k == 'num' ? const GInt(0) : const GAtom(''));
    }
    // A place the act reads off the proposer's environment, as the UI structure marks it: the device gives it as
    // the platform reads it, today the date in UTC in whole days.
    envPlaces(act.schema).forEach((p, e) {
      if (e == 'today') at.putIfAbsent(p, () => GInt(today()));
    });
    final args = [for (var i = 1; i <= n; i++) i == act.proposer ? (at[i] ?? s.me) : at[i]];
    if (args.contains(null)) return null;
    final full = {for (var i = 1; i <= n; i++) i: args[i - 1]!};
    final info = ActInfo(act);
    if (!info.lacks(s.atoms, full) || !info.distinct(full)) return null;
    return GStruct(act.schema, [
      for (var i = 1; i <= n; i++) o.isSet(act.schema, i) && args[i - 1] is! GList ? GList([args[i - 1]!]) : args[i - 1]!
    ]);
  }


  /// Every screen the person can reach from the start, each with its subject, to a depth of four.
  List<(String, GTerm?)> screens() {
    final out = <(String, GTerm?)>[], seen = <String>{};
    void walk(String name, GTerm? subject, int depth) {
      if (!seen.add('$name|${subject == null ? '' : key(subject)}')) return;
      out.add((name, subject));
      if (depth >= 4) return;
      for (final c in ui.screens[name]!.components) {
        final opens = c.j['opens'] as String?;
        if (c.kind != 'list' || opens == null) continue;
        for (final it in items(c, subject)) {
          walk(opens, it, depth + 1);
        }
      }
    }

    for (final root in [ui.start, ...ui.landmarks]) {
      walk(root, null, 0);
    }
    return out;
  }

  /// The name a typed place starts filled with, its UI style's `NEW AS Stem1`: the stem and the first number
  /// from the one given whose name is no name in the person's facts.
  String? freshName(Map<String, dynamic>? look) {
    final f = look?['fresh'] as Map<String, dynamic>?;
    if (f == null) return null;
    final stem = f['stem'] as String;
    final taken = {
      for (final a in s.atoms)
        for (final x in args(a)) displayText(x).toLowerCase()
    };
    var n = f['n'] as int;
    while (taken.contains('$stem$n'.toLowerCase())) {
      n++;
    }
    return '$stem$n';
  }

  /// The lines of a conversation drawn from the predicates [preds], about [subject]: each fact's text or speech
  /// act, with the fact.
  ///
  /// A line named by a new name the UI style gives (`Note IS NEW AS m1`) takes its place by that name's number: each
  /// side names its next message after the last it has, so that the conversation reads in the order it was written.
  List<(GTerm, GTerm)> lines(List<String> preds, GTerm? subject, {bool fact = false}) {
    final out = [
      for (final a in s.atoms)
        if (preds.contains(pred(a)) && (subject == null || names(a, subject, fact: fact)))
          for (final x in args(a))
            if (x is GString || (x is GStruct && x.functor == 'speech')) (a, x)
    ];
    final stems = freshStems;
    if (stems.isEmpty || out.length < 2) return out;
    int? order(GTerm a) {
      for (final x in args(a)) {
        final t = displayText(x);
        for (final st in stems) {
          final m = RegExp('^${RegExp.escape(st)}(\\d+)\$').firstMatch(t);
          if (m != null) return int.parse(m[1]!);
        }
      }
      return null;
    }

    final keyed = [for (final (i, l) in out.indexed) (order(l.$1) ?? 1 << 40, i, l)]
      ..sort((x, y) => x.$1 != y.$1 ? x.$1.compareTo(y.$1) : x.$2.compareTo(y.$2));
    return [for (final k in keyed) k.$3];
  }

  /// The stems of the new names the UI style gives (`NEW AS m1`: m).
  Set<String> get freshStems => {
        for (final sc in ui.screens.values)
          for (final c in sc.components)
            for (final x in [c, ...c.steps])
              if (x.j['places'] != null)
                for (final p in x.places.values)
                  if (p.look?['fresh'] case {'stem': final String st}) st
      };

  /// The text of a line, and whether the person wrote it.
  (String, bool) line(GTerm a, GTerm x) {
    final text = x is GString ? x.value : displayText(args(x).first).replaceAll('utterance', '').trim();
    final mine = x is GStruct && x.args.length > 1 && same(x.args[1], s.me) || pred(a).startsWith('sent');
    return (text, mine);
  }

  /// Who wrote a line the person did not: the signer of its speech act, or the first person its fact names.
  GTerm? author(GTerm a, GTerm x) {
    if (x is GStruct && x.args.length > 1) return x.args[1];
    final ps = ui.personPos[pred(a)] ?? const [], xs = args(a);
    for (final i in ps) {
      if (i <= xs.length && !same(xs[i - 1], s.me)) return xs[i - 1];
    }
    return null;
  }

  /// Whether a notice or a pending approval names the request [r]: its schema and, of its arguments, those [r] has.
  bool namesRequest(GTerm n, GTerm r) {
    if (pred(n) != pred(r)) return false;
    if (same(n, r)) return true;
    final ks = {for (final x in args(r)) key(x)};
    return args(n).every((x) => ks.contains(key(x)) || x is GList);
  }

  // ---------- what is in the way of an act, and the way to it ----------

  /// Every act at the person's role the platform declares, one by schema.
  List<DeclaredAct> get declared {
    final out = <String, DeclaredAct>{};
    for (final b in ask?.offers.buttons ?? const []) {
      for (final a in b.acts) {
        out.putIfAbsent(a.schema, () => a);
      }
    }
    return out.values.toList();
  }

  /// The label the act [schema] goes by: that of its action on [screen], else on the start screen, else, where
  /// [anywhere], on any screen, a chain's step's own; else its button.  A label kept to another screen
  /// (`Join ON Group`) is not the act's name off it, so a fill hint takes the button there.
  String actLabel(String schema, {String? screen, String? button, bool anywhere = true}) {
    String? on(UiScreen? sc) {
      for (final c in sc?.components ?? const <UiComponent>[]) {
        if (c.kind == 'action' && c.schema == schema) return c.label;
        if (c.kind == 'chain') {
          for (final st in c.steps) {
            if (st.schema == schema) return st.label;
          }
        }
      }
      return null;
    }

    return on(ui.screens[screen]) ??
        on(ui.screens[ui.start]) ??
        (anywhere ? ui.screens.values.map(on).nonNulls.firstOrNull : null) ??
        button ??
        ui.effects[schema]?.button ??
        schema;
  }

  /// How the items of an empty list come, from the contract: the acts that add a fact of its kind, each by its
  /// label, with "(by someone else)" where it adds the fact to another than the person who takes it.
  String fillHint(UiComponent list, {String? screen}) {
    final items = list.j['items'] as Map<String, dynamic>? ?? const {};
    final p = (items['facts'] ?? items['from']) as String?;
    final by = <String>{
      for (final a in ui.addedBy[p] ?? const <UiAdder>[])
        '“${actLabel(a.schema, screen: screen, button: a.button, anywhere: false)}”${a.mine ? '' : ' (by someone else)'}'
    };
    return by.isEmpty ? '' : ' They come with ${by.join(', ')}.';
  }

  static bool _determined(ActCondition c, Map<int, GTerm> at) => c.args
      .every((x) => x is int ? at.containsKey(x) : x is (int, int) && at.containsKey(x.$1) && at.containsKey(x.$2));

  /// What is in the way of [act] with the places [fixed] given, the person at her role, the other places open:
  /// the first fact it requires there that her state lacks, with the places the facts before it bind, or else the
  /// first fact it forbids that her state holds (`held`); null where nothing is.  A fact of a person not yet
  /// chosen is no fact of hers, and the platform's request type holds none.  A condition on values (a guard) is not
  /// looked at.
  ({ActCondition c, Map<int, GTerm> at, bool held})? inWay(DeclaredAct act, Map<int, GTerm> fixed) {
    final info = ActInfo(act), reqs = [for (final c in act.pre) if (c.kind == 'req') c];
    var best = -1;
    var bestAt = <int, GTerm>{};
    Map<int, GTerm>? clear, blocked;
    void from(int i, Map<int, GTerm> at) {
      if (clear != null) return;
      if (i > best) {
        best = i;
        bestAt = at;
      }
      if (i == reqs.length) {
        if (info.lacks(s.atoms, at) && info.distinct(at)) {
          clear = at;
        } else {
          blocked ??= at;
        }
        return;
      }
      for (final a in s.atoms) {
        final next = ActInfo.matched(a, reqs[i], at);
        if (next != null) from(i + 1, next);
      }
    }

    from(0, {...fixed, act.proposer: s.me});
    if (clear != null) return null;
    if (best < reqs.length) return (c: reqs[best], at: bestAt, held: false);
    final at = blocked ?? bestAt;
    for (final c in act.pre) {
      if (c.kind != 'forb' && c.kind != 'unless') continue;
      if (c.kind == 'forb' && !_determined(c, at)) continue;
      if (s.atoms.any((a) => ActInfo.matched(a, c, at) != null)) return (c: c, at: at, held: true);
    }
    return null;
  }

  /// The fact of [w] in words, said of the person, a place not bound read "someone": "you have an identity".
  String factSaid(({ActCondition c, Map<int, GTerm> at, bool held}) w) {
    final xs = [
      for (final x in w.c.args)
        x is int && w.at[x] != null ? w.at[x]! : SocialNotice.someone
    ];
    final said = ui.phrase(w.c.pred, [for (final x in xs) same(x, SocialNotice.someone) ? 'someone' : show(x)]);
    if (said != null) return said;
    final atom = xs.isEmpty ? GAtom(w.c.pred) : GStruct(w.c.pred, xs);
    return SocialNotice.factWords(atom, s.me, true, (q) => same(q, s.me));
  }

  /// [w] as what is in the way: "it needs that you have an identity", or "you and Bob are friends now".
  String whySaid(({ActCondition c, Map<int, GTerm> at, bool held}) w) =>
      w.held ? '${factSaid(w)} now' : 'it needs that ${factSaid(w)}';

  /// The actions of [schema] the person reaches from the screen [here]: on it, on the start screen and on the
  /// landmarks, a step of a chain by its chain ([UiDescription.drawn]), each with the screen it is on.
  /// And on the screen about a value [about] names, such as the developer one must trust: the step is taken there,
  /// `about` its subject.
  List<({String at, UiComponent c, List<UiComponent> rest, GTerm? about})> placings(String schema, String here,
      [List<GTerm> about = const []]) {
    final out = <({String at, UiComponent c, List<UiComponent> rest, GTerm? about})>[];
    void add(String at, GTerm? of) {
      final sc = ui.screens[at];
      if (sc == null) return;
      for (final (c, rest) in UiDescription.drawn(sc)) {
        if (c.kind != 'action') continue;
        final steps = [c, ...rest];
        if (steps.any((x) => x.schema == schema)) out.add((at: at, c: c, rest: rest, about: of));
      }
    }
    for (final at in {here, ui.start, ...ui.landmarks}) {
      add(at, null);
    }
    for (final v in about) {
      for (final e in ui.screens.entries) {
        if (e.key == here || e.key == ui.start || ui.landmarks.contains(e.key) || !e.value.about || e.value.fact != null) continue;
        add(e.key, v);
      }
    }
    return out;
  }

  /// The places of [c] its screen's [subject] fixes; null where one is not fixed.
  Map<int, GTerm>? fixedBy(UiComponent c, GTerm? subject) {
    final out = <int, GTerm>{};
    for (final e in c.places.entries) {
      if (!e.value.subject) continue;
      final v = ofSubject(e.value, subject);
      if (v == null) return null;
      out[e.key] = v;
    }
    return out;
  }

  /// The way to [act], not offered on the screen [here] about [subject]: what is in its way ([inWay]), and the
  /// person's own acts that add that fact (or remove it, where it is in the way by holding), searched backward, each
  /// act's own missing fact in turn, three deep; the first act on the way she can take now, from this screen, the
  /// start screen or a landmark, is `first`, the acts after it `then`.  A fact no act of hers adds comes when
  /// another person takes an act that adds it, `other`.  Null where nothing is in the way, or the act is in the
  /// way of itself, done already.
  ({
    String why,
    ({String at, UiComponent c, List<UiComponent> rest, DeclaredAct act, List<DescribedWay> ways, GTerm? about})? first,
    List<String> then,
    String? other
  })? wayTo(DeclaredAct act, Map<int, GTerm> fixed, String here, GTerm? subject, {int depth = 1}) {
    final w = inWay(act, fixed);
    if (w == null) return null;
    if (w.held && (ui.effects[act.schema]?.adds ?? const []).contains(w.c.pred)) return null;
    final why = whySaid(w);
    if (depth > 3) return (why: why, first: null, then: const [], other: null);
    final bound = [
      for (final x in w.c.args)
        if (x is int && w.at[x] != null && !same(w.at[x]!, s.me)) w.at[x]!
    ];
    final mine = w.held
        ? [
            for (final e in ui.effects.entries)
              if (e.value.removes.contains(w.c.pred)) e.key
          ]
        : [
            for (final a in ui.addedBy[w.c.pred] ?? const <UiAdder>[])
              if (a.mine) a.schema
          ];
    final tried = <({String at, UiComponent c, List<UiComponent> rest, DeclaredAct act, Map<int, GTerm> fixed, GTerm? subject})>[];
    for (final schema in mine) {
      if (schema == act.schema) continue;
      for (final p in placings(schema, here, bound)) {
        final a2 = this.act(p.c);
        if (a2 == null) continue;
        final sub = p.about ?? (p.at == here ? subject : null), fx = fixedBy(p.c, sub);
        if (fx == null) continue;
        tried.add((at: p.at, c: p.c, rest: p.rest, act: a2, fixed: fx, subject: sub));
        final ways = this.ways(p.c, a2, sub);
        // The way brings the fact about the values it names, or leaves a place to fill with them.
        final fit = [
          for (final v in ways)
            if (fieldsOf(a2, v).isNotEmpty || bound.every((b) => v.values.any((x) => same(x, b)))) v
        ];
        if (fit.isNotEmpty) {
          return (why: why, first: (at: p.at, c: p.c, rest: p.rest, act: a2, ways: fit, about: p.about), then: const [], other: null);
        }
      }
    }
    for (final t in tried) {
      final r = wayTo(t.act, t.fixed, here, t.subject, depth: depth + 1);
      if (r != null && r.first != null) return (why: why, first: r.first, then: [...r.then, t.c.label], other: null);
    }
    if (!w.held) {
      for (final a in ui.addedBy[w.c.pred] ?? const <UiAdder>[]) {
        if (!a.mine) return (why: why, first: null, then: const [], other: actLabel(a.schema, screen: here, button: a.button));
      }
    }
    return (why: why, first: null, then: const [], other: null);
  }

  /// The act [schema] is one every other act the person may take needs: it adds a fact each of them requires.
  bool neededByAll(String schema) {
    final adds = ui.effects[schema]?.adds ?? const [];
    final others = [for (final a in declared) if (a.schema != schema) a];
    return adds.isNotEmpty &&
        others.isNotEmpty &&
        others.every((a) => a.pre.any((c) => c.kind == 'req' && adds.contains(c.pred)));
  }

  /// The words of [act]'s request form with the values of [w]: a place the person's "you", another its value, or
  /// "…" where open; null where the form has no words.
  String? said(DeclaredAct act, DescribedWay w) {
    if (act.text.isEmpty) return null;
    final t = [
      for (final x in act.text)
        x is int ? (x == act.proposer ? 'you' : w[x] == null ? '…' : show(w[x]!)) : x as String
    ].join(' ').replaceAll(RegExp(r' +([,.?!])'), r'$1');
    return t.isEmpty ? null : t[0].toUpperCase() + t.substring(1);
  }

  /// Help: each act the UI structure places, by its label; its words; the screens offering it; and whether the
  /// person can take it now, or what is in its way.
  List<({String schema, String label, String? sentence, List<String> screens, String status})> help() {
    final where = <String, List<String>>{}, comp = <String, UiComponent>{};
    for (final sc in ui.screens.values) {
      for (final c in sc.components) {
        for (final a in c.kind == 'chain' ? c.steps : c.kind == 'action' ? [c] : const <UiComponent>[]) {
          final on = where[a.schema] ??= [];
          if (!on.contains(sc.name)) on.add(sc.name);
          comp.putIfAbsent(a.schema, () => a);
        }
      }
    }
    final acts = {for (final a in declared) a.schema: a};
    return [
      for (final e in where.entries)
        if (acts[e.key] case final act?)
          () {
            final c = comp[e.key]!, now = ActInfo(act).ways(s.atoms, s.me).isNotEmpty;
            final w = now ? null : inWay(act, const {});
            return (
              schema: e.key,
              label: actLabel(e.key),
              sentence: c.sentence ?? said(act, const {}),
              screens: e.value,
              status: now
                  ? 'You can do this now.'
                  : w == null
                      ? 'Not now.'
                      : 'Not now: ${whySaid(w)}.'
            );
          }()
    ];
  }
}

/// A way an action offers: the values of the places a way of the act binds, and of those the subject fixes.


/// An act the person asked for, followed until it is done or refused: the request, the button's label, the screen
/// to go to once done, the steps of its chain still to take, the values by the names its sentence gives them, the
/// subject of its screen, the person's facts when it was asked, and whether it was seen pending.
class _Asked {
  final GTerm req;
  final String label;
  final String? then;
  final List<UiComponent> rest;
  final Map<String, GTerm> named;
  final GTerm? subject;
  final Set<String> atoms;

  /// THEN IT, where the action says it ([UiComponent.thenIt]); and whether it was asked on the start screen.
  final Map<String, dynamic>? thenIt;
  final bool onStart;

  /// Whether its being done shows by itself (a message sent shows in its conversation, a move on its board): no
  /// note then.
  final bool quiet;

  /// The label a routing rule offered after it takes: a chain's, for its last step (Make friends, not Befriend).
  final String ruleLabel;
  bool pending = false;

  /// Whether it was refused and waits still: once it is done the person is told so, and stays where they are.
  bool refused = false;
  _Asked(this.req, this.label, this.then, this.rest, this.named, this.subject, this.atoms, this.thenIt, this.onStart,
      {this.quiet = false, String? ruleLabel})
      : ruleLabel = ruleLabel ?? label;
}

class _DescribedScreenState extends State<DescribedScreen> {
  /// The screens the person came through, each with its subject; the last is on the screen.
  final List<(String, GTerm?)> _stack = [];

  /// The label of the action a hint sent the person to this screen for, drawn lit.
  String? _glow;

  /// The person's code, for another phone to scan, and as text to copy and send: her key, as the app says it.
  void _myCode() {
    final code = widget.state.me is GAtom ? (widget.state.me as GAtom).name : formatTerm(widget.state.me);
    showModalBottomSheet<void>(
        context: context,
        builder: (ctx) => Padding(
              key: describedKey('mycode:sheet'),
              padding: const EdgeInsets.all(20),
              child: Column(mainAxisSize: MainAxisSize.min, children: [
                Text('My code', style: Theme.of(ctx).textTheme.titleMedium),
                const SizedBox(height: 12),
                QrView(code),
                const SizedBox(height: 12),
                Container(
                  padding: const EdgeInsets.fromLTRB(12, 4, 4, 4),
                  decoration: BoxDecoration(color: Colors.grey.shade100, borderRadius: BorderRadius.circular(10)),
                  child: Row(children: [
                    Expanded(
                        child: SelectableText(code,
                            key: describedKey('mycode:text'),
                            maxLines: 2,
                            style: const TextStyle(fontFamily: 'monospace', fontSize: 12))),
                    TextButton.icon(
                      key: describedKey('mycode:copy'),
                      icon: const Icon(Icons.copy, size: 18),
                      label: const Text('Copy'),
                      onPressed: () {
                        Clipboard.setData(ClipboardData(text: code));
                        ScaffoldMessenger.maybeOf(ctx)?.showSnackBar(const SnackBar(content: Text('Copied'), duration: Duration(seconds: 2)));
                      },
                    ),
                  ]),
                ),
                const SizedBox(height: 8),
                Text('Another phone scans it, or you send the text and they paste it in Add someone by their code.',
                    textAlign: TextAlign.center, style: TextStyle(color: Colors.grey.shade700)),
              ]),
            ));
  }

  /// The line that says where the person is, each step a tap back to it.
  Widget _crumbLine(List<(String, VoidCallback?)> crumbs, ThemeData theme) {
    final small = theme.textTheme.bodySmall?.copyWith(color: Colors.grey.shade600, fontSize: 11.5);
    return SingleChildScrollView(
      key: describedKey('where'),
      scrollDirection: Axis.horizontal,
      child: Row(children: [
        for (var i = 0; i < crumbs.length; i++) ...[
          if (i > 0) Text('  ›  ', style: small?.copyWith(color: Colors.grey.shade400)),
          crumbs[i].$2 == null
              ? Text(crumbs[i].$1, style: small)
              : GestureDetector(
                  key: describedKey('where:$i'), onTap: crumbs[i].$2, child: Text(crumbs[i].$1, style: small?.copyWith(color: Colors.grey.shade800))),
        ],
      ]),
    );
  }

  /// [button] lit, where a hint sent the person here for the action [label].
  Widget _lit(String label, Widget button) => label != _glow
      ? button
      : DecoratedBox(
          key: describedKey('lit:$label'),
          decoration: BoxDecoration(
              borderRadius: BorderRadius.circular(24), boxShadow: [BoxShadow(color: Colors.amber.shade300, spreadRadius: 3)]),
          child: button);
  final Map<String, TextEditingController> _fields = {};

  /// The acts asked and not yet done or refused.
  final List<_Asked> _asked = [];

  /// The notes the layer tells the person: after each act she asked, that it is done or why it is not; and each new
  /// message.  Each fades after a while.
  final List<({String text, bool bad})> _notes = [];
  final List<Timer> _timers = [];

  /// The lines of conversations the person has seen, those she was told of, and the refusals she was told of.
  final Set<String> _seen = {}, _told = {}, _toldRefusals = {};

  /// The items of each list its UI style tells of (`TOLD`), by its title, as last seen.
  final Map<String, Set<String>> _known = {};

  /// The routing rules the person chose ([DescribedScreen.rules]), and the one she is being asked about.
  late final ValueNotifier<Map<String, bool>> _rules = widget.rules ?? ValueNotifier(<String, bool>{});
  ({String schema, String label})? _rule;

  /// The lists the UI style tells of, on the screens about the person herself.
  Iterable<UiComponent> get _toldLists => [
        for (final sc in [widget.ui.start, ...widget.ui.landmarks])
          for (final c in widget.ui.screens[sc]?.components ?? const <UiComponent>[])
            if (c.kind == 'list' && c.j['told'] == true) c
      ];

  @override
  void initState() {
    super.initState();
    widget.host?.focus?.addListener(_focused);
    WidgetsBinding.instance.addPostFrameCallback((_) => _focused());
    // What is there when the screens open is not news.
    for (final (a, _) in c0.lines(_threadPreds, null)) {
      _seen.add(formatTerm(a));
    }
    for (final n in s.notices) {
      _toldRefusals.add('${formatTerm(n.part)}|${formatTerm(n.by)}');
    }
    for (final l in _toldLists) {
      _known[l.j['title'] as String] = {for (final x in c0.items(l, null)) formatTerm(x)};
    }
  }

  /// The device asked for a program's screen ([DescribedHost.focus]): opened about the first item of a list that
  /// STARTS a program of that title.
  void _focused() {
    final f = widget.host?.focus;
    final p = f?.value;
    if (p == null || !mounted) return;
    final want = _titleOf(p);
    for (final comp in widget.ui.screens[widget.ui.start]?.components ?? const <UiComponent>[]) {
      final opens = comp.j['opens'] as String?;
      if (comp.kind != 'list' || comp.starts == null || opens == null) continue;
      for (final it in c0.items(comp, null)) {
        final xs = c0.args(it);
        if (comp.starts! <= xs.length && _titleOf(xs[comp.starts! - 1]) == want) {
          f!.value = null;
          setState(() => _stack
            ..clear()
            ..add((widget.ui.start, null))
            ..add((opens, it)));
          return;
        }
      }
    }
  }

  @override
  void didUpdateWidget(DescribedScreen old) {
    super.didUpdateWidget(old);
    if (old.host?.focus != widget.host?.focus) {
      old.host?.focus?.removeListener(_focused);
      widget.host?.focus?.addListener(_focused);
    }
    // A program asked for before its item was there opens once it is.
    if (widget.host?.focus?.value != null) WidgetsBinding.instance.addPostFrameCallback((_) => _focused());
    if (!identical(old.state, widget.state)) _observe();
  }

  @override
  void dispose() {
    widget.host?.focus?.removeListener(_focused);
    for (final c in _fields.values) {
      c.dispose();
    }
    for (final t in _timers) {
      t.cancel();
    }
    super.dispose();
  }

  SocialState get s => widget.state;
  DescribedCore get c0 => DescribedCore(widget.ui, widget.state, widget.ask);

  /// The predicates every conversation of the description is drawn from.
  List<String> get _threadPreds => {
        for (final sc in widget.ui.screens.values)
          for (final c in sc.components)
            if (c.kind == 'thread') ...c.preds
      }.toList();

  void _note(String text, {bool bad = false}) {
    // Keys said by their names: the person's own as "you".
    text = text.replaceAllMapped(RegExp(r'[0-9a-fA-F]{64}'), (m) {
      final k = GAtom(m[0]!.toLowerCase());
      if (c0.same(k, s.me)) return 'you';
      return '${m[0]!.substring(0, 6)}…';
    });
    if (text.isNotEmpty) text = text[0].toUpperCase() + text.substring(1);
    final n = (text: text, bad: bad);
    // One good note at a time: a new one takes the place of the last.
    if (!bad) _notes.removeWhere((m) => !m.bad);
    _notes.add(n);
    _timers.add(Timer(Duration(seconds: bad ? 8 : 4), () {
      if (mounted) setState(() => _notes.remove(n));
    }));
  }

  /// A new view: the refusals of acts the person asked, the acts done, and the new messages.
  void _observe() {
    final c = c0;
    for (final n in s.notices) {
      if (!_toldRefusals.add('${formatTerm(n.part)}|${formatTerm(n.by)}')) continue;
      // A request refused waits on, until its act is taken or the person cancels it; one that the agent dropped does not.
      _asked.removeWhere((q) => c.namesRequest(n.part, q.req) && !s.pending.any((p) => c.namesRequest(p, q.req)));
      for (final q in _asked) {
        if (c.namesRequest(n.part, q.req)) q.refused = true;
      }
      _note(n.sentence(s.me), bad: true);
    }
    final now = {for (final a in s.atoms) c.key(a)};
    var own = false;
    for (final q in [..._asked]) {
      if (s.pending.any((p) => c.namesRequest(p, q.req))) {
        q.pending = true;
        continue;
      }
      // Not yet taken up by the agent: neither pending nor any change to the person's facts.
      if (!q.pending && setEquals(now, q.atoms)) continue;
      _asked.remove(q);
      _done(q);
      own = true;
    }
    // Each new item of a list the UI style tells of, but what came with the person's own act.
    for (final l in _toldLists) {
      final title = l.j['title'] as String, xs = c.items(l, null), had = _known[title];
      if (had != null && !own) {
        for (final x in xs) {
          if (had.contains(c.key(x))) continue;
          final isFact = l.j['items']['facts'] != null, lead = isFact && c.args(x).isNotEmpty ? c.args(x).first : x;
          _note('$title: ${c.show(lead)}');
        }
      }
      _known[title] = {for (final x in xs) c.key(x)};
    }
    final (name, subject) = _stack.isEmpty ? (widget.ui.start, null) : _stack.last;
    final here = widget.ui.screens[name];
    for (final (a, x) in c.lines(_threadPreds, null)) {
      final k = formatTerm(a);
      if (_seen.contains(k) || _told.contains(k)) continue;
      final (text, mine) = c.line(a, x);
      final open = here != null &&
          subject != null &&
          here.components.any((t) => t.kind == 'thread' && t.preds.contains(c.pred(a)) && c.names(a, subject, fact: here.fact != null));
      if (mine || open) {
        _seen.add(k);
        continue;
      }
      _told.add(k);
      final who = c.author(a, x);
      _note(who == null ? text : '${c.show(who)}: $text');
    }
  }

  /// An act asked for is done: the person is told so, the next step of its chain is asked, or, the last done, she
  /// is taken to the screen its action names.
  void _done(_Asked q) {
    if (!q.quiet || q.refused) _note('${q.label}: done');
    if (q.refused) return;
    // The routing rule, offered once, after the last step of what she asked, on the start screen: an act of one
    // place, herself, that every other act needs.
    final c = c0, schema = c.pred(q.req);
    if (q.rest.isEmpty && q.onStart && c.args(q.req).length == 1 && !_rules.value.containsKey(schema) && _rule == null &&
        c.neededByAll(schema)) {
      _rule = (schema: schema, label: q.ruleLabel);
    }
    // The next step is asked after this frame: asking writes to the agent, which draws again.
    if (q.rest.isNotEmpty) {
      WidgetsBinding.instance.addPostFrameCallback((_) {
        if (mounted) setState(() => _next(q));
      });
      return;
    }
    // THEN IT: the screen about the newest fact of the predicate, the one the act added where there is one.
    final ti = q.thenIt;
    if (ti != null && widget.ui.screens[ti['screen']] != null) {
      final p = ti['pred'] as String, all = [for (final a in s.atoms) if (c.pred(a) == p) a];
      final added = [for (final a in all) if (!q.atoms.contains(c.key(a))) a];
      final it = added.isNotEmpty ? added.last : all.lastOrNull;
      final from = (ti['from'] as String?) ?? widget.ui.start;
      _stack
        ..clear()
        ..add((widget.ui.screens[from] != null ? from : widget.ui.start, null));
      if (it != null) {
        _stack.add((ti['screen'] as String, ti['of'] == 'value' && c.args(it).isNotEmpty ? c.args(it).first : it));
      }
      return;
    }
    final t = q.then;
    if (t != null && widget.ui.screens[t] != null) {
      _stack
        ..clear()
        ..add((t, null));
    }
  }

  /// The next step of a chain, with the values the steps share by name.
  void _next(_Asked q) {
    final c = c0, step = q.rest.first, act = c.act(step);
    if (act == null) return _note('${step.label}: not offered now', bad: true);
    final at = <int, GTerm>{
      for (final e in step.places.entries)
        if (e.value.name != null && q.named[e.value.name] != null) e.key: q.named[e.value.name]!
    };
    final ways = c.ways(step, act, q.subject);
    final w = [...ways, <int, GTerm>{}].firstWhere((w) => at.entries.every((e) => w[e.key] == null || c.same(w[e.key]!, e.value)));
    final r = c.request(act, {...w, ...at});
    // A later step not allowed once the first is done is one whose outcome holds already (friends already): the
    // chain ends there, and nothing is said.
    if (r == null) return;
    _propose(r, step.label,
        then: q.then, thenIt: q.thenIt, rest: q.rest.sublist(1), named: q.named, subject: q.subject, ruleLabel: q.ruleLabel);
  }

  /// Ask for the act of the request [r], and follow it.
  void _propose(GTerm r, String label,
      {String? then,
      Map<String, dynamic>? thenIt,
      List<UiComponent> rest = const [],
      Map<String, GTerm> named = const {},
      GTerm? subject,
      bool quiet = false,
      String? ruleLabel}) {
    widget.ask!.propose(r);
    final onStart = _stack.isEmpty || (_stack.last.$1 == widget.ui.start && _stack.last.$2 == null);
    _asked.add(_Asked(r, label, then, rest, named, subject, {for (final a in s.atoms) c0.key(a)}, thenIt, onStart,
        quiet: quiet, ruleLabel: ruleLabel));
  }

  /// A request of the person that waits, on the start screen: its act's button, those it names, and Cancel, which takes
  /// it back.
  Widget _waiting(GTerm p) {
    final c = c0, ask = widget.ask;
    final named = [for (final x in c.args(p)) if (x is! GList && !c.same(x, s.me)) c.show(x)];
    return Padding(
      key: describedKey('waiting:${formatTerm(p)}'),
      padding: const EdgeInsets.fromLTRB(16, 4, 8, 0),
      child: Row(children: [
        Icon(Icons.hourglass_empty, size: 16, color: Colors.grey.shade600),
        const SizedBox(width: 8),
        Expanded(
            child: Text([ask?.offers.labelOf(c.pred(p)) ?? c.pred(p), ...named].join(' '),
                style: TextStyle(color: Colors.grey.shade700))),
        if (ask?.canUnwill ?? false)
          TextButton(
              key: describedKey('cancel:${formatTerm(p)}'),
              onPressed: () => setState(() {
                    _asked.removeWhere((q) => c.namesRequest(p, q.req));
                    ask!.unwill(p);
                  }),
              child: const Text('Cancel')),
      ]),
    );
  }

  /// The values of a way by the names the action's sentence gives its places.
  Map<String, GTerm> _named(UiComponent c, Map<int, GTerm> vals) => {
        for (final e in c.places.entries)
          if (e.value.name != null && vals[e.key] != null) e.value.name!: vals[e.key]!
      };

  /// The person taps the action [c]: where nothing is left to choose or fill, the request is made; otherwise a
  /// sheet asks for what is left.  The steps of its chain, [rest], are asked in turn once it is done.
  void _tap(UiComponent c, DeclaredAct act, List<DescribedWay> ways, GTerm? subject, {List<UiComponent> rest = const []}) {
    final w0 = ways.first;
    final fields = c0.fieldsOf(act, w0);
    final varying = [
      for (final p in act.binds)
        if (ways.map((w) => w[p] == null ? '' : c0.key(w[p]!)).toSet().length > 1) p
    ];
    if (ways.length == 1 && fields.isEmpty) {
      final r = c0.request(act, w0);
      if (r == null) return setState(() => _note('${c.label}: not allowed now', bad: true));
      void take() => setState(() => _propose(r, c.label, then: c.then, thenIt: c.thenIt, rest: rest, named: _named(c, w0), subject: subject));
      // An act that only removes facts is shown in its words, and taken on a second tap.
      if (rest.isEmpty && widget.ui.ends(act.schema)) {
        showModalBottomSheet<void>(
          context: context,
          builder: (ctx) => Padding(
            key: describedKey('ending:${act.schema}'),
            padding: const EdgeInsets.fromLTRB(20, 16, 20, 20),
            child: Column(mainAxisSize: MainAxisSize.min, crossAxisAlignment: CrossAxisAlignment.start, children: [
              Text(c.label, style: Theme.of(ctx).textTheme.titleMedium),
              Padding(
                padding: const EdgeInsets.only(top: 6, bottom: 14),
                child: Text('${c0.said(act, w0) ?? c.sentence ?? c.label}.'.replaceAll('..', '.'),
                    style: TextStyle(color: Colors.grey.shade700)),
              ),
              Row(children: [
                FilledButton(
                    key: describedKey('confirm'),
                    onPressed: () {
                      Navigator.of(ctx).pop();
                      take();
                    },
                    child: Text(c.label)),
                const SizedBox(width: 8),
                TextButton(key: describedKey('cancel'), onPressed: () => Navigator.of(ctx).pop(), child: const Text('Cancel')),
              ]),
            ]),
          ),
        );
        return;
      }
      return take();
    }
    showModalBottomSheet<void>(
      context: context,
      isScrollControlled: true,
      builder: (ctx) => _Sheet(
        title: c.label,
        sentence: c.sentence,
        ways: ways,
        varying: varying,
        fields: fields,
        sources: c.places,
        show: c0.show,
        fresh: (f) => c0.freshName(c.places[f.place]?.look),
        options: (f) {
          final src = c.places[f.place];
          if (src?.from == null) return null;
          return src!.from == 'everyone' ? c0.everyone() : c0.valuesOf(src.from!);
        },
        textValue: (f, t) => c0.textValue(f, t, schema: act.schema),
        picture: (n) => widget.pictures?.of(n),
        mark: (t) => _avatar(t, r: 18),
        submit: (w, given) {
          final vals = {...w, ...given}, r = c0.request(act, vals);
          if (r == null) return false;
          setState(() => _propose(r, c.label, then: c.then, thenIt: c.thenIt, rest: rest, named: _named(c, vals), subject: subject));
          return true;
        },
      ),
    );
  }

  /// The text field of the screen's composer, by the screen and its subject.
  TextEditingController _composer(String k) => _fields.putIfAbsent(k, TextEditingController.new);

  /// An avatar: a person's initial in a colour of its own, a value's in grey.
  Widget _avatar(GTerm t, {double r = 18}) {
    // A program: its mark, as on the phone's home.
    final title = _utterance(t);
    if (title != null) {
      final m = widget.host?.lookOf?.call(t);
      return Container(
        width: r * 2,
        height: r * 2,
        decoration: BoxDecoration(color: m?.tone ?? _toneOf(title), borderRadius: BorderRadius.circular(r * .55)),
        alignment: Alignment.center,
        child: Text(m?.icon ?? (title.isEmpty ? '?' : title[0].toUpperCase()),
            style: TextStyle(color: Colors.white, fontWeight: FontWeight.w700, fontSize: m != null ? r : r * .9)),
      );
    }
    final mine = c0.same(t, s.me);
    final name = mine ? displayText(t) : c0.show(t), person = mine || c0.everyone().any((x) => c0.same(x, t));
    const colors = [Color(0xFFEF6F4F), Color(0xFF2A9D8F), Color(0xFF8E63CF), Color(0xFFE0A030), Color(0xFF3B82C4)];
    final color = person ? colors[c0.key(t).codeUnits.fold(0, (a, b) => a + b) % colors.length] : Colors.blueGrey.shade300;
    return CircleAvatar(
        radius: r,
        backgroundColor: color,
        child: Text(name.isEmpty ? '?' : name[0].toUpperCase(),
            style: TextStyle(color: Colors.white, fontWeight: FontWeight.w600, fontSize: r * .85)));
  }

  /// Help, from the contract alone: each act the UI structure places, its label, its words, the screens offering
  /// it, and whether the person can take it now or what is in its way ([DescribedCore.help]).
  void _help() {
    final rows = c0.help();
    showModalBottomSheet<void>(
      context: context,
      isScrollControlled: true,
      builder: (ctx) => SafeArea(
        child: ConstrainedBox(
          key: describedKey('help:sheet'),
          constraints: BoxConstraints(maxHeight: MediaQuery.of(ctx).size.height * .8),
          child: ListView(shrinkWrap: true, padding: const EdgeInsets.fromLTRB(20, 16, 20, 16), children: [
            Text('What you can do here', style: Theme.of(ctx).textTheme.titleMedium),
            for (final r in rows)
              Padding(
                key: describedKey('help:${r.schema}'),
                padding: const EdgeInsets.only(top: 12),
                child: Column(crossAxisAlignment: CrossAxisAlignment.start, children: [
                  Text(r.label, style: const TextStyle(fontWeight: FontWeight.w700)),
                  if (r.sentence != null) Text(r.sentence!, style: TextStyle(color: Colors.grey.shade700)),
                  Text('${r.status} On ${r.screens.join(', ')}.',
                      style: TextStyle(fontSize: 13, color: r.status.startsWith('You can') ? Colors.green.shade800 : Colors.grey.shade700)),
                ]),
              ),
          ]),
        ),
      ),
    );
  }

  @override
  Widget build(BuildContext context) {
    final ui = widget.ui;
    if (_stack.isEmpty || ui.screens[_stack.last.$1] == null) {
      _stack
        ..clear()
        ..add((ui.start, null));
    }
    // A screen about a fact the person no longer holds follows the fact that took its place: of its predicate, with
    // the same first value (a game at its next position); where none did, the screen it came from is shown.
    {
      final (n0, s0) = _stack.last;
      final sc0 = ui.screens[n0]!;
      if (s0 != null && sc0.fact != null && !widget.state.atoms.any((a) => formatTerm(a) == formatTerm(s0))) {
        final c = c0, first = c.args(s0).isEmpty ? null : c.args(s0).first;
        final next = first == null
            ? null
            : widget.state.atoms
                .where((a) => c.pred(a) == sc0.fact && c.args(a).isNotEmpty && c.same(c.args(a).first, first))
                .firstOrNull;
        if (next != null) {
          _stack[_stack.length - 1] = (n0, next);
        } else if (_stack.length > 1) {
          _stack.removeLast();
        }
      }
    }
    final (top, topSubject) = _stack.last;
    // A screen the UI style draws as a sheet is drawn over the one it was opened from, which shows dimmed behind it.
    if (ui.screens[top]!.sheet && _stack.length > 1) {
      final (under, underSubject) = _stack[_stack.length - 2];
      void close() => setState(() {
            _stack.removeLast();
            _glow = null;
          });
      return Stack(children: [
        _page(context, under, underSubject, depth: _stack.length - 2),
        Positioned.fill(
            child: GestureDetector(key: describedKey('sheet:barrier'), onTap: close, child: const ColoredBox(color: Color(0x66000000)))),
        Align(
          alignment: Alignment.bottomCenter,
          child: ConstrainedBox(
            constraints: BoxConstraints(maxHeight: MediaQuery.sizeOf(context).height * .82),
            child: ClipRRect(
              borderRadius: const BorderRadius.vertical(top: Radius.circular(22)),
              child: _page(context, top, topSubject, depth: _stack.length - 1, sheet: true, onClose: close),
            ),
          ),
        ),
      ]);
    }
    return _page(context, top, topSubject, depth: _stack.length - 1);
  }

  /// A screen of the description, about [subject], [depth] screens from the start; drawn as a sheet, where
  /// [sheet], fitting its content, with [onClose] closing it.
  Widget _page(BuildContext context, String name, GTerm? subject, {required int depth, bool sheet = false, VoidCallback? onClose}) {
    final ui = widget.ui;
    final scr = ui.screens[name]!;
    final theme = Theme.of(context), muted = TextStyle(color: Colors.grey.shade600, fontSize: 13);
    final c = c0;
    final body = <Widget>[], primary = <Widget>[];
    Widget? composer;
    final thread = scr.components.any((x) => x.kind == 'thread');
    final here = '$name|${subject == null ? '' : c.key(subject)}';
    // A chain is drawn as its first step, under its own button, the other steps asked in turn.
    final comps = UiDescription.drawn(scr);
    final open = widget.ask?.at != null;
    // The ways each action offers.
    final offered = <int, (DeclaredAct, List<DescribedWay>)>{};
    for (final (i, (comp, _)) in comps.indexed) {
      if (comp.kind != 'action') continue;
      final act = c.act(comp);
      if (act != null) offered[i] = (act, c.ways(comp, act, subject));
    }
    // A value of the screen's subject that the UI style draws as a picture (DRAWN BY), drawn first; where an action
    // here picks its value on that picture (PICKED ON it FROM that value), the person's taps on it give that value,
    // and the action is asked with it.
    final pics = <Widget>[];
    final progs = widget.pictures;
    if (subject != null && progs != null && ui.pictures.isNotEmpty) {
      final at = <String, int>{...scr.names};
      for (final x in scr.components) {
        for (final y in [x, ...x.steps]) {
          if (y.j['places'] == null) continue;
          for (final p in y.places.values) {
            if (p.subject && p.pos != null && p.name != null) at.putIfAbsent(p.name!, () => p.pos!);
          }
        }
      }
      for (final MapEntry(key: nm, value: pos) in at.entries) {
        final by = ui.pictures[nm], program = by == null ? null : progs.of(by);
        final xs = c.args(subject);
        if (program == null || pos > xs.length) continue;
        final v = xs[pos - 1], vt = v is GString ? v.value : displayText(v);
        void Function(String)? picked;
        for (final (i, (comp, rest)) in comps.indexed) {
          final o = offered[i];
          if (picked != null || o == null || o.$2.isEmpty) continue;
          for (final pe in comp.places.entries) {
            final lk = pe.value.look;
            if (lk?['as'] == 'picked' && lk?['from'] == nm && lk?['on'] == by) {
              final (act, ways) = o;
              picked = (w) {
                final r = c.request(act, {...ways.first, pe.key: GString(w)});
                if (r == null) return setState(() => _note('${comp.label}: not allowed now', bad: true));
                setState(() => _propose(r, comp.label, then: comp.then, thenIt: comp.thenIt, rest: rest, subject: subject, quiet: true));
              };
            }
          }
        }
        pics.add(Padding(
          padding: const EdgeInsets.fromLTRB(10, 10, 10, 4),
          child: PictureBox(key: describedKey('picture:$nm:$here'), program: program, value: vt, onPicked: open ? picked : null, keyName: nm),
        ));
      }
    }
    // An important action not offered: in its place, what is in its way and the first step of a way to it, whose
    // button, where it is on this screen, is the hint's.  An action of the same label offered here is no gap.
    final hints = <int, Widget>{}, hintFirst = <int, String>{}, byHint = <String>{}, usedFirst = <String>{};
    final offeredLabels = {
      for (final e in offered.entries)
        if (e.value.$2.isNotEmpty) comps[e.key].$1.label
    };
    for (final e in offered.entries) {
      final comp = comps[e.key].$1, act = e.value.$1, ways = e.value.$2;
      if (!comp.important || ways.isNotEmpty || offeredLabels.contains(comp.label)) continue;
      final fx = c.fixedBy(comp, subject);
      if (fx == null) continue;
      final r = c.wayTo(act, fx, name, subject);
      if (r == null) continue;
      final f = r.first;
      Widget? way;
      if (f != null) {
        final fk = UiDescription.keyOf(f.c), then = [...r.then, comp.label].join(', then ');
        final fs = f.at == name ? subject : null;
        if (f.about != null) {
          final about = f.about!;
          way = Wrap(crossAxisAlignment: WrapCrossAlignment.center, spacing: 8, children: [
            FilledButton.tonal(
                key: describedKey('page:${f.at}:${c.key(about)}'),
                onPressed: () => setState(() {
                  _stack.add((f.at, about));
                  _glow = f.c.label;
                }),
                child: Text('${c.show(about)}’s page ›')),
            Text('there “${f.c.label}”, then $then', style: muted),
          ]);
        } else if (usedFirst.add(fk)) {
          hintFirst[e.key] = f.c.label;
          if (f.at == name) byHint.add(fk);
          way = Wrap(crossAxisAlignment: WrapCrossAlignment.center, spacing: 8, children: [
            FilledButton.tonal(
                key: describedKey('$fk${fs == null ? '' : ':${c.key(fs)}'}'),
                onPressed: open ? () => _tap(f.c, f.act, f.ways, fs, rest: f.rest) : null,
                child: Text(f.c.label)),
            Text('then $then', style: muted),
          ]);
        } else {
          way = Text('First “${f.c.label}”, then $then.', style: muted);
        }
      } else if (r.other != null) {
        way = Text('It comes when another person takes “${r.other}”.', style: muted);
      }
      hints[e.key] = Container(
        key: describedKey('important:${UiDescription.keyOf(comp)}'),
        width: double.infinity,
        margin: const EdgeInsets.only(top: 6),
        padding: const EdgeInsets.fromLTRB(12, 10, 12, 10),
        decoration: BoxDecoration(
            color: Colors.amber.shade50, borderRadius: BorderRadius.circular(12), border: Border.all(color: Colors.amber.shade200)),
        child: Column(crossAxisAlignment: CrossAxisAlignment.start, children: [
          Text.rich(TextSpan(children: [
            const TextSpan(text: 'To '),
            TextSpan(text: comp.label, style: const TextStyle(fontWeight: FontWeight.w700)),
            TextSpan(text: ': ${r.why}.'),
          ])),
          if (way != null) Padding(padding: const EdgeInsets.only(top: 6), child: way),
        ]),
      );
    }
    final hintCards = <Widget>[];
    // An empty screen points to where to start: its first marked action, or else its first.
    var lists = 0, filled = 0, emptyAt = -1, emptyFills = false;
    // The actions offered here as rows, each under its heading (UNDER; "More" for those IN THE MENU), those that end
    // something last; on a conversation they are on its info sheet.
    final rows = <({String? under, String label, VoidCallback go, Key key, bool ends})>[];
    String? firstMarked, firstAction;
    body.addAll(pics);
    for (final (i, (comp, rest)) in comps.indexed) {
      switch (comp.kind) {
        case 'questions':
          if (widget.questions.isNotEmpty) {
            body.add(Padding(padding: const EdgeInsets.only(top: 4), child: Column(children: widget.questions)));
          }
        case 'show':
          final of = comp.j['of'] as String, pos = comp.j['pos'] as int?;
          final facts = of == 'me'
              ? [for (final a in s.atoms) if (comp.preds.contains(c.pred(a)) && c.args(a).isEmpty) a]
              : subject == null
                  ? const <GTerm>[]
                  : [
                      for (final a in s.atoms)
                        if (comp.preds.contains(c.pred(a)) &&
                            (pos != null ? c.names(a, c.args(subject)[pos - 1]) : c.names(a, subject, fact: scr.fact != null)))
                          a
                    ];
          if (facts.isEmpty) break;
          // The UI style's words for a fact, where it gives them (`labels`); a fact given an empty word is not shown.
          final given = comp.j['labels'] as Map<String, dynamic>?;
          final labels = {
            for (final a in facts)
              if (given == null || (given[c.pred(a)] as String? ?? '').isNotEmpty)
                given?[c.pred(a)] as String? ?? () { final l = c.label(c.pred(a)); return l.isEmpty ? l : l[0].toUpperCase() + l.substring(1); }()
          };
          if (labels.isEmpty) break;
          body.add(Padding(
            padding: const EdgeInsets.fromLTRB(16, 10, 16, 2),
            child: Wrap(spacing: 6, runSpacing: 6, children: [
              for (final l in labels)
                Container(
                  padding: const EdgeInsets.symmetric(horizontal: 10, vertical: 3),
                  decoration: BoxDecoration(color: theme.colorScheme.primary.withValues(alpha: .10), borderRadius: BorderRadius.circular(99)),
                  child: Text(l, style: TextStyle(fontSize: 12.5, color: theme.colorScheme.primary, fontWeight: FontWeight.w600)),
                ),
            ]),
          ));
        case 'thread':
          final lines = subject == null ? const <(GTerm, GTerm)>[] : c.lines(comp.preds, subject, fact: scr.fact != null);
          // The conversation on the screen is read.
          for (final (a, _) in lines) {
            _seen.add(c.key(a));
          }
          body.add(Padding(
            padding: const EdgeInsets.fromLTRB(12, 12, 12, 4),
            child: Column(crossAxisAlignment: CrossAxisAlignment.stretch, children: [
              if (lines.isEmpty) Center(child: Padding(padding: const EdgeInsets.all(24), child: Text('No messages yet.', style: muted))),
              for (final (a, x) in lines)
                Builder(builder: (_) {
                  final (text, mine) = c.line(a, x);
                  return Align(
                    alignment: mine ? Alignment.centerRight : Alignment.centerLeft,
                    child: Container(
                      margin: const EdgeInsets.only(bottom: 6),
                      constraints: const BoxConstraints(maxWidth: 280),
                      padding: const EdgeInsets.symmetric(horizontal: 12, vertical: 8),
                      decoration: BoxDecoration(
                          color: mine ? theme.colorScheme.primary.withValues(alpha: .14) : Colors.grey.shade100,
                          borderRadius: BorderRadius.circular(16)),
                      child: Text(text),
                    ),
                  );
                }),
            ]),
          ));
        case 'list':
          final items = c.ordered(comp, c.items(comp, subject));
          final opens = comp.j['opens'] as String?;
          final isFact = comp.j['items']['facts'] != null;
          // ICONS: a phone's apps, a grid of marks with names; an item that STARTS a program starts it at a tap, and
          // its screen (OPENS) is reached by holding it.  On the start screen the landmarks and the device's own
          // programs follow, where the UI style puts the landmarks among the icons.
          if (comp.look == 'icons') {
            final host = widget.host;
            final tiles = <Widget>[
              for (final it in items)
                Builder(builder: (_) {
                  final at = comp.starts, xs = isFact ? c.args(it) : const <GTerm>[];
                  final prog = at != null && at <= xs.length ? xs[at - 1] : null;
                  final label = _titleOf(prog ?? (xs.isNotEmpty ? xs.first : it));
                  void openIt() => setState(() => _stack.add((opens!, it)));
                  final look = prog == null ? null : host?.lookOf?.call(prog);
                  return _appIcon(describedKey('icon:${c.key(it)}'), label,
                      symbol: look?.icon,
                      tone: look?.tone,
                      waiting: prog == null ? 0 : (host?.waiting?.call(prog) ?? 0),
                      onTap: prog != null && host?.start != null ? () => host!.start!(prog) : opens == null ? null : openIt,
                      onHold: opens == null ? null : openIt);
                }),
            ];
            if (items.isEmpty) {
              body.add(Padding(
                  key: describedKey('empty:${comp.j['title']}'),
                  padding: const EdgeInsets.fromLTRB(20, 14, 20, 0),
                  child: Text(comp.j['empty'] is String ? comp.j['empty'] as String : 'None yet.${c.fillHint(comp, screen: name)}', style: muted)));
            }
            if (tiles.isNotEmpty) body.add(Padding(padding: const EdgeInsets.fromLTRB(8, 16, 8, 8), child: _grid(tiles)));
            lists++;
            if (items.isNotEmpty) filled++;
            break;
          }
          // An empty list after the first is left out: the screen says what is there, not all that might be.
          if (items.isEmpty && lists > 0) {
            lists++;
            break;
          }
          body.add(Padding(
            padding: const EdgeInsets.fromLTRB(16, 18, 16, 6),
            child: Text((comp.j['title'] as String).toUpperCase(),
                style: theme.textTheme.labelSmall?.copyWith(color: Colors.grey.shade600, letterSpacing: .9, fontWeight: FontWeight.w600)),
          ));
          lists++;
          if (items.isNotEmpty) filled++;
          if (items.isEmpty) {
            // How its items come, from the contract's effects; where it says, the hint to start goes after it.
            final fill = c.fillHint(comp, screen: name);
            if (emptyAt < 0) {
              emptyAt = body.length;
              emptyFills = fill.isNotEmpty;
            }
            body.add(Padding(
                key: describedKey('empty:${comp.j['title']}'),
                padding: const EdgeInsets.fromLTRB(16, 0, 16, 6),
                child: Text(comp.j['empty'] is String ? comp.j['empty'] as String : 'None yet.$fill', style: muted)));
          }
          // The conversation a list item opens, whose new lines mark the item.
          final talk = opens == null ? null : ui.screens[opens];
          final talkPreds = [
            for (final t in talk?.components ?? const <UiComponent>[])
              if (t.kind == 'thread') ...t.preds
          ];
          final rows = <Widget>[];
          for (final it in items) {
            final lead = isFact ? (c.args(it).isEmpty ? GAtom(c.pred(it)) : c.args(it).first) : it;
            final chips = [
              for (final p in comp.preds)
                if (s.atoms.any((a) => c.pred(a) == p && c.names(a, it, fact: isFact))) c.label(p)
            ];
            final unread = talkPreds.isEmpty
                ? 0
                : c.lines(talkPreds, it, fact: talk!.fact != null).where((l) => !_seen.contains(c.key(l.$1)) && !c.line(l.$1, l.$2).$2).length;
            final sub = isFact && c.args(it).length > 1
                ? [
                    for (final (k, x) in c.args(it).indexed.skip(1))
                      if (c.shownAs(talk ?? scr, k + 1, x) case final t?) t
                  ].join(' · ')
                : chips.join(' · ');
            if (comp.look == 'chips') {
              rows.add(ActionChip(
                  key: describedKey('row:${c.key(it)}'),
                  avatar: _avatar(lead, r: 10),
                  label: Text(c.show(lead)),
                  onPressed: opens == null ? null : () => setState(() => _stack.add((opens, it)))));
              continue;
            }
            final row = Padding(
              padding: EdgeInsets.symmetric(horizontal: comp.look == 'grid' ? 0 : 10, vertical: 3),
              child: Material(
                color: Colors.white,
                shape: RoundedRectangleBorder(borderRadius: BorderRadius.circular(14), side: BorderSide(color: Colors.grey.shade200)),
                child: ListTile(
                  key: describedKey('row:${c.key(it)}'),
                  shape: RoundedRectangleBorder(borderRadius: BorderRadius.circular(14)),
                  leading: _avatar(lead),
                  title: Text(c.show(lead), style: const TextStyle(fontWeight: FontWeight.w600)),
                  subtitle: sub.isEmpty ? null : Text(sub, style: muted),
                  trailing: opens == null
                      ? null
                      : Row(mainAxisSize: MainAxisSize.min, children: [
                          if (unread > 0)
                            Container(
                              key: describedKey('unread:${c.key(it)}'),
                              padding: const EdgeInsets.symmetric(horizontal: 7, vertical: 2),
                              decoration: BoxDecoration(color: theme.colorScheme.primary, borderRadius: BorderRadius.circular(99)),
                              child: Text('$unread', style: const TextStyle(color: Colors.white, fontSize: 12, fontWeight: FontWeight.w700)),
                            ),
                          Icon(Icons.chevron_right, color: Colors.grey.shade400),
                        ]),
                  onTap: opens == null ? null : () => setState(() => _stack.add((opens, it))),
                ),
              ),
            );
            if (comp.look == 'grid') {
              rows.add(SizedBox(width: 168, child: row));
            } else {
              body.add(row);
            }
          }
          if (rows.isNotEmpty) {
            body.add(Padding(padding: const EdgeInsets.symmetric(horizontal: 12), child: Wrap(spacing: 8, runSpacing: 4, children: rows)));
          }
        case 'action':
          if (hints[i] case final h?) {
            hintCards.add(h);
            if (hintFirst[i] case final fl?) {
              if (comp.where == 'primary') {
                firstMarked ??= fl;
              } else {
                firstAction ??= fl;
              }
            }
            break;
          }
          if (byHint.contains(UiDescription.keyOf(comp))) break;
          final o = offered[i];
          if (o == null) break;
          final (act, ways) = o;
          if (ways.isEmpty) break;
          final fields = c.fieldsOf(act, ways.first);
          // A field the UI style gives a new name (NEW AS) is filled with it, the person typing nothing there.
          final fresh = [for (final f in fields) if (comp.places[f.place]?.look?['fresh'] != null) f];
          final typed = [for (final f in fields) if (!fresh.contains(f)) f];
          // On a conversation, the act of one way and one text field is its composer; the other acts go in a menu.
          if (thread && composer == null && ways.length == 1 && typed.length == 1 && typed.single.type == 'text' && comp.places[typed.single.place]?.from == null) {
            final f = typed.single, tc = _composer(here);
            void send() {
              final v = c.textValue(f, tc.text, schema: act.schema);
              if (v == null) return;
              final named = <int, GTerm>{
                for (final x in fresh)
                  if (c.textValue(x, c.freshName(comp.places[x.place]?.look) ?? 'm1', schema: act.schema) case final v?) x.place: v
              };
              final r = c.request(act, {...ways.first, ...named, f.place: v});
              if (r == null) return setState(() => _note('${comp.label}: not allowed now', bad: true));
              setState(() => _propose(r, comp.label, then: comp.then, thenIt: comp.thenIt, subject: subject, quiet: true));
              tc.clear();
            }

            composer = Padding(
              padding: const EdgeInsets.fromLTRB(10, 6, 10, 10),
              child: Row(children: [
                Expanded(
                  child: TextField(
                    key: describedKey('compose:${comp.schema}'),
                    controller: tc,
                    enabled: open,
                    minLines: 1,
                    maxLines: comp.places[f.place]?.look?['as'] == 'long' ? 4 : 1,
                    onSubmitted: (_) => send(),
                    decoration: InputDecoration(
                        hintText: comp.label,
                        isDense: true,
                        filled: true,
                        fillColor: Colors.grey.shade100,
                        border: OutlineInputBorder(borderRadius: BorderRadius.circular(22), borderSide: BorderSide.none)),
                  ),
                ),
                IconButton.filled(key: describedKey('send:${comp.schema}'), onPressed: open ? send : null, icon: const Icon(Icons.send, size: 18)),
              ]),
            );
            break;
          }
          void go() => _tap(comp, act, ways, subject, rest: rest);
          if (comp.where == 'primary') firstMarked ??= comp.label;
          if (comp.where != 'menu') firstAction ??= comp.label;
          final k = describedKey('${UiDescription.keyOf(comp)}${subject == null ? '' : ':${c.key(subject)}'}');
          // PRIMARY: the screen's one big button at the bottom; every other action a row, under its heading.
          if (comp.where == 'primary') {
            primary.add(_lit(
                comp.label,
                FilledButton(
                    key: k,
                    style: FilledButton.styleFrom(minimumSize: const Size(0, 52), padding: const EdgeInsets.symmetric(horizontal: 28), shape: const StadiumBorder(), textStyle: theme.textTheme.titleMedium?.copyWith(fontWeight: FontWeight.w600)),
                    onPressed: open ? go : null,
                    child: Text(comp.label, maxLines: 1, overflow: TextOverflow.ellipsis))));
          } else {
            // Two acts under one label are one row, the first.
            if (!rows.any((r) => r.label == comp.label)) {
              rows.add((under: comp.under ?? (comp.where == 'menu' ? 'More' : null), label: comp.label, go: go, key: k, ends: comp.kind == 'action' && ui.ends(act.schema)));
            }
          }
      }
    }
    final start = firstMarked ?? firstAction;
    if (name == ui.start && lists > 0 && filled == 0 && emptyAt >= 0) {
      final h = Padding(
          key: describedKey('hint'),
          padding: const EdgeInsets.fromLTRB(16, 0, 16, 6),
          child: Text(start == null ? 'Nothing here yet.' : 'Nothing here yet. Start with “$start”.', style: muted));
      if (emptyFills) {
        body.insert(emptyAt + 1, h);
      } else {
        body[emptyAt] = h;
      }
    }
    // The routing rule, asked once, on the start screen.
    final rule = _rule;
    if (rule != null && name == ui.start && subject == null) {
      void answer(bool yes) => setState(() {
            _rules.value = {..._rules.value, rule.schema: yes};
            _rule = null;
          });
      body.insert(
          0,
          Container(
            key: describedKey('rule'),
            margin: const EdgeInsets.fromLTRB(12, 10, 12, 0),
            padding: const EdgeInsets.fromLTRB(14, 12, 14, 10),
            decoration: BoxDecoration(color: Colors.white, borderRadius: BorderRadius.circular(14), border: Border.all(color: Colors.grey.shade300)),
            child: Column(crossAxisAlignment: CrossAxisAlignment.start, children: [
              Text('Do “${rule.label}” for you in each app you open?'),
              const SizedBox(height: 8),
              Row(children: [
                FilledButton(key: describedKey('rule:yes'), onPressed: () => answer(true), child: const Text('Yes')),
                const SizedBox(width: 8),
                TextButton(key: describedKey('rule:no'), onPressed: () => answer(false), child: const Text('No')),
              ]),
            ]),
          ));
    }
    // The actions, as rows: those under no heading first, then each heading's, those that end something last.
    Widget rowTile(({String? under, String label, VoidCallback go, Key key, bool ends}) r) => _lit(
        r.label,
        ListTile(
          key: r.key,
          enabled: open,
          title: Text(r.label, style: TextStyle(color: r.ends ? Colors.red.shade700 : null, fontWeight: FontWeight.w500)),
          trailing: Icon(Icons.chevron_right, color: Colors.grey.shade400),
          onTap: r.go,
        ));
    // Each heading's rows together, those that end something last in it; those under no heading first, but the
    // ones that end something, which close the screen.
    final heads = <String?>[null, for (final r in rows) if (r.under != null) r.under].toSet().toList();
    final groups = <(String?, List<Widget>)>[
      for (final h in heads)
        (h, [for (final r in rows) if (r.under == h && !(h == null && r.ends)) r].where((r) => !r.ends).followedBy([for (final r in rows) if (h != null && r.under == h && r.ends) r]).map(rowTile).toList()),
      (null, [for (final r in rows) if (r.under == null && r.ends) rowTile(r)]),
    ].where((g) => g.$2.isNotEmpty).toList();
    final actionCards = <Widget>[
      for (final (h, tiles) in groups) ...[
        if (h != null)
          Padding(
            padding: const EdgeInsets.fromLTRB(20, 18, 20, 6),
            child: Text(h.toUpperCase(),
                style: theme.textTheme.labelSmall?.copyWith(color: Colors.grey.shade600, letterSpacing: .9, fontWeight: FontWeight.w600)),
          )
        else
          const SizedBox(height: 12),
        Padding(
          padding: const EdgeInsets.symmetric(horizontal: 12),
          child: Material(
          color: Colors.white,
          shape: RoundedRectangleBorder(borderRadius: BorderRadius.circular(16), side: BorderSide(color: Colors.grey.shade200)),
          clipBehavior: Clip.antiAlias,
          child: Column(children: [
            for (final (i, t) in tiles.indexed) ...[if (i > 0) Divider(height: 1, indent: 56, color: Colors.grey.shade200), t],
          ]),
        )),
      ],
    ];
    // On a conversation the actions are on its info sheet, so that the talk stays whole; elsewhere they follow the
    // screen's content.
    if (!thread) {
      body.addAll(actionCards);
    } else {
      for (final r in rows) {
        body.add(SizedBox.shrink(key: ValueKey('${(r.key as ValueKey<String>).value}:row')));
      }
    }
    void info() => showModalBottomSheet<void>(
        context: context,
        showDragHandle: true,
        builder: (ctx) => SafeArea(
            child: SingleChildScrollView(
                padding: const EdgeInsets.only(bottom: 16),
                child: Column(mainAxisSize: MainAxisSize.min, children: actionCards)))).then((_) {
          if (mounted) setState(() {});
        });
    // Landmarks as icons (LANDMARKS ARE ICONS): on the start screen, in the dock at its foot, with the device's own
    // programs; every other screen goes back to it.
    final dock = name == ui.start && subject == null && ui.look['landmarks'] == 'icons'
        ? <Widget>[
            for (final l in ui.landmarks) _appIcon(describedKey('landmark:$l'), l, symbol: ui.screens[l]?.mark, onTap: () => _land(l), small: true),
            for (final d in widget.host?.programs ?? const <DeviceProgram>[])
              _appIcon(describedKey('device:${d.label}'), d.label, icon: d.icon, tone: Colors.blueGrey.shade600, onTap: d.start, small: true),
          ]
        : const <Widget>[];
    final host = widget.host;
    final isStart = name == ui.start && subject == null;
    final isLandmark = subject == null && ui.landmarks.contains(name);
    // What the header names: on the start screen of an app the device runs, the app; on the start screen of home,
    // the person; on a landmark, the landmark; on any other screen, what it is about.
    final appName = widget.where.isNotEmpty ? widget.where.last : null;
    final title = isLandmark
        ? name
        : isStart
            ? (host?.exit != null && appName != null ? appName : displayText(s.me))
            : c.show(scr.fact != null && c.args(subject!).isNotEmpty ? c.args(subject).first : subject!);
    final shown = title.isEmpty ? title : title[0].toUpperCase() + title.substring(1);
    // On a fact's screen, the others it names: "with Bob".
    final people = c.everyone();
    final others = scr.fact == null || subject == null
        ? const <GTerm>[]
        : [for (final x in c.args(subject)) if (!c.same(x, s.me) && people.any((p) => c.same(p, x))) x];
    final subtitle = others.isEmpty ? null : 'with ${others.map(c.show).join(', ')}';
    // The landmarks, with the start screen, placed as the UI style says: on top or at the bottom (ICONS: on the
    // start screen, among its icons; a landmark goes back to it).
    final marks = ui.landmarks.isEmpty || ui.look['landmarks'] == 'icons' ? const <String>[] : [ui.start, ...ui.landmarks];
    final placed = ui.look['landmarks'] ?? 'top';
    void back() => setState(() {
          if (sheet) {
            _stack.removeLast();
          } else if (isLandmark) {
            _stack
              ..clear()
              ..add((ui.start, null));
          } else {
            _stack.removeLast();
          }
          _glow = null;
        });
    final canBack = sheet || depth > 0 || isLandmark;
    final exit = !canBack && host?.exit != null ? host!.exit : null;
    // Where the person is: the host's names, then the screens she came through, each a step back, then this one.
    final crumbs = <(String, VoidCallback?)>[
      for (final w in widget.where) (w, null),
      for (var i = 0; i < depth; i++)
        if (i > 0 || _stack[i].$1 != ui.start || _stack[i].$2 != null)
          (
            _stack[i].$2 == null ? _stack[i].$1 : '${_stack[i].$1} ${c.show(_stack[i].$2!)}',
            () => setState(() {
                  _stack.removeRange(i + 1, _stack.length);
                  _glow = null;
                })
          ),
      if (depth > 0 || name != ui.start) (name, null),
    ];
    if (widget.where.isNotEmpty && depth > 0) {
      crumbs[widget.where.length - 1] = (
        widget.where.last,
        () => setState(() {
              _stack.removeRange(1, _stack.length);
              _glow = null;
            })
      );
    }
    final header = Material(
      color: Colors.white,
      child: Container(
        constraints: const BoxConstraints(minHeight: 60),
        padding: const EdgeInsets.symmetric(vertical: 6),
        decoration: sheet ? null : BoxDecoration(border: Border(bottom: BorderSide(color: Colors.grey.shade200))),
        child: Row(children: [
          if (sheet)
            const SizedBox(width: 16)
          else if (canBack || exit != null)
            IconButton(
                key: describedKey(canBack ? 'back' : 'exit'),
                tooltip: canBack ? 'Back' : 'Home',
                icon: const Icon(Icons.arrow_back_ios_new, size: 18),
                onPressed: canBack ? back : exit)
          else
            const SizedBox(width: 14),
          if (isStart && exit == null && !isLandmark)
            _avatar(s.me, r: 18)
          else if (!isLandmark && !isStart)
            _avatar(scr.fact != null && c.args(subject!).isNotEmpty ? c.args(subject).first : subject!, r: 16),
          const SizedBox(width: 10),
          Expanded(
              child: Column(crossAxisAlignment: CrossAxisAlignment.start, mainAxisSize: MainAxisSize.min, children: [
            if (!sheet && crumbs.length > 1) _crumbLine(crumbs, theme),
            Text(isStart && exit == null && !isLandmark ? 'Hi, $shown' : shown,
                maxLines: 2,
                overflow: TextOverflow.ellipsis,
                style: (sheet ? theme.textTheme.titleMedium : theme.textTheme.titleLarge)?.copyWith(fontWeight: FontWeight.w700)),
            if (subtitle != null) Text(subtitle, style: TextStyle(color: Colors.grey.shade600, fontSize: 13)),
          ])),
          if (isStart && exit == null && ui.scanned)
            IconButton(key: describedKey('mycode'), tooltip: 'My code', icon: const Icon(Icons.qr_code), onPressed: _myCode),
          if (isStart && exit != null && host?.share != null)
            IconButton(key: describedKey('share'), tooltip: 'Share this app', icon: const Icon(Icons.ios_share), onPressed: host!.share),
          if (thread && rows.isNotEmpty)
            IconButton(key: describedKey('info'), tooltip: 'More', icon: const Icon(Icons.info_outline), onPressed: info),
          if (!sheet) IconButton(key: describedKey('help'), tooltip: 'Help', icon: const Icon(Icons.help_outline), onPressed: _help),
          if (sheet)
            IconButton(key: describedKey('close'), tooltip: 'Close', icon: const Icon(Icons.close), onPressed: onClose ?? back),
        ]),
      ),
    );
    void land(String l) => _land(l);
    if (isStart && !sheet) body.insertAll(0, [for (final p in s.pending) _waiting(p)]);
    final content = <Widget>[
      if (sheet) Center(child: Container(margin: const EdgeInsets.only(top: 8), width: 36, height: 4, decoration: BoxDecoration(color: Colors.grey.shade300, borderRadius: BorderRadius.circular(2)))),
      header,
      if (marks.isNotEmpty && placed == 'top')
        Material(
          color: Colors.white,
          child: Padding(
            padding: const EdgeInsets.fromLTRB(12, 6, 12, 6),
            child: Wrap(spacing: 6, children: [
              for (final l in marks)
                ChoiceChip(key: describedKey('landmark:$l'), label: Text(l), selected: name == l, onSelected: (_) => land(l)),
            ]),
          ),
        ),
      if (sheet)
        Flexible(child: ListView(shrinkWrap: true, padding: const EdgeInsets.only(bottom: 10), children: body))
      else
        Expanded(child: ListView(padding: const EdgeInsets.only(bottom: 10), children: body)),
      // The notes, above the big button.
      if (_notes.isNotEmpty)
        Padding(
          padding: const EdgeInsets.fromLTRB(12, 4, 12, 4),
          child: Column(children: [
            for (final (i, n) in _notes.indexed)
              Container(
                key: describedKey('note:$i'),
                margin: const EdgeInsets.only(top: 4),
                padding: const EdgeInsets.symmetric(horizontal: 14, vertical: 9),
                decoration: BoxDecoration(color: n.bad ? Colors.red.shade700 : const Color(0xFF323232), borderRadius: BorderRadius.circular(22)),
                child: Row(mainAxisSize: MainAxisSize.min, children: [
                  Icon(n.bad ? Icons.error_outline : Icons.check_circle, size: 18, color: Colors.white),
                  const SizedBox(width: 8),
                  Flexible(child: Text(n.text, style: const TextStyle(fontSize: 13.5, color: Colors.white))),
                ]),
              ),
          ]),
        ),
      // What is in the way of the important actions, and the first step to each.
      if (hintCards.isNotEmpty) Padding(padding: const EdgeInsets.fromLTRB(12, 0, 12, 6), child: Column(children: hintCards)),
      if (composer != null)
        Material(color: Colors.white, child: SafeArea(top: false, child: composer))
      else if (primary.isNotEmpty)
        SafeArea(
          top: false,
          child: Padding(
            padding: const EdgeInsets.fromLTRB(16, 6, 16, 12),
            // One big button in the middle; two or more share the width.
            child: Row(mainAxisAlignment: MainAxisAlignment.center, children: [
              for (final (i, b) in primary.indexed) ...[
                if (i > 0) const SizedBox(width: 10),
                if (primary.length > 1) Expanded(child: b) else b,
              ],
            ]),
          ),
        ),
      if (dock.isNotEmpty)
        SafeArea(
          top: false,
          child: Container(
            key: describedKey('dock'),
            margin: const EdgeInsets.fromLTRB(12, 4, 12, 12),
            padding: const EdgeInsets.symmetric(horizontal: 6, vertical: 8),
            decoration: BoxDecoration(color: Colors.white.withValues(alpha: .85), borderRadius: BorderRadius.circular(26), border: Border.all(color: Colors.grey.shade200)),
            child: Row(mainAxisAlignment: MainAxisAlignment.spaceEvenly, children: dock),
          ),
        ),
      if (marks.isNotEmpty && placed == 'bottom')
        Material(
          color: Colors.white,
          child: SafeArea(
            top: false,
            child: Container(
              decoration: BoxDecoration(border: Border(top: BorderSide(color: Colors.grey.shade200))),
              child: Row(children: [
                for (final l in marks)
                  Expanded(
                    child: TextButton(
                      key: describedKey('landmark:$l'),
                      onPressed: () => land(l),
                      child: Text(l,
                          style: TextStyle(
                              fontWeight: name == l ? FontWeight.w700 : FontWeight.w400,
                              color: name == l ? theme.colorScheme.primary : Colors.grey.shade700)),
                    ),
                  ),
              ]),
            ),
          ),
        ),
    ];
    return Theme(
        data: _looked(theme),
        child: ColoredBox(
          color: sheet ? Colors.white : _background(),
          child: Column(mainAxisSize: sheet ? MainAxisSize.min : MainAxisSize.max, children: content),
        ));
  }

  /// To a landmark, or to the start screen: the screens the person came through are left.
  void _land(String l) => setState(() {
        _stack
          ..clear()
          ..add((l, null));
        _glow = null;
      });

  /// A program's name as the person reads it: the title of a program the contract names by an utterance (its
  /// speech's), else the value as the app shows it.
  String _titleOf(GTerm t) {
    if (t is GStruct) {
      if (t.functor == 'utterance' && t.args.length == 1) {
        final x = t.args.single;
        if (x is GString) return x.value;
        if (x is GAtom) return x.name;
      }
      for (final a in t.args) {
        final r = _utterance(a);
        if (r != null) return r;
      }
    }
    final v = c0.show(t);
    return v.isEmpty ? v : v[0].toUpperCase() + v.substring(1);
  }

  static String? _utterance(GTerm t) {
    if (t is! GStruct) return null;
    if (t.functor == 'utterance' && t.args.length == 1) {
      final x = t.args.single;
      return x is GString ? x.value : x is GAtom ? x.name : null;
    }
    for (final a in t.args) {
      final r = _utterance(a);
      if (r != null) return r;
    }
    return null;
  }

  /// An app's mark on the device's home: a rounded square of its own color with its first letter or a symbol, its
  /// name under it, and how many things wait in it.
  /// Icons laid in rows of four, as on a phone's home.
  Widget _grid(List<Widget> tiles) => LayoutBuilder(builder: (ctx, box) {
        final per = (box.maxWidth / 86).floor().clamp(3, 6);
        return Column(children: [
          for (var i = 0; i < tiles.length; i += per)
            Padding(
              padding: const EdgeInsets.only(bottom: 14),
              child: Row(children: [
                for (var j = i; j < i + per; j++) Expanded(child: j < tiles.length ? Center(child: tiles[j]) : const SizedBox()),
              ]),
            ),
        ]);
      });

  /// A colour of a name's own, where nothing gives it one: the same name, the same colour.
  static Color _toneOf(String name) {
    const palette = [Color(0xFF1E88E5), Color(0xFF43A047), Color(0xFFF4511E), Color(0xFF8E24AA), Color(0xFF00897B), Color(0xFFE53935), Color(0xFF3949AB), Color(0xFFFB8C00)];
    return palette[name.codeUnits.fold<int>(0, (a, b) => (a * 31 + b) & 0x7fffffff) % palette.length];
  }

  /// An icon: [symbol], the one its contract or the UI style gives it, else its initial, or the device's [icon].
  Widget _appIcon(Key key, String label,
      {String? symbol, IconData? icon, Color? tone, int waiting = 0, VoidCallback? onTap, VoidCallback? onHold, bool small = false}) {
    final color = tone ?? (symbol != null ? Colors.white : _toneOf(label));
    final side = small ? 52.0 : 60.0;
    final mark = Container(
      width: side,
      height: side,
      decoration: BoxDecoration(
          color: color,
          borderRadius: BorderRadius.circular(17),
          border: color == Colors.white ? Border.all(color: Colors.grey.shade300) : null,
          boxShadow: [BoxShadow(color: (color == Colors.white ? Colors.black : color).withValues(alpha: color == Colors.white ? .08 : .35), blurRadius: 8, offset: const Offset(0, 3))]),
      alignment: Alignment.center,
      child: icon != null
          ? Icon(icon, color: Colors.white, size: side / 2)
          : symbol != null
              ? Text(symbol, style: TextStyle(fontSize: side * .5))
              : Text(label.isEmpty ? '?' : label[0].toUpperCase(), style: const TextStyle(color: Colors.white, fontSize: 28, fontWeight: FontWeight.w700)),
    );
    return SizedBox(
      width: small ? 70 : 80,
      child: InkWell(
        key: key,
        borderRadius: BorderRadius.circular(14),
        onTap: onTap,
        onLongPress: onHold,
        child: Padding(
          padding: const EdgeInsets.symmetric(vertical: 4),
          child: Column(mainAxisSize: MainAxisSize.min, children: [
            Badge(isLabelVisible: waiting > 0, label: Text('$waiting'), offset: const Offset(-2, 2), child: mark),
            const SizedBox(height: 6),
            Text(label, maxLines: 2, textAlign: TextAlign.center, overflow: TextOverflow.ellipsis, style: const TextStyle(fontSize: 12.5, height: 1.15)),
          ]),
        ),
      ),
    );
  }

  /// The look of the whole app: a theme's colors, and square corners.
  static const _seeds = {'fresh': Color(0xFF14806E), 'night': Color(0xFF2A9D8F), 'paper': Color(0xFFB4532A), 'candy': Color(0xFF8E44E0)};
  ThemeData _looked(ThemeData t) {
    final look = widget.ui.look, seed = _seeds[look['theme']];
    var d = t;
    if (seed != null) {
      d = d.copyWith(colorScheme: ColorScheme.fromSeed(seedColor: seed, brightness: look['theme'] == 'night' ? Brightness.dark : Brightness.light));
    }
    if (look['shape'] == 'square') {
      final sq = RoundedRectangleBorder(borderRadius: BorderRadius.circular(4));
      d = d.copyWith(
          filledButtonTheme: FilledButtonThemeData(style: FilledButton.styleFrom(shape: sq)),
          outlinedButtonTheme: OutlinedButtonThemeData(style: OutlinedButton.styleFrom(shape: sq)));
    }
    return d;
  }

  Color _background() => switch (widget.ui.look['theme']) {
        'night' => const Color(0xFF14201E),
        'paper' => const Color(0xFFF4EFE6),
        'candy' => const Color(0xFFF7F1FD),
        _ => const Color(0xFFF6F6F4),
      };
}

/// The sheet of an action with something left to choose or fill.
class _Sheet extends StatefulWidget {
  final String title;
  final String? sentence;
  final List<DescribedWay> ways;
  final List<int> varying;
  final List<DeclaredField> fields;
  final Map<int, PlaceSource> sources;
  final String Function(GTerm) show;

  /// The name a typed place starts filled with, where its UI style gives one (`NEW AS`).
  final String? Function(DeclaredField) fresh;
  final List<GTerm>? Function(DeclaredField) options;
  final GTerm? Function(DeclaredField, String) textValue;
  final bool Function(DescribedWay, Map<int, GTerm>) submit;

  /// The drawing program of a name, where the host gives the programs.
  final PictureProgram? Function(String) picture;

  /// A value's mark before its name in a list to choose from: a person's avatar.
  final Widget Function(GTerm) mark;
  const _Sheet(
      {required this.title,
      required this.sentence,
      required this.ways,
      required this.varying,
      required this.fields,
      required this.sources,
      required this.show,
      required this.fresh,
      required this.options,
      required this.textValue,
      required this.submit,
      required this.picture,
      required this.mark});
  @override
  State<_Sheet> createState() => _SheetState();
}

class _SheetState extends State<_Sheet> {
  int _way = 0;
  final Map<int, GTerm> _picked = {};
  final Map<int, TextEditingController> _text = {};

  /// The picked values the person chose to type instead.
  final Set<int> _typing = {};
  String? _error;

  @override
  void dispose() {
    for (final c in _text.values) {
      c.dispose();
    }
    super.dispose();
  }

  /// A typed place, drawn as its look says: a long box, a slider (with a box beside it when also typed) or a
  /// calendar, whose day is the number of days since 1970; a short box otherwise.
  Widget _field(DeclaredField f) {
    final look = widget.sources[f.place]?.look ?? const {},
        tc = _text.putIfAbsent(f.place, () => TextEditingController(text: widget.fresh(f) ?? ''));
    // The label the UI style gives the field (`Name IS CALLED "label"`), else the contract's.
    final named = look['label'] as String? ?? f.label;
    final label = f.type == 'key' && look['label'] == null ? '$named (their key)' : named;
    switch (look['as']) {
      case 'slider':
        final lo = (look['from'] as num).toDouble(), hi = (look['to'] as num).toDouble();
        final v = (double.tryParse(tc.text) ?? lo).clamp(lo, hi);
        if (tc.text.isEmpty) tc.text = lo.round().toString();
        return Row(children: [
          Text(label),
          Expanded(
            child: Slider(
                key: describedKey('slider:${f.place}'),
                min: lo,
                max: hi,
                divisions: (hi - lo).round().clamp(1, 1000),
                value: v,
                label: v.round().toString(),
                onChanged: (x) => setState(() => tc.text = x.round().toString())),
          ),
          if (look['typed'] == true)
            SizedBox(width: 72, child: TextField(key: describedKey('field:${f.place}'), controller: tc, keyboardType: TextInputType.number, onChanged: (_) => setState(() {})))
          else
            SizedBox(width: 40, child: Text(tc.text, textAlign: TextAlign.end)),
        ]);
      case 'date':
        final days = int.tryParse(tc.text);
        return OutlinedButton.icon(
          key: describedKey('date:${f.place}'),
          icon: const Icon(Icons.event, size: 18),
          label: Text(days == null ? label : DateTime.fromMillisecondsSinceEpoch(days * 86400000, isUtc: true).toIso8601String().substring(0, 10)),
          onPressed: () async {
            final now = DateTime.now();
            final d = await showDatePicker(context: context, firstDate: DateTime(1970), lastDate: DateTime(now.year + 50), initialDate: now);
            if (d != null) setState(() => tc.text = (DateTime.utc(d.year, d.month, d.day).millisecondsSinceEpoch ~/ 86400000).toString());
          },
        );
      case 'picked':
        // A value given by tapping the picture of another value of the act (PICKED ON a program FROM it), a box to
        // type it beside the picture, so that no value the contract allows is lost.
        final from = look['from'] as String?, by = look['on'] as String?;
        final program = by == null ? null : widget.picture(by);
        GTerm? fv;
        for (final e in widget.sources.entries) {
          if (e.value.name == from) fv = widget.ways[_way][e.key];
        }
        final fvt = fv == null ? null : fv is GString ? fv.value : displayText(fv);
        // Where the picture is drawn, the taps on it are the value, and the act is taken with the last tap where
        // nothing else is asked; the box to type it is there only where there is no picture.
        if (program != null && fvt != null) {
          final alone = widget.fields.length == 1 && widget.varying.isEmpty;
          return Column(crossAxisAlignment: CrossAxisAlignment.stretch, children: [
            PictureBox(
                program: program,
                value: fvt,
                keyName: 'sheet:${f.place}',
                onPicked: (v) {
                  setState(() => tc.text = v);
                  if (alone) _submit();
                }),
            // The box to type it, one tap away, so that the picture loses no value the contract allows.
            if (_typing.contains(f.place) || !alone)
              TextField(key: describedKey('field:${f.place}'), controller: tc, decoration: InputDecoration(labelText: label))
            else
              Align(
                alignment: Alignment.centerLeft,
                child: TextButton(
                    key: describedKey('type:${f.place}'),
                    onPressed: () => setState(() => _typing.add(f.place)),
                    child: const Text('Type it instead')),
              ),
          ]);
        }
        return TextField(key: describedKey('field:${f.place}'), controller: tc, maxLines: 2, minLines: 1, decoration: InputDecoration(labelText: label));
      case 'scanned':
        // A value given face to face: typed, or read off the other phone's code.
        return Row(children: [
          Expanded(child: TextField(key: describedKey('field:${f.place}'), controller: tc, decoration: InputDecoration(labelText: label))),
          IconButton(
              key: describedKey('scan:${f.place}'),
              tooltip: 'Scan their code',
              icon: const Icon(Icons.qr_code_scanner),
              onPressed: () async {
                final v = await scanCode(context);
                if (v != null) setState(() => tc.text = v);
              }),
        ]);
      default:
        return TextField(
          key: describedKey('field:${f.place}'),
          controller: tc,
          minLines: look['as'] == 'long' ? 3 : 1,
          maxLines: look['as'] == 'long' ? 6 : 1,
          decoration: InputDecoration(labelText: label),
        );
    }
  }

  /// Submits the way chosen with the values given; false, and the sheet says what is missing.
  void _submit() {
    final ws = widget.ways;
    final given = <int, GTerm>{..._picked};
    for (final f in widget.fields) {
      if (given.containsKey(f.place)) continue;
      final v = widget.textValue(f, _text[f.place]?.text ?? '');
      if (v == null) return setState(() => _error = 'Fill in ${widget.sources[f.place]?.look?['label'] ?? f.label}.');
      given[f.place] = v;
    }
    if (widget.submit(ws[_way], given)) {
      Navigator.of(context).pop();
    } else {
      setState(() => _error = 'Not allowed with these values.');
    }
  }

  /// A list to choose one from, each row a value with its mark; [onlyChoice] and a tap on a row is the whole act.
  Widget _choices(List<(Key, GTerm?, String, bool, VoidCallback)> rows) => rows.isEmpty
      ? Padding(
          key: describedKey('choices:none'),
          padding: const EdgeInsets.symmetric(vertical: 12),
          child: Text('No one to choose yet.', style: TextStyle(color: Colors.grey.shade600)))
      : Container(
        constraints: const BoxConstraints(maxHeight: 320),
        decoration: BoxDecoration(border: Border.all(color: Colors.grey.shade200), borderRadius: BorderRadius.circular(14)),
        clipBehavior: Clip.antiAlias,
        child: Material(
          color: Colors.white,
          child: ListView(shrinkWrap: true, padding: EdgeInsets.zero, children: [
            for (final (i, (k, v, label, on, tap)) in rows.indexed) ...[
              if (i > 0) Divider(height: 1, indent: 64, color: Colors.grey.shade200),
              ListTile(
                key: k,
                leading: v == null ? null : widget.mark(v),
                title: Text(label, style: const TextStyle(fontWeight: FontWeight.w500)),
                trailing: on ? Icon(Icons.check_circle, color: Theme.of(context).colorScheme.primary) : Icon(Icons.chevron_right, color: Colors.grey.shade400),
                onTap: tap,
              ),
            ],
          ]),
        ),
      );

  @override
  Widget build(BuildContext context) {
    final ws = widget.ways, theme = Theme.of(context);
    // Nothing to fill in but which one: a tap on a row is the act.
    final pickOnly = widget.varying.isEmpty && widget.fields.length == 1 && widget.options(widget.fields.single) != null;
    final onlyChoice = (widget.fields.isEmpty && widget.varying.isNotEmpty) || pickOnly;
    // One value, picked on a picture: the taps take the act.
    final pictureOnly = widget.varying.isEmpty && widget.fields.length == 1 && widget.sources[widget.fields.single.place]?.look?['as'] == 'picked';
    final choosing = <Widget>[
      if (widget.varying.isNotEmpty)
        _choices([
          for (var i = 0; i < ws.length; i++)
            (
              describedKey('pick:${widget.varying.map((p) => formatTerm(ws[i][p]!)).join(',')}'),
              widget.varying.length == 1 ? ws[i][widget.varying.single] : null,
              widget.varying.map((p) => widget.show(ws[i][p]!)).join(' · '),
              !onlyChoice && _way == i,
              () {
                setState(() => _way = i);
                if (onlyChoice) _submit();
              }
            ),
        ]),
      for (final f in widget.fields)
        if (widget.options(f) case final opts?)
          Padding(
            padding: EdgeInsets.only(top: pickOnly ? 0 : 8),
            child: _choices([
              for (final o in opts)
                (
                  describedKey('pick:${formatTerm(o)}'),
                  o,
                  widget.show(o),
                  !onlyChoice && _picked[f.place] != null && formatTerm(_picked[f.place]!) == formatTerm(o),
                  () {
                    setState(() => _picked[f.place] = o);
                    if (onlyChoice) _submit();
                  }
                ),
            ]),
          )
        else
          Padding(padding: const EdgeInsets.only(top: 6), child: _field(f)),
    ];
    return SafeArea(
      top: false,
      child: Padding(
        padding: EdgeInsets.fromLTRB(20, 4, 20, 16 + MediaQuery.of(context).viewInsets.bottom),
        child: Column(mainAxisSize: MainAxisSize.min, crossAxisAlignment: CrossAxisAlignment.stretch, children: [
          Center(child: Container(margin: const EdgeInsets.only(top: 6, bottom: 12), width: 36, height: 4, decoration: BoxDecoration(color: Colors.grey.shade300, borderRadius: BorderRadius.circular(2)))),
          Text(widget.title, style: theme.textTheme.titleLarge?.copyWith(fontWeight: FontWeight.w700)),
          if (onlyChoice || pictureOnly)
            Padding(
                padding: const EdgeInsets.only(top: 2, bottom: 4),
                child: Text(pictureOnly ? 'Tap to choose.' : 'Tap one.', style: TextStyle(color: Colors.grey.shade600))),
          const SizedBox(height: 10),
          ...choosing,
          if (_error != null) Padding(padding: const EdgeInsets.only(top: 8), child: Text(_error!, style: TextStyle(color: Colors.red.shade700))),
          if (!onlyChoice && (!pictureOnly || _typing.isNotEmpty)) ...[
            const SizedBox(height: 16),
            FilledButton(
              key: describedKey('submit'),
              style: FilledButton.styleFrom(minimumSize: const Size(0, 50), shape: const StadiumBorder(), textStyle: theme.textTheme.titleMedium?.copyWith(fontWeight: FontWeight.w600)),
              onPressed: _submit,
              child: Text(widget.title),
            ),
          ],
        ]),
      ),
    );
  }
}
