/// The construct family the bridge draws with (vGLP, sections/elicitation.tex,
/// Remark "Construct Families" and Definition "Widget Declaration, Default
/// Widget").
///
/// A draw `draw(Id, W, V)` names its widget `W` and carries its view `V`, each
/// position the person writes marked `input(P)`, each widget position the
/// program has not yet written whole marked `pending(P)`, and a stream the
/// program writes its elements so far, its unwritten tail not drawn
/// (bridge.dart).  The family draws a pending position by the widget of its
/// type, as a placeholder that takes no input, and the questions beside it
/// as ever, offered at once (vGLP 118e04d, Definition "Construct Process":
/// "each widget position the program has not yet written whole --- the
/// root, a field, an element of any stream, the thread's included --- drawn
/// as pending, and a stream's unwritten tail not drawn, so that the
/// questions beside it are offered at once").  "A question's
/// type fixes a construct's semantic content --- what it shows, what it
/// takes, and the answer each submission forms --- and nothing of its
/// layout": the family decides what each widget looks like, and this file is
/// the grassroots app's.  Its widgets are the Definition's default widgets,
/// by the terms the compiled construct processes name them with:
///
///   - a constant: a button, `button(C)`; a union of constants: a row of
///     buttons, `buttons([C1, ..., Cn])`; a position of type `Constant` or
///     `Module`: a text field, `text` (an interactive type has "no type
///     parameter at a position the person writes", vGLP, Definition
///     "Volitional Procedure, Interactive Type");
///   - `String`, a number (`Integer` or `Real`) and an agent identifier: a
///     text field, a number field and a peer field, `text`, `number` and
///     `peer`; a named type is drawn by its definition, `Date ::= Integer` a
///     number field (vGLP #18 Cowork, Code_inbox 2026-10-20 21:00 UTC);
///   - a tuple: a form headed by its functor, with one field per argument,
///     each labelled by the name of its declared type, `form(F, [E1, ...,
///     En])`, `F` the heading, in both modes (vGLP f9b63d6), each `Ei`
///     `field(L, W)`, `L` that name; a stream or list inside a form the
///     person writes: submitted as a question of its own and drawn under the
///     form, its entry `question(L, W)` and no field of the form; a union of
///     tuples: a menu of forms, `menu([W1, ..., Wn])`, each alternative's
///     chip naming its functor, and its arity where two share a functor
///     (Remark "Construct Families");
///   - a value the program writes: shown and not edited, `shown` where it is
///     a constant or a primitive, and otherwise by the widget its type's
///     constructors build --- a tuple a form of shown fields, each labelled
///     by the name of its declared type, a tuple inside it a form of its own
///     set in under a rule, a union a menu, a stream `thread(W)` where its
///     elements are tuples (vGLP #8 Cowork, 2026-10-13 08:15 UTC); a list the
///     program writes, with a choice coming back: a picker, `picker`;
///   - a stream the person writes: the widget of its element type, kept
///     open, one element per submission, `input_box(W)`; a list the person
///     writes: the same, with a button that ends the list, `input_list(W)`,
///     the button granting [listEnd], `[end]`; a stream the program writes:
///     a thread, `thread`, and one whose elements hold questions,
///     `thread(W)`, each element drawn as it arrives by `W`, the widget of
///     its type, each question in it by the field of its position (vGLP #8
///     Cowork, 2026-10-11 15:47 UTC, item 2);
///   - a recursive type, "a named type in it is recursive only if it has no
///     mode inversion" (vGLP 092c9fe, Definition "Volitional Procedure,
///     Interactive Type"), so written whole by the program or whole by the
///     person: its widget is finite by a reference back to itself, `rec(T,
///     W)` binding the type's name `T` to its widget `W`, within which
///     `ref(T)` is `T` again (bridge.dart, [recCtor], [refCtor],
///     [unfoldWidget]); a form's field drawn by either is "a field of a
///     recursive type drawn when the person opens it" (Definition "Default
///     Widget"), drawn closed, with the button that opens it, in the
///     person's form and in the program's alike, so that the widget unfolds
///     only as far as the person goes and every finite answer is formed by
///     finitely many acts; at the root of a question, or as the element of
///     a stream or a list, `rec(T, W)` is drawn at once as `W`;
///   - a label the widget declaration gives a constructor, `label(S, W)`:
///     `W` drawn with `S` in place of the name of its type --- its form's
///     heading, its button's constant, its item in a menu --- and in a row
///     of buttons `label(S, C)`, the button granting `C` drawn as `S`; a
///     field the declaration names carries the name in its entry,
///     `field(S, W)` (vGLP 1126f4f, Section 6.2, "The words a platform
///     shows": "a widget term carries a label beside each constructor of
///     Definition Default Widget.  A construct family draws the label it is
///     given, and the name of the type where it is given none"; bridge.dart,
///     [labelCtor]).
///
/// A widget a declaration names (`T =::= W`) is drawn as `named(W, D)`, `W`
/// a constant naming a Dart widget and `D` the default widget of `T`: "It is
/// drawn with the default widget of its type beside its name, from which it
/// reads the type's constructors ... In the grassroots app, W names a Dart
/// widget: the construct family draws it, and its type fixes the terms it
/// forms" (vGLP 92e6d3b, Section 6.2, the paragraph after Proposition
/// "Default Widgets"; Section 6.3, the type `Widget`).  The family looks `W`
/// up in [ConstructFamily.named], the grassroots app's in
/// `named_widgets.dart`, and hands it `D` with the view, and with the last
/// value drawn on construct 0, the view of construct 0's latest draw: "A
/// declared widget is drawn also with the last value drawn on construct 0,
/// and is drawn again when that value changes, so that a request form can
/// show the state the program last wrote to its person" (vGLP e924f73,
/// Section 6.2, the paragraph after Proposition "Default Widgets").  It is
/// drawn again whenever construct 0 is, the screen being drawn again on every
/// draw the bridge reads (agent_surface.dart).  A `W` the family
/// lacks is drawn by `D`, the default widget of its type, with `W` named in
/// a small note above it; so is a declared widget in the editor of a form
/// the person writes, where a named widget draws no field.  An unknown
/// widget other than these is drawn as such, named, and takes no input:
/// nothing stands in for it.
///
/// The person's input is returned raw: a button grants its constant, a text
/// field a `String`, a number field an `Integer` or a `Real` as typed, a peer
/// field the identifier typed, a form the tuple of its fields --- `[]` at a question
/// of its own, which the form's answer leaves open --- a menu the
/// alternative chosen, and a list's end button [listEnd], `[end]`.  The
/// construct process forms the answer from it, and refuses one that forms no
/// term of the question's type; the family checks no type.
library;

import 'package:flutter/material.dart';

import 'typed_before.dart';
import 'bridge.dart';
import 'named_widgets.dart';
import 'home_actions.dart';
import 'people_card.dart';
import 'people_home.dart';
import 'plain_look.dart';
import 'tab_screen.dart';
import 'term.dart';
import 'ttt_widgets.dart';
import 'ward_consent.dart';

/// A widget a declaration names, `named(W, D)`: drawn over the construct's
/// view at position [at], with [dflt], `D`, the default widget of its type,
/// from which it reads the type's constructors, and with [output], the last
/// value drawn on construct 0, the view of its latest draw, or null where
/// construct 0 has not been drawn; its input granted through [grant] at the
/// question's path.
typedef NamedWidgetBuilder = Widget Function(
    BuildContext context,
    OpenConstruct construct,
    GTerm dflt,
    GTerm view,
    List<int> at,
    void Function(GTerm path, GTerm raw) grant,
    GTerm? output);

/// A widget a declaration names that also draws, where it chooses, the
/// default widget of its type, [byDefault]: as home's request question,
/// whose rarer acts stay under More (home_actions.dart).
typedef NamedWidgetWithDefault = Widget Function(
    BuildContext context,
    OpenConstruct construct,
    GTerm dflt,
    GTerm view,
    List<int> at,
    void Function(GTerm path, GTerm raw) grant,
    GTerm? output,
    Widget byDefault);

/// The layout of the open constructs of a screen, where a family has one for
/// them, and null where it draws them as a list: "A question's type fixes a
/// construct's semantic content ... and nothing of its layout" (vGLP, Remark
/// "Construct Families").  [grant] grants the person's raw input at the
/// question at a path of construct `Id`.
typedef ScreenLayout = Widget? Function(
    List<OpenConstruct> constructs,
    ConstructFamily family,
    void Function(int id, GTerm path, GTerm raw) grant);

/// A construct family: the default widgets, drawn below, the named widgets a
/// declaration may choose among, and the layout of a screen's constructs.
class ConstructFamily {
  /// The Dart widget each declared widget names, by the functor and arity of
  /// the term `W` of its declaration, `social_menu/1` ([namedKey]).
  final Map<String, NamedWidgetBuilder> named;

  /// The declared widgets that draw the default widget of their type too,
  /// by the same key as [named].
  final Map<String, NamedWidgetWithDefault> namedWithDefault;

  /// The screen's layout of its constructs, where the family has one for
  /// them; null, or a null layout, draws them as a list, the questions first
  /// and construct 0 under them (agent_surface.dart).
  final ScreenLayout? screen;

  const ConstructFamily(
      {this.named = const {}, this.namedWithDefault = const {}, this.screen});

  /// The grassroots app's family: the default widgets; the named widgets `approval_sentence`, the approval question of a canonical CVA platform as one sentence for the attempt's class and two buttons labelled for it, `last_state`, the last state a canonical platform's agent wrote, and `social_menu`, the request question of the apps of GSC's contracts drawn in their tabs (named_widgets.dart); and the screen of tabs, Friends and Groups, where a construct is drawn by `last_state` or `social_menu` (tab_screen.dart).
  /// Since 2026-12-19: and `people_home`, home's output, each person's status listed once beside the thread of notices (people_home.dart).
  static const ConstructFamily standard = ConstructFamily(named: {
    approvalSentenceKey: approvalSentence,
    lastStateKey: lastState,
    socialMenuKey: socialMenu,
    peopleHomeKey: peopleHome,
    tttBoardKey: tttBoard,
    tttAgainKey: tttAgain,
    tttGamesKey: tttGames,
    wardConsentKey: wardConsent,
    peopleCardKey: peopleCard,
  }, namedWithDefault: {
    homeActionsKey: homeActions,
  }, screen: tabbedScreen);
}

/// The key of construct [id] on screen.
ValueKey<String> constructKey(int id) => ValueKey('construct:$id');

/// The key of the [kind] widget of construct [id] at position [at], the
/// path of argument indices from the root of the construct's term.
ValueKey<String> nodeKey(int id, String kind, List<int> at) =>
    ValueKey('$id:$kind:${pathText(at)}');

/// The key of the submit button of the question at [at] of construct [id].
ValueKey<String> submitKey(int id, List<int> at) =>
    ValueKey('$id:submit:${pathText(at)}');

/// The key of the button that ends the list at [at] of construct [id].
ValueKey<String> endKey(int id, List<int> at) =>
    ValueKey('$id:end:${pathText(at)}');

/// The key of the button that opens the field of a recursive type at [at]
/// of construct [id], drawn closed until the person opens it.
ValueKey<String> openKey(int id, List<int> at) =>
    ValueKey('$id:open:${pathText(at)}');

/// A path as the boundary writes it, `[]`, `[2]`, `[1, 2]`.
String pathText(List<int> at) => '[${at.join(', ')}]';

/// The position of element [k], from 0, of the list at [at]: a list cell is
/// `'.'(H, T)`, its element at its argument 1 and its tail at its argument 2,
/// so [at] with 2 for each element before it and then 1 (vGLP, Definition
/// "Construct Process": each question "at its path from the root of the
/// interactive variable's term"; `glp_runtime/lib/vglp/constructs.dart`,
/// `_presentSeq`).
List<int> elementAt(List<int> at, int k) =>
    [...at, for (var j = 0; j < k; j++) 2, 1];

/// Values put into the editor of the question at [at] of [construct] without
/// granting them: the person sees them in the editor, may change them, and
/// grants them only by the question's own submit button, as if she had typed
/// them.  [alternatives] chooses an alternative of each menu, by the menu's
/// position ([pathText]) and the alternative's index among the menu's; [texts]
/// is the text of each text, number and peer field, by its position.  The
/// editor at [at] is cleared before they are put in, so a fill with neither
/// empties it.  Each fill is put in once, by the identity of the object, so a
/// later fill replaces an earlier one (act_proposal.dart).
class EditorFill {
  final OpenConstruct construct;
  final List<int> at;
  final Map<String, int> alternatives;
  final Map<String, String> texts;
  const EditorFill(
      {required this.construct,
      required this.at,
      this.alternatives = const {},
      this.texts = const {}});
}

/// The fill the construct views under it put into their editors, where it
/// is of their construct ([EditorFill]); with none above it, a construct view
/// fills nothing.
class EditorFills extends InheritedNotifier<ValueNotifier<EditorFill?>> {
  const EditorFills(
      {super.key, required ValueNotifier<EditorFill?> fill, required super.child})
      : super(notifier: fill);

  /// The fill above [context], read as a dependency, or null.
  static EditorFill? of(BuildContext context) => context
      .dependOnInheritedWidgetOfExactType<EditorFills>()
      ?.notifier
      ?.value;
}

/// One construct, drawn by [family] from its widget and view.
class ConstructView extends StatefulWidget {
  final OpenConstruct construct;
  final ConstructFamily family;

  /// The person's raw input at the question at a path of the construct.
  final void Function(GTerm path, GTerm raw) grant;

  /// The last value drawn on construct 0, the view of its latest draw, with
  /// which a declared widget is drawn; null where construct 0 has not been
  /// drawn.
  final GTerm? output;

  /// Whether the construct is drawn on a card of its own; a layout that
  /// draws it as the body of a tab draws it without one (tab_screen.dart).
  final bool card;

  const ConstructView({
    super.key,
    required this.construct,
    required this.grant,
    this.family = ConstructFamily.standard,
    this.output,
    this.card = true,
  });

  @override
  State<ConstructView> createState() => _ConstructViewState();
}

class _ConstructViewState extends State<ConstructView> {
  /// The text of each text, number and peer field, by position.
  final Map<String, TextEditingController> _texts = {};

  /// The choice made in each row of buttons and each menu inside a form,
  /// by position.
  final Map<String, GTerm> _chosen = {};

  /// The alternative chosen in each menu, by position.
  final Map<String, int> _alternative = {};

  /// The fields of a recursive type the person has opened, by position
  /// (bridge.dart, [recursiveWidget]).
  final Set<String> _opened = {};

  int get _id => widget.construct.id;

  /// The last fill put into the editors ([EditorFills]).
  EditorFill? _filled;

  @override
  void didChangeDependencies() {
    super.didChangeDependencies();
    _fill(EditorFills.of(context));
  }

  /// Put [f] into the editors, where it is a fill not yet put in and of this
  /// construct; nothing is granted.
  void _fill(EditorFill? f) {
    if (f == null || identical(f, _filled)) return;
    if (!identical(f.construct, widget.construct)) return;
    _filled = f;
    _clear(f.at);
    _alternative.addAll(f.alternatives);
    f.texts.forEach((k, v) => _text(k).text = v);
  }

  @override
  void dispose() {
    for (final c in _texts.values) {
      c.dispose();
    }
    super.dispose();
  }

  @override
  Widget build(BuildContext context) {
    final c = widget.construct;
    if (!widget.card) {
      return Padding(
        padding: const EdgeInsets.fromLTRB(16, 8, 16, 8),
        child: _node(c.widget, c.view, const []),
      );
    }
    return Card(
      margin: const EdgeInsets.fromLTRB(12, 6, 12, 6),
      elevation: 1,
      child: Padding(
        padding: const EdgeInsets.fromLTRB(14, 12, 14, 12),
        child: _node(c.widget, c.view, const []),
      ),
    );
  }

  // === A position of the view ==============================================

  /// The widget [w] over the view [v] at position [at]: a question where the
  /// view marks one, `input(P)`; a position the program has not yet written
  /// whole where it marks one pending, `pending(P)`; and otherwise what the
  /// program wrote.  [recs] binds the names of the recursive types whose
  /// widgets [w] is within, `rec(T, W)` above it, for the `ref(T)` in it
  /// (bridge.dart, [unfoldWidget]).
  Widget _node(GTerm w, GTerm v, List<int> at,
      [Map<String, GTerm> recs = const {}]) {
    final u = unfoldWidget(w, recs);
    if (u == null) return _undrawable(w, at);
    final (w1, recs1) = u;
    final p = questionAt(v);
    if (p != null) {
      return _question(
          w1, p, [for (final i in p.items) (i as GInt).value], recs1);
    }
    final q = pendingAt(v);
    if (q != null) return _pending(w1, q);
    return _shown(w1, v, at, recs1);
  }

  /// The widget position at `P` that the program has not yet written whole,
  /// `pending(P)`, drawn by [w], the widget of its type: a placeholder naming
  /// the form where [w] is one, taking no input, and drawn again once the
  /// program writes the position.
  Widget _pending(GTerm w, GList p) {
    final at = [for (final i in p.items) (i as GInt).value];
    // A declared widget's placeholder is its type's: the default widget D
    // of named(W, D) names the form.
    final named = namedWidget(w);
    if (named != null) w = named.$2;
    // A labelled form's placeholder names it by its label.
    final label = labelledWidget(w)?.$1;
    w = unlabelled(w);
    final (kind0, ws0) = ctorArgs(w);
    final (kind, ws) =
        kind0 == recCtor && ws0.length == 2 ? ctorArgs(ws0[1]) : (kind0, ws0);
    final form =
        kind == 'form' && _isForm(ws) ? label ?? _name(ws[0]) : null;
    return _keyed(
        'pending',
        at,
        Text(form == null ? '\u2026' : '$form \u2026',
            style: TextStyle(
                color: Colors.grey.shade600, fontStyle: FontStyle.italic)));
  }

  /// Since the browser design's Task 10: the words [v] as one line, where
  /// [w], the widget of a word, is a menu of the forms text and person, each
  /// with one field the program writes, `menu([form(text, [field(S,
  /// shown)]), form(person, [field(K, shown)])])`, and [v] holds words
  /// alone, each written whole: each `text(S)` as it is and each `person(K)`
  /// by name ([personName]).  Null otherwise.
  static String? _wordsLine(GTerm w, GList v) {
    final (mk, ms) = ctorArgs(w);
    if (mk != 'menu' || ms.length != 1 || ms[0] is! GList) return null;
    final forms = <String>{};
    for (final a in (ms[0] as GList).items) {
      final (fk, fs) = ctorArgs(a);
      if (fk != 'form' || fs.length != 2 || fs[1] is! GList) return null;
      final fields = (fs[1] as GList).items;
      if (fields.length != 1) return null;
      final (dk, ds) = ctorArgs(fields.single);
      if (dk != 'field' || ds.length != 2 || formatTerm(ds[1]) != 'shown') return null;
      forms.add(ctorArgs(fs[0]).$1);
    }
    if (forms.length != 2 || !forms.contains('text') || !forms.contains('person')) return null;
    final said = StringBuffer();
    for (final e in v.items) {
      if (pendingAt(e) != null) return null;
      switch (ctorArgs(e)) {
        case ('text', [final t]) when pendingAt(t) == null:
          said.write(displayText(t));
        case ('person', [final q]) when pendingAt(q) == null:
          said.write(personName(q));
        default:
          return null;
      }
    }
    return said.toString();
  }

  /// A position the program writes, drawn by its widget; [name], where
  /// given, the label its widget carries, drawn in place of its type's name.
  Widget _shown(GTerm w, GTerm v, List<int> at,
      [Map<String, GTerm> recs = const {}, String? name]) {
    final u = unfoldWidget(w, recs);
    if (u == null) return _undrawable(w, at);
    final (w1, recs1) = u;
    w = w1;
    final (kind, ws) = ctorArgs(w);
    switch (kind) {
      case labelCtor when ws.length == 2:
        return _shown(ws[1], v, at, recs1, displayText(ws[0]));
      case namedCtor when ws.length == 2:
        return _named(w, v, at, (d) => _shown(d, v, at, recs1));
      case 'input_box' || 'input_list'
          when ws.length == 1 && v is GStruct && v.functor == '.':
        // A stream or a list the person writes whose element holds a
        // position the program writes: the elements answered, each drawn by
        // the element's widget, a position not yet written whole pending,
        // then the tail, its box where it is still a question (vGLP, Section
        // 6.3, "The construct process": drawn "again as output arrives inside
        // the person's answers, each position there not yet written whole
        // drawn as pending"; the chat of Section 3).  The k-th element is at
        // the stream's position with k - 1 2s and then 1 at its end.
        final items = <Widget>[];
        GTerm rest = v;
        var cell = at;
        while (rest is GStruct && rest.functor == '.' && rest.args.length == 2) {
          items.add(_node(ws[0], rest.args[0], [...cell, 1], recs1));
          rest = rest.args[1];
          cell = [...cell, 2];
        }
        if (questionAt(rest) != null) items.add(_node(w, rest, cell, recs1));
        return _keyed(
            kind,
            at,
            Column(
              crossAxisAlignment: CrossAxisAlignment.start,
              children: items,
            ));
      case 'shown' when ws.isEmpty:
        return _keyed('shown', at, Text(displayText(v)));
      case 'thread' when ws.isEmpty:
        // Its elements so far, each shown, or pending where the program has
        // not yet written it whole, at the position it carries.
        final items = v is GList ? v.items : [v];
        return _keyed(
            'thread',
            at,
            Column(
              crossAxisAlignment: CrossAxisAlignment.start,
              children: [
                for (final e in items)
                  Padding(
                    padding: const EdgeInsets.symmetric(vertical: 2),
                    child: pendingAt(e) != null
                        ? _pending(const GAtom('shown'), pendingAt(e)!)
                        : Text(displayText(e)),
                  ),
              ],
            ));
      case 'thread' when ws.length == 1 && v is GList && _wordsLine(ws[0], v) != null:
        // Since the browser design's Task 10: a card's words, each text(S)
        // or person(K), which home writes naming a person with her mark
        // (programs/social/graph/core/home.vglp, named/5), drawn as one
        // line, each text as it is and each person by name, as
        // approval_sentence draws an approval question's words
        // (named_widgets.dart; the browser design, "Screens").
        return _keyed('thread', at, Text(_wordsLine(ws[0], v)!));
      case 'thread' when ws.length == 1 && v is GList:
        // A stream or a list the program writes whose elements hold
        // questions: each element drawn by the widget of its type, at its
        // own position --- the path of argument indices through the list
        // cells, 2 for each element before it and then 1 --- and each
        // question in it by the field of its position.
        return _keyed(
            'thread',
            at,
            Column(
              crossAxisAlignment: CrossAxisAlignment.start,
              children: [
                for (var k = 0; k < v.items.length; k++)
                  Padding(
                    padding: const EdgeInsets.symmetric(vertical: 3),
                    child: _node(ws[0], v.items[k], elementAt(at, k), recs1),
                  ),
              ],
            ));
      case 'picker' when ws.isEmpty:
        return _picker(v, at);
      case 'form' when _isForm(ws):
        final entries = _entries(ws);
        final f = _name(ws[0]);
        final (vf, vs) = _viewArgs(v);
        if (vf != f || vs.length != entries.length) break;
        // The form's fields, each labelled, and under them its questions of
        // their own, each drawn once the form's answer leaves it open.
        // A shown scalar sits beside its label, on one line; anything else
        // under it.  A field of a recursive type is drawn when the person
        // opens it.
        Widget entry(int i) {
          final w = entries[i].widget;
          final atI = [...at, i + 1];
          if (recursiveWidget(w) && !_opened.contains(pathText(atI))) {
            return Padding(
                padding: const EdgeInsets.symmetric(vertical: 3),
                child: _closed(entries[i].label, atI));
          }
          final node = _node(w, vs[i], atI, recs1);
          final scalar = w is GAtom && w.name == 'shown';
          return Padding(
            padding: const EdgeInsets.symmetric(vertical: 3),
            child: scalar
                ? Row(
                    crossAxisAlignment: CrossAxisAlignment.baseline,
                    textBaseline: TextBaseline.alphabetic,
                    children: [
                      Text(plainWords(entries[i].label),
                          style: const TextStyle(fontSize: 12)),
                      const SizedBox(width: 8),
                      Flexible(child: node),
                    ],
                  )
                : _labelled(entries[i].label, node),
          );
        }
        // "a form headed by its functor" (vGLP f9b63d6, Definition "Widget
        // Declaration, Default Widget"), as the person's form is headed in
        // its editor: the heading, then the fields.
        final fields = Column(
          crossAxisAlignment: CrossAxisAlignment.start,
          children: [
            _keyed('heading', at, _heading(name ?? f)),
            for (var i = 0; i < entries.length; i++)
              if (!entries[i].own) entry(i),
            for (var i = 0; i < entries.length; i++)
              if (entries[i].own) entry(i),
          ],
        );
        // A form inside the construct's term --- a tuple the program wrote
        // inside a tuple, or an element of a thread --- is set in under a
        // rule, so that its fields read as its own and not its parent's.
        return _keyed(
            'form',
            at,
            at.isEmpty
                ? fields
                : Container(
                    padding: const EdgeInsets.only(left: 10),
                    decoration: BoxDecoration(
                        border: Border(
                            left: BorderSide(
                                color: Colors.grey.shade400, width: 2))),
                    child: fields,
                  ));
      case 'menu' when ws.length == 1 && ws[0] is GList:
        // The program wrote one alternative: its form, where one has its
        // functor and arity, or a value shown.
        final (vf, vs) = _viewArgs(v);
        final alts = (ws[0] as GList).items;
        for (final a in alts) {
          final (ak, aws) = ctorArgs(unlabelled(a));
          if (ak == 'form' &&
              _isForm(aws) &&
              _name(aws[0]) == vf &&
              _entries(aws).length == vs.length) {
            return _keyed('menu', at, _shown(a, v, at, recs1));
          }
        }
        if (alts.any((a) => a is GAtom && a.name == 'shown')) {
          return _keyed('menu', at, Text(displayText(v)));
        }
      // A position the person has answered, inside a form whose answer left
      // a question of its own open: the answer, shown and no more edited.
      case 'text' || 'number' || 'peer' when ws.isEmpty:
        return _keyed('shown', at, Text(displayText(v)));
      case 'button' || 'buttons' || 'input_box' || 'input_list'
          when ws.length == 1:
        return _keyed('shown', at, Text(displayText(v)));
    }
    return _undrawable(w, at);
  }

  /// A picker: the list the program writes, each element a button granting
  /// itself at the choice's position, an element the program has not yet
  /// written whole drawn pending and granting nothing.
  Widget _picker(GTerm v, List<int> at) {
    final (_, args) = ctorArgs(v);
    GList? list;
    GList? choice;
    for (final a in args) {
      final p = questionAt(a);
      if (p != null) {
        choice = p;
      } else if (a is GList) {
        list = a;
      }
    }
    if (args.length != 2 || list == null || choice == null) {
      return _undrawable(const GAtom('picker'), at);
    }
    final p = choice;
    return _keyed(
        'picker',
        at,
        Wrap(
          spacing: 8,
          runSpacing: 4,
          children: [
            for (final e in list.items)
              if (pendingAt(e) != null)
                _pending(const GAtom('shown'), pendingAt(e)!)
              else
                OutlinedButton(
                  onPressed: () => widget.grant(p, e),
                  child: Text(displayText(e)),
                ),
          ],
        ));
  }

  // === A question ==========================================================

  /// The question at path [at], drawn by its widget [w]; [name], where
  /// given, the label its widget carries.
  Widget _question(GTerm w, GList p, List<int> at,
      [Map<String, GTerm> recs = const {}, String? name]) {
    final u = unfoldWidget(w, recs);
    if (u == null) return _undrawable(w, at);
    final (w1, recs1) = u;
    w = w1;
    final (kind, ws) = ctorArgs(w);
    switch (kind) {
      case labelCtor when ws.length == 2:
        return _question(ws[1], p, at, recs1, displayText(ws[0]));
      case namedCtor when ws.length == 2:
        return _named(
            w, questionView(p), at, (d) => _question(d, p, at, recs1));
      case 'button' when ws.length == 1:
        final (shows, c) = buttonOf(ws[0]);
        return _keyed('button', at,
            _button(name ?? shows, () => widget.grant(p, c)));
      case 'buttons' when ws.length == 1 && ws[0] is GList:
        return _keyed(
            'buttons',
            at,
            Wrap(spacing: 8, runSpacing: 4, children: [
              for (final (shows, c) in [
                for (final b in (ws[0] as GList).items) buttonOf(b)
              ])
                _button(shows, () => widget.grant(p, c)),
            ]));
      case 'input_box' when ws.length == 1:
        // The widget of the element type, kept open: each submission grants
        // one element at the stream's own position, and the box clears for
        // the next.
        final (ek, _) = ctorArgs(unlabelled(ws[0]));
        if (ek == 'button' || ek == 'buttons') {
          return _keyed('input_box', at, _question(ws[0], p, at, recs1));
        }
        return _keyed('input_box', at,
            _submitting(ws[0], p, at, keepOpen: true, recs: recs1));
      case 'input_list' when ws.length == 1:
        // The same, with a button that ends the list: it grants [end], the
        // list's end (listEnd), at the list's position.
        final (ek, _) = ctorArgs(unlabelled(ws[0]));
        return _keyed(
            'input_list',
            at,
            Column(
              crossAxisAlignment: CrossAxisAlignment.start,
              children: [
                if (ek == 'button' || ek == 'buttons')
                  _question(ws[0], p, at, recs1)
                else
                  _submitting(ws[0], p, at, keepOpen: true, recs: recs1),
                const SizedBox(height: 6),
                Align(
                  alignment: Alignment.centerRight,
                  child: OutlinedButton(
                    key: endKey(_id, at),
                    onPressed: () => widget.grant(p, listEnd),
                    child: const Text('End'),
                  ),
                ),
              ],
            ));
      case 'text' || 'number' || 'peer' when ws.isEmpty:
        return _submitting(w, p, at, keepOpen: false, recs: recs1, name: name);
      case 'form' when _isForm(ws):
        return _submitting(w, p, at, keepOpen: false, recs: recs1, name: name);
      case 'menu' when ws.length == 1 && ws[0] is GList:
        return _submitting(w, p, at, keepOpen: false, recs: recs1, name: name);
    }
    return _undrawable(w, at);
  }

  /// A question answered by a submission: its editor and a button granting
  /// what the editor holds, enabled once it holds an input of the widget.
  Widget _submitting(GTerm w, GList p, List<int> at,
      {required bool keepOpen,
      Map<String, GTerm> recs = const {},
      String? name}) {
    final value = _value(w, at, recs);
    return Column(
      crossAxisAlignment: CrossAxisAlignment.start,
      children: [
        _editor(w, at, null, recs, name),
        const SizedBox(height: 6),
        Align(
          alignment: Alignment.centerRight,
          child: ElevatedButton(
            key: submitKey(_id, at),
            onPressed: value == null
                ? null
                : () {
                    _recordTyped(at);
                    widget.grant(p, value);
                    if (keepOpen) setState(() => _clear(at));
                  },
            child: Text(keepOpen ? 'Send' : 'Submit'),
          ),
        ),
      ],
    );
  }

  // === Editors: the person's input before it is submitted ==================

  /// The editor of widget [w] at position [at], labelled [label] where it
  /// is a field of a form, by the name its declaration gives the field or
  /// else the name of the field's declared type; [name], where given, the
  /// label the widget carries, drawn in place of its type's name.
  Widget _editor(GTerm w, List<int> at, String? label,
      [Map<String, GTerm> recs = const {}, String? name]) {
    final u = unfoldWidget(w, recs);
    if (u == null) return _undrawable(w, at);
    final (w1, recs1) = u;
    w = w1;
    if (programWrites(w, recs1)) {
      // A position the program writes inside the person's answer: "a fresh
      // writer at a position the program writes, which the form shows and
      // does not edit" (vGLP, Proposition "Default Widgets", its proof); it
      // is drawn pending, the program not having written it.
      return _labelled(label,
          _pending(w, GList([for (final i in at) GInt(i)])));
    }
    final (kind, ws) = ctorArgs(w);
    final k = pathText(at);
    switch (kind) {
      case labelCtor when ws.length == 2:
        return _editor(ws[1], at, label, recs1, displayText(ws[0]));
      case namedCtor when ws.length == 2:
        // A declared widget inside a form the person writes: a named widget
        // draws a question or a value, and no field of a form, so the field
        // is edited by D, the default widget of its type, its name noted.
        final (name, d) = namedWidget(w)!;
        return _keyed(
            'named',
            at,
            Column(
              crossAxisAlignment: CrossAxisAlignment.start,
              children: [_note(name, at), _editor(d, at, label, recs1)],
            ));
      case 'text' || 'number' || 'peer' when ws.isEmpty:
        return _keyed(
            kind,
            at,
            Column(crossAxisAlignment: CrossAxisAlignment.start, children: [
              TextField(
                controller: _text(k),
                keyboardType: kind == 'number'
                    ? const TextInputType.numberWithOptions(
                        signed: true, decimal: true)
                    : TextInputType.text,
                decoration: InputDecoration(
                    labelText: label == null ? null : plainWords(label),
                    isDense: true),
                onChanged: (_) => setState(() {}),
              ),
              // The values typed in this field before, offered again (typed_before.dart; vGLP, Section 6.2, Remark "Construct Families").
              if (kind != 'peer')
                typedBeforeChips(_beforeKey(kind, label, at), _text(k),
                    keyOf: (v) => ValueKey('$_id:before:${pathText(at)}:$v'),
                    onPicked: () => setState(() {})),
            ]));
      case 'button' when ws.length == 1:
        return _keyed('button', at,
            _labelled(label,
                Chip(label: Text(plainWords(name ?? buttonOf(ws[0]).$1)))));
      case 'buttons' when ws.length == 1 && ws[0] is GList:
        final chosen = _chosen[k];
        return _keyed(
            'buttons',
            at,
            _labelled(label, Wrap(spacing: 8, children: [
              for (final (shows, c) in [
                for (final b in (ws[0] as GList).items) buttonOf(b)
              ])
                ChoiceChip(
                  label: Text(plainWords(shows)),
                  selected: chosen != null && formatTerm(chosen) == formatTerm(c),
                  onSelected: (_) => setState(() => _chosen[k] = c),
                ),
            ])));
      case 'form' when _isForm(ws):
        // Its fields, each labelled by the name of its declared type; a
        // question of its own is no field, and is drawn under the form once
        // the form's answer leaves it open; a field of a recursive type is
        // drawn when the person opens it.
        final entries = _entries(ws);
        return _keyed(
            'form',
            at,
            _labelled(
                label,
                Column(
                  crossAxisAlignment: CrossAxisAlignment.start,
                  children: [
                    _keyed('heading', at, _heading(name ?? _name(ws[0]))),
                    for (var i = 0; i < entries.length; i++)
                      if (!entries[i].own)
                        Padding(
                          padding: const EdgeInsets.only(top: 4),
                          child: recursiveWidget(entries[i].widget) &&
                                  !_opened.contains(pathText([...at, i + 1]))
                              ? _closed(entries[i].label, [...at, i + 1])
                              : _editor(entries[i].widget, [...at, i + 1],
                                  entries[i].label, recs1),
                        ),
                  ],
                )));
      case 'menu' when ws.length == 1 && ws[0] is GList:
        final alts = (ws[0] as GList).items;
        final chosen = _alternative[k];
        return _keyed(
            'menu',
            at,
            Column(
              crossAxisAlignment: CrossAxisAlignment.start,
              children: [
                Wrap(spacing: 8, children: [
                  for (var i = 0; i < alts.length; i++)
                    ChoiceChip(
                      label: Text(plainWords(_alternativeLabel(alts, i))),
                      selected: chosen == i,
                      // Another alternative is another form: what was
                      // typed into the last one goes with it.
                      onSelected: (_) => setState(() {
                        _clear(at);
                        _alternative[k] = i;
                      }),
                    ),
                ]),
                if (chosen != null &&
                    (ctorArgs(unlabelled(alts[chosen])).$1 == 'form' ||
                        recursiveWidget(alts[chosen])))
                  Padding(
                    padding: const EdgeInsets.only(top: 6),
                    child: _editor(alts[chosen], at, label, recs1),
                  ),
              ],
            ));
    }
    return _undrawable(w, at);
  }

  /// The input the editor of [w] at [at] holds, or null where it holds none
  /// that the widget forms.
  GTerm? _value(GTerm w, List<int> at, [Map<String, GTerm> recs = const {}]) {
    final u = unfoldWidget(w, recs);
    if (u == null) return null;
    final (w1, recs1) = u;
    w = w1;
    // A position the program writes: hole, the raw input holding it there,
    // the construct process putting a fresh writer in its place
    // (glp_runtime/lib/vglp/constructs.dart, skel_N and fill_N).
    if (programWrites(w, recs1)) return holeMark;
    final (kind, ws) = ctorArgs(w);
    final k = pathText(at);
    switch (kind) {
      case labelCtor when ws.length == 2:
        return _value(ws[1], at, recs1);
      case namedCtor when ws.length == 2:
        return _value(namedWidget(w)!.$2, at, recs1);
      case 'text' when ws.isEmpty:
        return GString(_text(k).text);
      case 'number' when ws.isEmpty:
        final s = _text(k).text.trim();
        final i = int.tryParse(s);
        if (i != null) return GInt(i);
        final d = double.tryParse(s);
        return d == null || !d.isFinite ? null : GReal(d);
      case 'peer' when ws.isEmpty:
        final s = _text(k).text.trim();
        return _identifier.hasMatch(s) ? GAtom(s) : null;
      case 'button' when ws.length == 1:
        return buttonOf(ws[0]).$2;
      case 'buttons' when ws.length == 1:
        return _chosen[k];
      case 'form' when _isForm(ws):
        final entries = _entries(ws);
        final values = <GTerm>[];
        for (var i = 0; i < entries.length; i++) {
          if (entries[i].own) {
            // A question of its own: no input here, the form's answer
            // leaving it open.
            values.add(const GList([]));
            continue;
          }
          // A field of a recursive type the person has not opened holds no
          // input.
          if (recursiveWidget(entries[i].widget) &&
              !_opened.contains(pathText([...at, i + 1]))) {
            return null;
          }
          final v = _value(entries[i].widget, [...at, i + 1], recs1);
          if (v == null) return null;
          values.add(v);
        }
        return GStruct(_name(ws[0]), values);
      case 'menu' when ws.length == 1 && ws[0] is GList:
        final chosen = _alternative[k];
        if (chosen == null) return null;
        return _value((ws[0] as GList).items[chosen], at, recs1);
    }
    return null;
  }

  /// An agent identifier: a name, or a key, the hex string `Key` carries
  /// (programs/self.glp, `Key ::= String`) --- letters, digits and `_`, and
  /// nothing else.
  static final RegExp _identifier = RegExp(r'^[A-Za-z0-9_]+$');

  /// Clear every editor at [at] and below it, for the next submission.
  void _clear(List<int> at) {
    final own = pathText(at);
    final prefix = '${own.substring(0, own.length - 1)}, ';
    bool under(String k) =>
        at.isEmpty || k == own || k.startsWith(prefix);
    for (final e in _texts.entries) {
      if (under(e.key)) e.value.clear();
    }
    _chosen.removeWhere((k, _) => under(k));
    _alternative.removeWhere((k, _) => under(k));
    // The fields of recursive types below [at] close again; one at [at]
    // itself stays open, its menu choosing within it.
    _opened.removeWhere((k) => k != own && under(k));
  }

  TextEditingController _text(String k) =>
      _texts.putIfAbsent(k, TextEditingController.new);

  /// The text fields drawn, by the key of their text, each with its
  /// position and the key its typed values are kept by.
  final Map<String, (List<int>, String)> _beforeKeys = {};

  /// The key the values typed in a text field are kept by: its kind and its
  /// label, the same each time a construct of its question draws it.
  String _beforeKey(String kind, String? label, List<int> at) {
    final b = 'construct:$kind:${label ?? pathText(at)}';
    _beforeKeys[pathText(at)] = (List.of(at), b);
    return b;
  }

  /// Record the texts of the fields at [at] and under it, at a submission.
  void _recordTyped(List<int> at) {
    for (final e in _beforeKeys.entries) {
      final (pos, b) = e.value;
      if (pos.length < at.length) continue;
      var under = true;
      for (var i = 0; i < at.length; i++) {
        if (pos[i] != at[i]) under = false;
      }
      if (!under) continue;
      final c = _texts[e.key];
      if (c != null) TypedBefore.record(b, c.text);
    }
  }

  // === Pieces ==============================================================

  /// A button showing [shows]: its constant, or the label it carries.
  Widget _button(String shows, VoidCallback onPressed) => ElevatedButton(
        onPressed: onPressed,
        child: Text(plainWords(shows)),
      );

  /// A field of a recursive type the person has not opened, at [at]: its
  /// label and the button that opens it, on which the field is drawn by its
  /// widget --- "a field of a recursive type drawn when the person opens it"
  /// (vGLP, Definition "Default Widget") --- so that the widget of a
  /// recursive type, finite by its reference back to itself (bridge.dart,
  /// [recCtor] and [refCtor]), unfolds only as far as the person goes.
  Widget _closed(String? label, List<int> at) => _keyed(
      'closed',
      at,
      Row(children: [
        if (label != null)
          Text(plainWords(label), style: const TextStyle(fontSize: 12)),
        if (label != null) const SizedBox(width: 8),
        OutlinedButton(
          key: openKey(_id, at),
          onPressed: () => setState(() => _opened.add(pathText(at))),
          child: const Text('Open'),
        ),
      ]));

  /// A declared widget, `named(W, D)`, over the view [v] at [at]: the
  /// family's widget `W`, handed `D`, the default widget of its type, with
  /// the view and the last value drawn on construct 0; where the family lacks
  /// `W`, [byDefault] draws it by `D`, with `W` named in a small note above
  /// it.
  Widget _named(GTerm w, GTerm v, List<int> at,
      Widget Function(GTerm d) byDefault) {
    final (name, d) = namedWidget(w)!;
    final bd = widget.family.namedWithDefault[namedKey(w)];
    if (bd != null) {
      return KeyedSubtree(
          key: nodeKey(_id, name, at),
          child: bd(context, widget.construct, d, v, at, widget.grant,
              widget.output, byDefault(d)));
    }
    final b = widget.family.named[namedKey(w)];
    if (b != null) {
      return KeyedSubtree(
          key: nodeKey(_id, name, at),
          child: b(context, widget.construct, d, v, at, widget.grant,
              widget.output));
    }
    return _keyed(
        'named',
        at,
        Column(
          crossAxisAlignment: CrossAxisAlignment.start,
          children: [_note(name, at), byDefault(d)],
        ));
  }

  /// The small note naming a declared widget [name] at [at] drawn by the
  /// default widget of its type.
  Widget _note(String name, List<int> at) => _keyed('note', at,
      Text(name, style: TextStyle(fontSize: 11, color: Colors.grey.shade600)));

  /// A widget this family does not have: named, and taking no input.
  Widget _undrawable(GTerm w, List<int> at) => _keyed(
      'undrawable',
      at,
      Text('No widget ${formatTerm(w)} in this construct family',
          style: TextStyle(color: Colors.red.shade700)));

  Widget _keyed(String kind, List<int> at, Widget child) =>
      KeyedSubtree(key: nodeKey(_id, kind, at), child: child);

  /// A form, `form(F, [E1, ..., En])`, each entry `field(L, W)` or
  /// `question(L, W)`.
  static bool _isForm(List<GTerm> ws) =>
      ws.length == 2 &&
      ws[1] is GList &&
      (ws[1] as GList).items.every((e) {
        final (k, es) = ctorArgs(e);
        return (k == 'field' || k == 'question') && es.length == 2;
      });

  /// The entries of a form, one per argument: its label, the name of the
  /// argument's declared type; its widget; and whether it is a question of
  /// its own, `question(L, W)`, and no field of the form.
  static List<({String label, GTerm widget, bool own})> _entries(
          List<GTerm> ws) =>
      [
        for (final e in (ws[1] as GList).items)
          (
            label: displayText(ctorArgs(e).$2[0]),
            widget: ctorArgs(e).$2[1],
            own: ctorArgs(e).$1 == 'question',
          )
      ];

  /// A form's heading, its functor (vGLP f9b63d6, Definition "Widget
  /// Declaration, Default Widget": "a tuple: a form headed by its functor").
  static Widget _heading(String functor) => Text(plainWords(functor),
      style: const TextStyle(fontWeight: FontWeight.bold));

  /// [child] under [label], where there is one.
  static Widget _labelled(String? label, Widget child) => label == null
      ? child
      : Column(
          crossAxisAlignment: CrossAxisAlignment.start,
          children: [
            Text(plainWords(label), style: const TextStyle(fontSize: 12)),
            child,
          ],
        );

  /// The functor a form names.
  static String _name(GTerm f) => ctorArgs(f).$1;

  /// The functor and arguments of a view a form is drawn over, a list among
  /// them as the list cell `'.'(H, T)` it is: a draw naming `form('.', [Wh,
  /// Wt])` is drawn over the list the program wrote, which reaches the screen
  /// whole (isolate_protocol.dart, `screenTermOf`) and is a [GList] there
  /// where it ends in [].  The compilation emits no such widget: a list cell
  /// occurs in an interactive type only as a Stream's or a List's, one
  /// outside them refused (vGLP, Definition "Volitional Procedure,
  /// Interactive Type"; vGLP #7 Cowork, 2026-10-11 14:31 UTC, item 2).
  static (String, List<GTerm>) _viewArgs(GTerm v) =>
      v is GList && v.items.isNotEmpty
          ? ('.', [v.items.first, GList(v.items.sublist(1))])
          : ctorArgs(v);

  /// What the menu's alternative [i] of [alts] is called: its form's
  /// functor, and its arity where another of its forms has that functor
  /// (Remark "Construct Families"; vGLP #6 Cowork, 2026-10-11 12:55 UTC,
  /// item 3, Q3); or its button's constant.
  static String _alternativeLabel(List<GTerm> alts, int i) {
    // A labelled alternative is called by its label (vGLP 1126f4f, Section
    // 6.2: "A construct family draws the label it is given").
    final l = labelledWidget(alts[i]);
    if (l != null) return l.$1;
    final (k, ws) = ctorArgs(alts[i]);
    if (k == 'form' && _isForm(ws)) {
      final f = _name(ws[0]);
      final shared = alts.where((a) {
        final (ak, aws) = ctorArgs(unlabelled(a));
        return ak == 'form' && _isForm(aws) && _name(aws[0]) == f;
      }).length;
      return shared > 1 ? '$f/${_entries(ws).length}' : f;
    }
    if (k == 'button' && ws.length == 1) return buttonOf(ws[0]).$1;
    if (recursiveWidget(alts[i])) return displayText(ws[0]);
    return formatTerm(alts[i]);
  }
}

/// The view `input(P)` of the question at [p].
GTerm questionView(GList p) => GStruct(inputCtor, [p]);
