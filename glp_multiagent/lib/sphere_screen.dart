/// The screens of a Grassroots Sphere App, drawn from what the program of the
/// sphere told its person ([SphereView]) and from the sphere's own file
/// ([SphereFile]), by the drawings of GUI T5 (2026-12-31).
///
/// Before the person has undertaken the contract, its text and one button.
/// Then a tab for each list that the sphere's file names, with its rows.  The
/// app opens on what waits for the person: the open questions, each with yes
/// and no, and the volitions that wait, each with cancel.  A row opens the page
/// of the person or the thing that it names, with each button that names it,
/// each title once; the persons and the things that it names besides are rows
/// to pick from after the tap.  An act that only ends something stands behind
/// a menu.  An agent is shown by the name that the screen has of it, and by the
/// first digits of its key where there is none; no person names another (Udi,
/// 2026-12-31 07:43 UTC).
library;

import 'dart:typed_data';

import 'package:flutter/material.dart';

import 'chess_board.dart';
import 'helpline.dart';
import 'message_picture.dart';
import 'phone_clock.dart' show dayTimeOf, dayTimeText;
import 'sphere_host.dart';
import 'ui_runtime/term.dart';

/// The acts that only end something, by their titles, for a sphere whose file
/// has no pages.
const Set<String> _ending = {
  'Unfriend', 'Person unfriend', 'Child unfriend', 'Child end', //
  'Guardian unfriend', 'Resign', 'End guardian', 'Of age', 'Leave', 'Close',
  'Remove', 'Child leave', 'Child close', 'Child remove', 'Child withdraw',
  'Guardian close', 'Withdraw agreement to guardian', 'Agree to end',
  'Withdraw agreement to end', 'Disallow',
};

/// A title that is not drawn where the other is there: two acts of one
/// volition.
const Map<String, String> _sameAs = {
  'Unfriend': 'Person unfriend',
  'Leave': 'Child leave',
};

bool _ends(SphereButton b) => _ending.contains(b.title);

String _id(GTerm t) => formatTerm(t);

/// [all] by [at], two of one place in the order that they had.
List<T> _sortedBy<T>(List<T> all, int Function(T) at) => [
      for (final (_, _, b) in [
        for (final (i, b) in all.indexed) (at(b), i, b)
      ]..sort((x, y) => x.$1 != y.$1 ? x.$1 - y.$1 : x.$2 - y.$2))
        b
    ];

/// The colours of the avatars, by the text that they are of.
const List<Color> _avatars = [
  Color(0xFFD6407C), Color(0xFF3F7FA8), Color(0xFFE0911C), //
  Color(0xFF169482), Color(0xFF4A54D6), Color(0xFFDC5D3C), Color(0xFF7552C4),
];

class _Avatar extends StatelessWidget {
  final SphereView view;
  final GTerm of;
  final double size;
  const _Avatar(this.view, this.of, {this.size = 40});

  @override
  Widget build(BuildContext context) {
    final key = textOf(of);
    final named = view.isNamed(key);
    final colour = named
        ? _avatars[key.codeUnits.fold(0, (a, b) => a + b) % _avatars.length]
        : const Color(0xFF7A7A85);
    return CircleAvatar(
      radius: size / 2,
      backgroundColor: colour,
      child: key == view.me && view.ownName.isEmpty
          ? Icon(Icons.person, color: Colors.white, size: size * .6)
          : Text(
              named
                  ? (key == view.me ? view.ownName : view.show(of))
                      .characters
                      .first
                      .toUpperCase()
                  : '·',
              style: TextStyle(
                  color: Colors.white,
                  fontSize: size * .42,
                  fontWeight: FontWeight.bold)),
    );
  }
}

class SphereSurface extends StatefulWidget {
  final SphereView view;
  final SphereFile sphere;

  /// Shows what a tester reports, if the build has it.
  final VoidCallback? onReport;
  const SphereSurface(
      {super.key, required this.view, required this.sphere, this.onReport});

  @override
  State<SphereSurface> createState() => _SphereSurfaceState();
}

class _SphereSurfaceState extends State<SphereSurface> {
  String? _tab;

  SphereView get view => widget.view;
  SphereFile get sphere => view.told(widget.sphere);

  /// The tabs: those of the sphere's file, or a tab for each list where it
  /// names none.  One with no row and no button on it is not drawn.
  List<SphereTab> _tabs(SphereScreenTerm s) {
    final all = sphere.tabs.isNotEmpty
        ? sphere.tabs
        : [for (final l in s.lists) (name: l.name, icon: '')];
    return [
      for (final t in all)
        if (_rows(s, t.name).isNotEmpty || _on(s, t.name).isNotEmpty) t
    ];
  }

  /// The lists on the tab [name]: its own, and those that its line `On` names.
  Set<String> _listsOn(String name) => {name, ...?sphere.on[name]};

  /// The tab of [item]: that of the first page (`On one of`) with a tab whose
  /// lists have it.
  String? _tabFor(SphereScreenTerm s, GTerm item) {
    final id = _id(item);
    for (final p in sphere.pages) {
      for (final t in sphere.tabs) {
        final lists = _listsOn(t.name);
        for (final l in p.of) {
          if (!lists.contains(l)) continue;
          for (final r in _rowsOf(s, l)) {
            if (itemOf(view, r) case final v? when _id(v) == id) return t.name;
          }
        }
      }
    }
    return null;
  }

  /// The rows on the tab [name].  A thing stands on one tab: a friend is in the
  /// list Friends, and not again in Contacts.
  List<List<SphereWord>> _rows(SphereScreenTerm s, String name) {
    final seen = <String>{};
    return [
      for (final l in _listsOn(name))
        for (final r in _rowsOf(s, l))
          if (itemOf(view, r) case final item)
            if (item == null ||
                (_tabFor(s, item) ?? name) == name && seen.add(_id(item)))
              r
    ];
  }

  List<SphereButton> _on(SphereScreenTerm s, String name) =>
      _buttonsOn(view, sphere, s, name);

  @override
  Widget build(BuildContext context) => _Look(
      view: view,
      child: ListenableBuilder(
        listenable: view,
        builder: (context, _) {
          final s = view.screen;
          if (s != null && view.isNew) {
            return Scaffold(
                appBar: _bar(sphere.name),
                body: _NewPhone(view: view, sphere: sphere));
          }
          if (s == null || (!s.undertaken && view.kind == isPerson)) {
            return Scaffold(
              appBar: _bar(sphere.name),
              body: s == null
                  ? const Center(child: CircularProgressIndicator())
                  : _Undertake(view: view),
            );
          }
          final tabs = _tabs(s);
          // The app opens on the first tab with a row, until the person
          // chooses one.
          var at = tabs.indexWhere((t) => t.name == _tab);
          if (at < 0) at = tabs.indexWhere((t) => _rows(s, t.name).isNotEmpty);
          if (at < 0) at = 0;
          final waits = s.questions.length;
          return Scaffold(
            appBar: _bar(
                _tab == null || tabs.isEmpty ? sphere.name : tabs[at].name),
            body: tabs.isEmpty
                ? const SizedBox.shrink()
                : _page(context, s, tabs[at], first: at == 0),
            bottomNavigationBar: tabs.length < 2
                ? null
                : DecoratedBox(
                    position: DecorationPosition.foreground,
                    decoration: const BoxDecoration(
                        border: Border(top: BorderSide(color: _rim))),
                    child: NavigationBar(
                      selectedIndex: at,
                      labelTextStyle: _tabNames(context, tabs.length),
                      onDestinationSelected: (i) =>
                          setState(() => _tab = tabs[i].name),
                      destinations: [
                        for (final (i, t) in tabs.indexed)
                          NavigationDestination(
                            key: Key('tab ${t.name}'),
                            icon: Badge(
                              isLabelVisible: i == 0 && waits > 0,
                              label: Text('$waits'),
                              child: Text(t.icon,
                                  style: const TextStyle(fontSize: 22)),
                            ),
                            label: t.name,
                          ),
                      ],
                    )),
          );
        },
      ));

  AppBar _bar(String title) => AppBar(
        title: Text('${sphere.icon} $title'.trim()),
        actions: [
          _Help(view: view, sphere: sphere),
          if (sphere.me.isNotEmpty && (view.screen?.undertaken ?? false))
            IconButton(
                key: const Key('me'),
                tooltip: view.word('homepage'),
                icon: _Avatar(view, GAtom(view.me), size: 32),
                onPressed: () => _open(context, GAtom(view.me))),
          if (widget.onReport != null)
            IconButton(
                key: const Key('report'),
                tooltip: 'Test log',
                icon: const Icon(Icons.article_outlined),
                onPressed: widget.onReport),
        ],
        bottom: _progress(view),
      );

  Widget _page(BuildContext context, SphereScreenTerm s, SphereTab tab,
      {required bool first}) {
    // What has no page of its own, as a reason that a guardian wrote, stands as
    // a line under the name of its list.
    final told = <String, List<List<SphereWord>>>{};
    for (final l in _listsOn(tab.name)) {
      for (final r in _rowsOf(s, l)) {
        final item = itemOf(view, r);
        if (l != tab.name && item != null && !_opens(item)) {
          (told[l] ??= []).add(r);
        }
      }
    }
    final lines = {for (final l in told.values) ...l};
    final rows = [
      for (final r in _rows(s, tab.name))
        if (!lines.contains(r)) r
    ];
    final byTitle = <String, List<SphereButton>>{};
    for (final b in _on(s, tab.name)) {
      (byTitle[b.entry] ??= []).add(b);
    }
    // The buttons that no tab, person or thing leads to stand on the first.
    if (first) {
      for (final b in s.buttons) {
        if (b.shown.isEmpty && !sphere.places(b.entry)) {
          (byTitle[b.entry] ??= []).add(b);
        }
      }
    }
    final met = [
      for (final e in byTitle.entries)
        if (e.value.first.fields case [final f] when f.from == 'met')
          e.value.first
    ];
    return Column(children: [
      Expanded(
        child: ListView(padding: const EdgeInsets.all(12), children: [
          if (view.notice != null)
            Card(
                child: ListTile(
                    leading: const Icon(Icons.info_outline),
                    title: Text(view.notice!))),
          ..._others(view),
          if (first) ...[
            for (final q in s.questions) _Question(view: view, question: q),
            // One that asked for help shows only behind its sign: another may
            // look at the phone.
            for (final v in s.waiting)
              if (!view.isHelp(v)) _Waiting(view: view, vol: v),
          ],
          if (met.isNotEmpty) _Place(view: view, screen: s, buttons: met),
          if (rows.isNotEmpty) _heading(context, tab.name),
          if (view.child)
            GridView(
              // A tile grows with the size of the holder's letters.
              gridDelegate: SliverGridDelegateWithFixedCrossAxisCount(
                  crossAxisCount: 2,
                  crossAxisSpacing: 8,
                  mainAxisExtent:
                      110 + MediaQuery.textScalerOf(context).scale(52)),
              shrinkWrap: true,
              physics: const NeverScrollableScrollPhysics(),
              children: [
                for (final r in rows) _tile(context, r, tab.icon),
              ],
            )
          else
            for (final r in rows) _row(context, r, tab.icon),
          for (final MapEntry(:key, :value) in told.entries) ...[
            _heading(context, view.word(key)),
            for (final r in value) _told(context, r),
          ],
        ]),
      ),
      for (final e in byTitle.entries)
        if (!met.contains(e.value.first) &&
            // The two buttons of the place take these acts too.
            (met.isEmpty ||
                (e.value.first != view.placeAct(open: true) &&
                    e.value.first != view.placeAct(open: false))))
          _Bottom(view: view, ways: e.value),
    ]);
  }

  bool _opens(GTerm item) =>
      view.isPage(item) ||
      view.isAgent(textOf(item)) ||
      pageFor(view, sphere, item) != null;

  /// A line that someone wrote of a thing: the thing, then who wrote what.
  Widget _told(BuildContext context, List<SphereWord> words) {
    final values = [
      for (final w in words)
        if (w.value case final v? when textOf(v) != view.me) v
    ];
    if (values case [final text, final who, final thing]
        when view.isAgent(textOf(who))) {
      return Card(
          child: ListTile(
              title: Text(view.show(thing)),
              subtitle: _digits('${view.show(who)}: ${view.show(text)}')));
    }
    return Card(child: ListTile(title: Text(sentence(view, words))));
  }

  void _open(BuildContext context, GTerm item) => view.isPage(item)
      ? view.openPage!(textOf(item))
      : Navigator.of(context).push(MaterialPageRoute<void>(
          builder: (_) => _ItemPage(view: view, sphere: sphere, item: item)));

  /// The picture of an item: the avatar of an agent, the tab's icon of a thing.
  Widget _picture(GTerm item, String icon, double size) =>
      view.isAgent(textOf(item))
          ? _Avatar(view, item, size: size)
          : Text(icon, style: TextStyle(fontSize: size * .75));

  Widget _row(BuildContext context, List<SphereWord> words, String icon) {
    final item = itemOf(view, words);
    if (item == null) {
      return Card(
          child: ListTile(
              title: Text(sentence(view, words,
                  own: words.any((w) =>
                      w.value != null && textOf(w.value!) == view.me)))));
    }
    return Card(
      child: ListTile(
        leading: _picture(item, icon, 40),
        title: _digits(view.show(item)),
        trailing: Icon(view.isPage(item) ? Icons.public : Icons.chevron_right),
        onTap: () => _open(context, item),
      ),
    );
  }

  Widget _tile(BuildContext context, List<SphereWord> words, String icon) {
    final item = itemOf(view, words);
    if (item == null) return Card(child: Text(sentence(view, words)));
    return Card(
      child: InkWell(
        borderRadius: BorderRadius.circular(12),
        onTap: () => _open(context, item),
        child: Column(mainAxisAlignment: MainAxisAlignment.center, children: [
          _picture(item, icon, 58),
          const SizedBox(height: 8),
          _digits(view.show(item),
              style: Theme.of(context).textTheme.titleMedium),
        ]),
      ),
    );
  }
}

/// The look of the sphere's pages: thin lines around the rows, the bar of a
/// child's phone in the colour of the sphere, and names of tabs that fit.
class _Look extends StatelessWidget {
  /// Null before the phone has a person.
  final SphereView? view;
  final Widget child;
  const _Look({this.view, required this.child});

  @override
  Widget build(BuildContext context) {
    final t = Theme.of(context), c = t.colorScheme;
    const bold = FontWeight.w600;
    final text = t.textTheme.copyWith(
        titleMedium: t.textTheme.titleMedium?.copyWith(fontWeight: bold),
        labelLarge: t.textTheme.labelLarge
            ?.copyWith(fontWeight: bold, fontSize: 13.5, color: _muted));
    final colour = view?.child ?? false;
    final bar = colour ? c.primary : _ground;
    final onBar = colour ? c.onPrimary : c.onSurface;
    final press = t.textTheme.labelLarge?.copyWith(fontWeight: bold);
    return Theme(
      data: t.copyWith(
        textTheme: text,
        scaffoldBackgroundColor: _ground,
        cardTheme: t.cardTheme.copyWith(
            color: Colors.white,
            elevation: 0,
            margin: const EdgeInsets.symmetric(vertical: 4),
            shape: RoundedRectangleBorder(
                side: const BorderSide(color: _rim),
                borderRadius: BorderRadius.circular(16))),
        listTileTheme: t.listTileTheme.copyWith(
            titleTextStyle: text.titleMedium?.copyWith(color: c.onSurface),
            subtitleTextStyle: text.bodyMedium?.copyWith(color: _muted)),
        iconTheme: t.iconTheme.copyWith(color: _edge(c)),
        appBarTheme: t.appBarTheme.copyWith(
            backgroundColor: bar,
            foregroundColor: onBar,
            surfaceTintColor: Colors.transparent,
            titleSpacing: 12,
            titleTextStyle: t.textTheme.titleLarge
                ?.copyWith(fontWeight: FontWeight.w700, color: onBar)),
        filledButtonTheme: FilledButtonThemeData(
            style: FilledButton.styleFrom(
                textStyle: press,
                disabledBackgroundColor: const Color(0xFFCFC4E8),
                disabledForegroundColor: Colors.white)),
        outlinedButtonTheme: OutlinedButtonThemeData(
            style: OutlinedButton.styleFrom(
                textStyle: press,
                backgroundColor: Colors.white,
                side: BorderSide(width: 1.5, color: _edge(c)))),
        inputDecorationTheme: t.inputDecorationTheme.copyWith(
            filled: true,
            fillColor: Colors.white,
            hintStyle: text.bodyLarge?.copyWith(color: _muted),
            enabledBorder: OutlineInputBorder(
                borderRadius: BorderRadius.circular(12),
                borderSide:
                    const BorderSide(width: 1.5, color: Color(0xFFBDB2D6)))),
        bottomSheetTheme: t.bottomSheetTheme.copyWith(
            backgroundColor: Colors.white,
            surfaceTintColor: Colors.transparent),
        navigationBarTheme: t.navigationBarTheme.copyWith(
            height: 68,
            backgroundColor: Colors.white,
            surfaceTintColor: Colors.transparent,
            indicatorColor: const Color(0xFFE4D8FB)),
      ),
      child: child,
    );
  }
}

/// The ground of a page, the line around a row, and the words of less weight,
/// as in the drawings that Udi approved (2026-12-31 13:23 UTC).
const Color _ground = Color(0xFFFBF9FF);
const Color _rim = Color(0xFFE4DEF0);
const Color _muted = Color(0xFF6B6280);

/// The line around a button and a question: the colour of the sphere, lighter.
Color _edge(ColorScheme c) => Color.lerp(c.primary, Colors.white, .35)!;

/// [t] with the digits of a key in small letters of one width.
Widget _digits(String t, {TextStyle? style, Key? key}) {
  final parts = <TextSpan>[];
  var at = 0;
  for (final m in RegExp(r'\b[0-9a-f]{4} [0-9a-f]{4}\b').allMatches(t)) {
    parts
      ..add(TextSpan(text: t.substring(at, m.start)))
      ..add(TextSpan(
          // The two halves stay on one line.
          text: m[0]!.replaceAll(' ', '\u00A0'),
          style: TextStyle(
              fontFamily: 'monospace',
              fontFamilyFallback: const ['Menlo', 'Courier'],
              fontSize: (style?.fontSize ?? 16) * .8,
              fontWeight: FontWeight.w400,
              color: _muted)));
    at = m.end;
  }
  if (parts.isEmpty) return Text(t, style: style, key: key);
  return Text.rich(
      TextSpan(children: [...parts, TextSpan(text: t.substring(at))]),
      style: style,
      key: key);
}

/// The names of [n] tabs, in letters with which each fits on one line.
WidgetStateProperty<TextStyle> _tabNames(BuildContext context, int n) =>
    WidgetStateProperty.resolveWith((on) {
      final t = Theme.of(context), at = on.contains(WidgetState.selected);
      return (t.textTheme.labelMedium ?? const TextStyle()).copyWith(
          fontSize: n > 5 ? 9.5 : 11,
          letterSpacing: 0,
          fontWeight: at ? FontWeight.w600 : null,
          color: at ? t.colorScheme.primary : _muted);
    });

PreferredSizeWidget _progress(SphereView view) => PreferredSize(
      preferredSize: const Size.fromHeight(3),
      child: view.busy == null
          ? const SizedBox(height: 3)
          : const LinearProgressIndicator(minHeight: 3),
    );

Widget _heading(BuildContext context, String t) => Padding(
      padding: const EdgeInsets.fromLTRB(4, 12, 4, 4),
      child: Text(t, style: Theme.of(context).textTheme.labelLarge),
    );

/// The person or the thing that a row is of: the first value that is no agent,
/// else the first agent that is not the owner of the phone; none of them is
/// [besides], the one whose page the row stands on.
GTerm? itemOf(SphereView view, List<SphereWord> words, [GTerm? besides]) {
  final skip = besides == null ? null : _id(besides);
  final values = [
    for (final w in words)
      if (w.value case final v?
          when textOf(v) != view.me && _id(v) != skip && !_isNoItem(v))
        v
  ];
  return values.where((v) => !view.isAgent(textOf(v))).firstOrNull ??
      values.firstOrNull;
}

/// Whether [v] is a value that no row is of: a place, or an audience.
bool _isNoItem(GTerm v) =>
    v is GStruct && const {'place', 'agents'}.contains(v.functor);

/// The rows of the list [name].
List<List<SphereWord>> _rowsOf(SphereScreenTerm s, String name) =>
    s.lists.where((l) => l.name == name).firstOrNull?.rows ?? const [];

/// The page of [item] by the lines of the sphere: the first whose lists have a
/// row of it, and the last for an agent whom none has.
SpherePage? pageFor(SphereView view, SphereFile sphere, GTerm item) {
  final s = view.screen, id = _id(item);
  if (s == null || sphere.pages.isEmpty || textOf(item) == view.me) return null;
  for (final p in sphere.pages) {
    for (final l in p.of) {
      for (final r in _rowsOf(s, l)) {
        if (itemOf(view, r) case final v? when _id(v) == id) return p;
      }
    }
  }
  return view.isAgent(textOf(item)) ? sphere.pages.last : null;
}

/// The buttons of the page of the list [name], `On Groups: Create`, but those of
/// an act that stands on the page of a value that it shows: a guardian allows an
/// act on the page of a child, and a child asks for a site on the page Sites.
List<SphereButton> _buttonsOn(
    SphereView view, SphereFile sphere, SphereScreenTerm s, String name) {
  final named = [...?sphere.on[name], ...?sphere.onMore[name]];
  final all = [
    for (final b in s.buttons)
      if (named.contains(b.entry)) b
  ];
  final elsewhere = {
    for (final b in all)
      if (b.shown
          .any((v) => pageFor(view, sphere, v.value)?.has(b.entry) ?? false))
        b.name
  };
  return [
    for (final b in all)
      if (!elsewhere.contains(b.name)) b
  ];
}

/// The words of a phrase as the person reads them.
/// With [own] they are of the owner, whose place is no way from here.
String sentence(SphereView view, List<SphereWord> words, {bool own = false}) {
  final b = StringBuffer();
  for (final w in words) {
    b.write(w.text ??
        (own && w.value is GStruct && (w.value as GStruct).functor == 'place'
            ? '🧭'
            : view.show(w.value!)));
  }
  // The program's phrases are of a person named: "Alice knows Bob".
  final t = b
      .toString()
      .replaceFirst(RegExp(r'^you is '), 'You are ')
      .replaceFirst(RegExp(r'^you has '), 'You have ')
      .replaceFirstMapped(RegExp(r'^you (\w+)s '), (m) => 'You ${m[1]} ');
  return t.isEmpty ? t : t[0].toUpperCase() + t.substring(1);
}

/// A row under the heading of its list on the page of [item]: where it has one
/// value besides the owner and the item, this value, and where that is a place
/// with its time, `🧭 1.2 km ↗, 14:05`; else its sentence.
String rowText(SphereView view, List<SphereWord> words, GTerm item) {
  final rest = [
    for (final w in words)
      if (w.minute != null ||
          (w.value != null &&
              textOf(w.value!) != view.me &&
              _id(w.value!) != _id(item)))
        w
  ];
  String of(SphereWord w) => w.text ?? view.show(w.value!);
  return switch (rest) {
    [final one] => of(one),
    [final place, final time]
        when time.minute != null &&
            place.value is GStruct &&
            (place.value as GStruct).functor == 'place' =>
      '${of(place)}, ${of(time)}',
    _ => sentence(view, words),
  };
}

/// A line of a contract, a term that it defines, `*child*`, in italics.
TextSpan _line(String l) => TextSpan(children: [
      for (final (i, p) in l.split('*').indexed)
        TextSpan(
            text: p,
            style:
                i.isOdd ? const TextStyle(fontStyle: FontStyle.italic) : null)
    ]);

class _Undertake extends StatelessWidget {
  final SphereView view;
  const _Undertake({required this.view});

  @override
  Widget build(BuildContext context) => Column(children: [
        Expanded(
          child: ListView(padding: const EdgeInsets.all(16), children: [
            if (view.texts.isNotEmpty) ...[
              Text(view.texts.first.name,
                  style: Theme.of(context).textTheme.titleMedium),
              for (final l in view.texts.first.lines)
                Padding(
                    padding: const EdgeInsets.symmetric(vertical: 4),
                    child: Text.rich(_line(l))),
              const SizedBox(height: 8),
            ],
            for (final t in view.texts.skip(1))
              Card(
                child: ListTile(
                  title: Text(t.name),
                  trailing: const Icon(Icons.chevron_right),
                  onTap: () =>
                      Navigator.of(context).push(MaterialPageRoute<void>(
                          builder: (_) => Scaffold(
                                appBar: AppBar(title: Text(t.name)),
                                body: ListView(
                                    padding: const EdgeInsets.all(16),
                                    children: [
                                      for (final l in t.lines)
                                        Padding(
                                            padding: const EdgeInsets.symmetric(
                                                vertical: 4),
                                            child: Text.rich(_line(l))),
                                    ]),
                              ))),
                ),
              ),
          ]),
        ),
        SafeArea(
          minimum: const EdgeInsets.all(16),
          child: SizedBox(
            width: double.infinity,
            child: FilledButton(
                key: const Key('undertake'),
                onPressed: view.busy != null ? null : view.undertake,
                child: Text(view.word('Undertake'))),
          ),
        ),
      ]);
}

class _Question extends StatelessWidget {
  final SphereView view;
  final SphereQuestion question;
  const _Question({required this.view, required this.question});

  @override
  Widget build(BuildContext context) => _Asks(children: [
        _digits(sentence(view, question.words),
            style: Theme.of(context).textTheme.titleMedium),
        for (final w in question.words)
          if (w.value case final v?)
            if (pictureOf(textOf(v)) case final p?)
              Padding(
                  padding: const EdgeInsets.only(top: 8),
                  child: MessagePicture(p, label: view.word('picture'))),
        const SizedBox(height: 10),
        Row(children: [
          Expanded(
            child: FilledButton(
                onPressed: view.busy != null
                    ? null
                    : () => view.answer(question, true),
                child: Text(view.word('yes'))),
          ),
          const SizedBox(width: 8),
          Expanded(
            child: OutlinedButton(
                onPressed: view.busy != null
                    ? null
                    : () => view.answer(question, false),
                child: Text(view.word('no'))),
          ),
        ]),
      ]);
}

/// A card that waits for the person.
class _Asks extends StatelessWidget {
  final List<Widget> children;
  const _Asks({required this.children});

  @override
  Widget build(BuildContext context) => Card(
        shape: RoundedRectangleBorder(
            borderRadius: BorderRadius.circular(18),
            side: BorderSide(
                width: 2, color: _edge(Theme.of(context).colorScheme))),
        child: Padding(
          padding: const EdgeInsets.all(12),
          child: Column(
              crossAxisAlignment: CrossAxisAlignment.stretch,
              children: children),
        ),
      );
}

class _Waiting extends StatelessWidget {
  final SphereView view;
  final GTerm vol;

  /// Whether it asked for help: it says in plain words that it waits.
  final bool help;
  const _Waiting({required this.view, required this.vol, this.help = false});

  @override
  Widget build(BuildContext context) => _Asks(children: [
        Row(children: [
          const SizedBox(
              width: 16,
              height: 16,
              child: CircularProgressIndicator(strokeWidth: 2)),
          const SizedBox(width: 10),
          Expanded(
              child: Text(help
                  ? '${volText(view, vol)}. ${view.word('help waits').replaceFirst('...', _othersOf(view, vol).join(', '))}'
                  : volText(view, vol))),
        ]),
        for (final t in answersTo(view, vol))
          Padding(
              padding: const EdgeInsets.only(top: 8),
              child:
                  Text(t, style: const TextStyle(fontWeight: FontWeight.bold))),
        const SizedBox(height: 10),
        OutlinedButton(
            onPressed: view.busy != null ? null : () => view.cancel(vol),
            child: Text(view.word('cancel'))),
      ]);
}

/// What a volition is of: the title of the button that asked for it, where the
/// person pressed it since the app started, and the other agents of it.
String volText(SphereView view, GTerm vol) {
  final others = _othersOf(view, vol);
  final title = view.titleOf(vol);
  return [
    if (title != null) view.word(title),
    if (others.isNotEmpty) others.join(', ')
  ].join(': ');
}

/// What the others answered to a volition that waits, in plain words: a decline
/// is of a person who said no, and a refusal is of an agent on whose phone the
/// act can not be taken now, as one with a guardian that is not theirs.
/// `declined(V, Act, Attempt, X)` names the volition, and `refused(Act, Attempt,
/// X)` only its act.
List<String> answersTo(SphereView view, GTerm vol) {
  final s = view.screen;
  if (s == null || vol is! GStruct || vol.args.length < 2) return const [];
  final agents = {for (final a in _agentsOf(vol)) textOf(a)};
  return {
    for (final d in s.declined)
      if (d case GStruct(functor: 'declined', args: [final v, _, _, final x])
          when formatTerm(v) == formatTerm(vol))
        view.word('said no').replaceFirst('...', view.show(x)),
    for (final d in s.refused)
      if (d
          case GStruct(
            functor: 'refused',
            args: [GStruct(:final functor, :final args), _, final x]
          )
          when functor == textOf(vol.args.first) &&
              // A refusal of the owner's own phone is no answer of another.
              textOf(x) != view.me &&
              agents.difference({for (final a in args) textOf(a)}).isEmpty)
        view.word('not now').replaceFirst('...', view.show(x)),
  }.toList();
}

/// The other agents of a volition, as the person reads them.
List<String> _othersOf(SphereView view, GTerm vol) => [
      for (final a in _agentsOf(vol))
        if (textOf(a) != view.me) view.show(a)
    ];

List<GTerm> _agentsOf(GTerm vol) => switch (vol) {
      GStruct(functor: 'vol', args: [_, GList(:final items), ...]) => items,
      _ => const [],
    };

/// The persons whose phones are near: the place is opened and closed, and each
/// person near has the acts for which phones meet.
class _Place extends StatelessWidget {
  final SphereView view;
  final SphereScreenTerm screen;
  final List<SphereButton> buttons;
  const _Place(
      {required this.view, required this.screen, required this.buttons});

  @override
  Widget build(BuildContext context) {
    final open = view.placeOpen;
    final free = view.busy == null;
    return Column(crossAxisAlignment: CrossAxisAlignment.stretch, children: [
      Row(children: [
        Expanded(
            child: FilledButton(
                key: const Key('open place'),
                onPressed: free && (!open || view.placeAct(open: true) != null)
                    ? () => view.place(open: true)
                    : null,
                child: Text(view.word('Open place')))),
        const SizedBox(width: 8),
        Expanded(
            child: OutlinedButton(
                key: const Key('close place'),
                onPressed: free && (open || view.placeAct(open: false) != null)
                    ? () => view.place(open: false)
                    : null,
                child: Text(view.word('Close place')))),
      ]),
      if (open)
        for (final k in screen.near)
          Card(
            key: Key('near $k'),
            child: Padding(
              padding: const EdgeInsets.all(12),
              child: Row(children: [
                _Avatar(view, GAtom(k)),
                const SizedBox(width: 12),
                Expanded(
                    child: _digits(view.show(GAtom(k)),
                        style: Theme.of(context).textTheme.titleMedium)),
                for (final b in buttons)
                  if (b.fields.every((f) => view.mayBe(k, f.type)))
                    FilledButton(
                        onPressed:
                            free ? () => view.press(b, [GAtom(k)]) : null,
                        child: Text(view.sphere.labelOf(b))),
              ]),
            ),
          ),
      if (open) ...[
        if (screen.near.isEmpty) _Nobody(view),
        // By these digits the person beside knows this phone among others.
        Padding(
            padding: const EdgeInsets.all(12),
            child: _digits('${view.word('you')}: ${SphereView.digits(view.me)}',
                key: const Key('my key'))),
      ],
    ]);
  }
}

/// The first screen of all, where a new phone may be of another agent than a
/// person: the one who holds it says of which.
class SphereKind extends StatelessWidget {
  final SphereFile sphere;
  final void Function(String kind) onKind;
  const SphereKind({super.key, required this.sphere, required this.onKind});

  @override
  Widget build(BuildContext context) => _Look(
          child: Scaffold(
        appBar: AppBar(title: Text('${sphere.icon} ${sphere.name}'.trim())),
        body: SafeArea(
          minimum: const EdgeInsets.all(16),
          child: Column(children: [
            _kind(context, const Key('person'), '🧑', 'person', isPerson),
            const SizedBox(height: 12),
            _kind(context, const Key('new phone'), sphere.icon,
                sphere.newPhone!, isOperated),
          ]),
        ),
      ));

  Widget _kind(BuildContext context, Key key, String icon, String word,
          String kind) =>
      Expanded(
        child: SizedBox(
          width: double.infinity,
          child: OutlinedButton(
            key: key,
            style: OutlinedButton.styleFrom(
                shape: RoundedRectangleBorder(
                    borderRadius: BorderRadius.circular(26))),
            onPressed: () => onKind(kind),
            child: Column(mainAxisSize: MainAxisSize.min, children: [
              Text(icon, style: const TextStyle(fontSize: 88)),
              Text(sphere.word(word),
                  style: Theme.of(context).textTheme.headlineSmall),
            ]),
          ),
        ),
      );
}

/// The screen of a new phone, before a person creates its agent: what the
/// sphere's file says that its holder reads first, on a page of its own; then
/// its key, and the persons near, of whom its holder chooses one.
class _NewPhone extends StatefulWidget {
  final SphereView view;
  final SphereFile sphere;
  const _NewPhone({required this.view, required this.sphere});

  @override
  State<_NewPhone> createState() => _NewPhoneState();
}

class _NewPhoneState extends State<_NewPhone> {
  late bool _read = widget.sphere.before.isEmpty;

  @override
  Widget build(BuildContext context) {
    final SphereView view = widget.view;
    final sphere = widget.sphere;
    final chosen = view.chosen;
    final near = view.screen?.near ?? const <String>[];
    final text = Theme.of(context).textTheme;
    if (!_read && chosen == null) {
      return ListView(padding: const EdgeInsets.all(24), children: [
        for (final l in sphere.before)
          Padding(
              padding: const EdgeInsets.symmetric(vertical: 12),
              child: Text(l, style: text.titleLarge)),
        const SizedBox(height: 16),
        Align(
            alignment: Alignment.centerRight,
            child: IconButton.filled(
                key: const Key('next'),
                tooltip: view.word('next'),
                iconSize: 40,
                icon: Icon(Icons.chevron_right,
                    color: Theme.of(context).colorScheme.onPrimary),
                onPressed: () => setState(() => _read = true))),
      ]);
    }
    return ListView(padding: const EdgeInsets.all(16), children: [
      const SizedBox(height: 24),
      Center(child: Text(sphere.icon, style: const TextStyle(fontSize: 72))),
      Center(
          child:
              Text(sphere.word(sphere.newPhone ?? ''), style: text.titleLarge)),
      Center(
          child: Text(SphereView.digits(view.me),
              key: const Key('my key'), style: text.headlineMedium)),
      const SizedBox(height: 24),
      ..._others(view),
      if (chosen != null)
        _Asks(children: [
          Row(children: [
            const SizedBox(
                width: 16,
                height: 16,
                child: CircularProgressIndicator(strokeWidth: 2)),
            const SizedBox(width: 10),
            Expanded(child: Text(SphereView.digits(chosen))),
          ]),
        ])
      else if (near.isEmpty)
        _Nobody(view)
      else
        for (final k in near)
          Card(
            key: Key('near $k'),
            child: ListTile(
              leading: _Avatar(view, GAtom(k)),
              title: _digits(SphereView.digits(k)),
              trailing: const Icon(Icons.chevron_right),
              onTap: view.busy != null ? null : () => view.choose(k),
            ),
          ),
    ]);
  }
}

/// The agents whose app has another version of the contract.
List<Widget> _others(SphereView view) => [
      for (final t in view.othersWords)
        Card(
            child: ListTile(
                leading: const Icon(Icons.info_outline), title: Text(t))),
    ];

/// No phone is near yet.
class _Nobody extends StatelessWidget {
  final SphereView view;
  const _Nobody(this.view);
  @override
  Widget build(BuildContext context) => Padding(
      padding: const EdgeInsets.all(12),
      child: Row(children: [
        const SizedBox(
            width: 16,
            height: 16,
            child: CircularProgressIndicator(strokeWidth: 2)),
        const SizedBox(width: 12),
        Expanded(child: Text(view.word('nobody'))),
      ]));
}

/// The buttons of one title at the foot of a page: a field for a text with the
/// button beside it, or the button alone.
class _Bottom extends StatefulWidget {
  final SphereView view;
  final List<SphereButton> ways;
  final GTerm? besides;
  const _Bottom({required this.view, required this.ways, this.besides});

  @override
  State<_Bottom> createState() => _BottomState();
}

class _BottomState extends State<_Bottom> {
  final _text = TextEditingController();

  /// The picture that goes with the message.
  Uint8List? _picture;

  @override
  void dispose() {
    _text.dispose();
    super.dispose();
  }

  @override
  Widget build(BuildContext context) {
    final b = widget.ways.first;
    final free = widget.view.busy == null;
    final typed = _typed(b);
    final large = MediaQuery.textScalerOf(context).scale(10) > 14;
    Widget field() => TextField(
          key: Key('field ${b.title}'),
          controller: _text,
          minLines: 1,
          maxLines: 4,
          readOnly: typed != null && _isTime(typed),
          onTap: typed != null && _isTime(typed)
              ? () => _pickTime(context, _text, () => setState(() {}))
              : null,
          decoration: InputDecoration(
              hintText: typed?.name,
              isDense: true,
              border:
                  OutlineInputBorder(borderRadius: BorderRadius.circular(12))),
          onChanged: (_) => setState(() {}),
        );
    Widget act() => FilledButton(
        onPressed: free && (_picture != null || _text.text.trim().isNotEmpty)
            ? _send
            : null,
        child: Text(widget.view.sphere.labelOf(b)));
    final picture = typed?.type == 'message'
        ? PictureButton(
            word: widget.view.word,
            pick: widget.view.pickPicture,
            onPicture: (p) {
              if (mounted) setState(() => _picture = p);
            })
        : null;
    return Container(
      width: double.infinity,
      padding: const EdgeInsets.fromLTRB(12, 4, 12, 8),
      child: typed == null
          ? OutlinedButton(
              onPressed: free
                  ? () => pressOne(context, widget.view, widget.ways,
                      besides: widget.besides)
                  : null,
              child: Text(widget.view.sphere.labelOf(b)))
          : Column(crossAxisAlignment: CrossAxisAlignment.stretch, children: [
              if (_picture case final p?)
                _Attached(widget.view, p,
                    onRemove: () => setState(() => _picture = null)),
              // With large letters the button stands below the field.
              if (large) ...[
                field(),
                const SizedBox(height: 8),
                Row(children: [
                  if (picture != null) picture,
                  Expanded(child: act()),
                ]),
              ] else
                Row(children: [
                  if (picture != null) picture,
                  Expanded(child: field()),
                  const SizedBox(width: 8),
                  act(),
                ]),
            ]),
    );
  }

  Future<void> _send() async {
    final b = await _pick(context, widget.view, widget.ways, widget.besides);
    if (b == null) return;
    final p = _picture;
    final v = p == null
        ? _fieldValue(b.fields.single, _text.text)!
        : GAtom(messageWith(p, _text.text.trim()));
    _text.clear();
    if (mounted) setState(() => _picture = null);
    widget.view.press(b, [v]);
  }
}

/// The picture that goes with a message before it is sent, and a button that
/// takes it out.
class _Attached extends StatelessWidget {
  final SphereView view;
  final Uint8List jpeg;
  final VoidCallback onRemove;
  const _Attached(this.view, this.jpeg, {required this.onRemove});

  @override
  Widget build(BuildContext context) => Padding(
        padding: const EdgeInsets.only(bottom: 8),
        child: Row(children: [
          MessagePicture(jpeg, label: view.word('picture'), height: 96),
          IconButton(
              key: const Key('no picture'),
              tooltip: view.word('cancel'),
              icon: const Icon(Icons.close),
              onPressed: onRemove),
        ]),
      );
}

/// The one field of [b] where it is a text that the person types: a new name
/// or a message.
SphereField? _typed(SphereButton b) => switch (b.fields) {
      [final f]
          when f.from == 'value' &&
              (f.type == 'message' ||
                  f.name == 'name' ||
                  f.name == 'text' ||
                  _isTime(f)) =>
        f,
      _ => null,
    };

/// Whether [f] is a time of day, which the person picks and does not type.
bool _isTime(SphereField f) => f.type.replaceAll('_', ' ') == 'time of day';

/// Puts in [text] the time of day that the person picks, as `07:00`.
Future<void> _pickTime(
    BuildContext context, TextEditingController text, VoidCallback then) async {
  final now = dayTimeOf(text.text) ?? 7 * 60;
  final t = await showTimePicker(
      context: context,
      initialTime: TimeOfDay(hour: now ~/ 60, minute: now % 60));
  if (t == null || !context.mounted) return;
  text.text = dayTimeText(t.hour, t.minute);
  then();
}

/// The page of the agent of [key], as a tap on a notice opens it.
Route<void> pageOf(SphereView view, SphereFile sphere, String key) =>
    MaterialPageRoute<void>(
        builder: (_) =>
            _ItemPage(view: view, sphere: sphere, item: GAtom(key)));

/// The sign for help on each page of a child's phone, `Help: Report`: it leads
/// to that button, whose person the child picks.
class _Help extends StatelessWidget {
  final SphereView view;
  final SphereFile sphere;
  const _Help({required this.view, required this.sphere});

  @override
  Widget build(BuildContext context) {
    final ways = [
      for (final b in view.screen?.buttons ?? const <SphereButton>[])
        if (b.entry == sphere.help) b
    ];
    final page = sphere.on['Help'] != null;
    if (!view.child || (ways.isEmpty && !page)) return const SizedBox.shrink();
    return IconButton(
        key: const Key('help'),
        tooltip: view.helpTitle,
        icon: Text('🆘',
            style: TextStyle(
                fontSize: 24,
                color: Theme.of(context).appBarTheme.foregroundColor)),
        onPressed: view.busy != null
            ? null
            : page
                ? () => Navigator.of(context).push(MaterialPageRoute<void>(
                    builder: (_) => _ItemPage(
                        view: view,
                        sphere: sphere,
                        item: GAtom(view.me),
                        list: 'Help')))
                : () => pressOne(context, view, ways));
  }
}

/// The persons to whom a child may report, on the page of the sign 🆘.
class _HelpTiles extends StatelessWidget {
  final SphereView view;
  final List<SphereButton> ways;

  /// What the report begins with.
  final String? text;
  const _HelpTiles({required this.view, required this.ways, this.text});

  @override
  Widget build(BuildContext context) => GridView(
        gridDelegate: SliverGridDelegateWithFixedCrossAxisCount(
            crossAxisCount: 2,
            crossAxisSpacing: 8,
            mainAxisExtent: 110 + MediaQuery.textScalerOf(context).scale(52)),
        shrinkWrap: true,
        physics: const NeverScrollableScrollPhysics(),
        children: [
          for (final b in ways)
            if (b.shown.firstOrNull?.value case final who?)
              Card(
                child: InkWell(
                  borderRadius: BorderRadius.circular(16),
                  onTap: view.busy != null
                      ? null
                      : () => pressOne(context, view, [b], text: text),
                  child: Column(
                      mainAxisAlignment: MainAxisAlignment.center,
                      children: [
                        _Avatar(view, who, size: 58),
                        const SizedBox(height: 8),
                        _digits(view.show(who),
                            style: Theme.of(context).textTheme.titleMedium),
                      ]),
                ),
              ),
        ],
      );
}

/// The helplines for children of the country where the phone is.  A press opens
/// the phone's own calls at the number.
class _Helplines extends StatefulWidget {
  final SphereFile sphere;
  const _Helplines(this.sphere);

  @override
  State<_Helplines> createState() => _HelplinesState();
}

class _HelplinesState extends State<_Helplines> {
  String? _country;

  @override
  void initState() {
    super.initState();
    if (widget.sphere.helplines.isEmpty) return;
    phoneCountry().then((c) {
      if (mounted) setState(() => _country = c);
    });
  }

  @override
  Widget build(BuildContext context) => Column(children: [
        for (final h in widget.sphere.helplines[_country] ?? const <Helpline>[])
          Card(
            child: ListTile(
              leading: const Text('📞', style: TextStyle(fontSize: 26)),
              title: Text(h.number),
              subtitle: Text(h.name),
              onTap: () => dial(h.number),
            ),
          ),
      ]);
}

/// A row on the page of [besides]: one that has a page of its own opens it.
class _ItemRow extends StatelessWidget {
  final SphereView view;
  final SphereFile sphere;
  final List<SphereWord> words;
  final GTerm besides;
  const _ItemRow(
      {required this.view,
      required this.sphere,
      required this.words,
      required this.besides});

  @override
  Widget build(BuildContext context) {
    final item = itemOf(view, words, besides);
    if (item == null || pageFor(view, sphere, item) == null) {
      // A thing, and under it the agents that it is of: a timetable, and the
      // teacher.
      final values = [
        for (final w in words)
          if (w.value case final v?
              when textOf(v) != view.me && _id(v) != _id(besides))
            v
      ];
      final agents = [
        for (final v in values)
          if (view.isAgent(textOf(v))) view.show(v)
      ];
      if (agents.isNotEmpty &&
          values.length == agents.length + 1 &&
          words.every((w) => w.minute == null)) {
        final thing = values.firstWhere((v) => !view.isAgent(textOf(v)));
        return Card(
            child: ListTile(
                title: Text(view.show(thing)),
                subtitle: _digits(agents.join(', '))));
      }
      return Card(child: ListTile(title: Text(rowText(view, words, besides))));
    }
    final rest = {
      for (final w in words)
        if (w.value case final v?
            when textOf(v) != view.me &&
                _id(v) != _id(item) &&
                _id(v) != _id(besides) &&
                v is! GInt)
          view.show(v)
    };
    return Card(
      child: ListTile(
        leading: view.isAgent(textOf(item)) ? _Avatar(view, item) : null,
        title: _digits(view.show(item)),
        subtitle: rest.isEmpty ? null : _digits(rest.join(', ')),
        trailing: const Icon(Icons.chevron_right),
        onTap: () => Navigator.of(context).push(MaterialPageRoute<void>(
            builder: (_) => _ItemPage(view: view, sphere: sphere, item: item))),
      ),
    );
  }
}

/// The page of a person or a thing: its lists, its messages, and its buttons
/// by the lines of the sphere ([SpherePage]).
class _ItemPage extends StatelessWidget {
  final SphereView view;
  final SphereFile sphere;
  final GTerm item;

  /// Which page of the owner it is: `Me`, or `Help`, that of the sign 🆘.
  final String list;

  /// What a report from this page begins with.
  final String? about;
  const _ItemPage(
      {required this.view,
      required this.sphere,
      required this.item,
      this.list = 'Me',
      this.about});

  @override
  Widget build(BuildContext context) => _Look(
      view: view,
      child: ListenableBuilder(
        listenable: view,
        builder: (context, _) {
          final s = view.screen ?? const SphereScreenTerm();
          final id = _id(item);
          final own = textOf(item) == view.me, help = own && list == 'Help';
          final page = pageFor(view, sphere, item);
          // The titles in their order, and whether each stands on the page.
          final order =
              (own ? sphere.on[list] : page?.here) ?? const <String>[];
          final all = own
              ? _buttonsOn(view, sphere, s, list)
              : [
                  for (final b in s.buttons)
                    if (b.shown.any((v) => _id(v.value) == id))
                      if ((page?.has(b.entry) ?? false) ||
                          !sphere.places(b.entry))
                        b
                ];
          int at(SphereButton b) => switch (order.indexOf(b.entry)) {
                -1 => order.length,
                final i => i,
              };
          final signs = <String, Set<String>>{};
          for (final b in all) {
            (signs[b.entry] ??= {}).add(sphere.signOf(b));
          }
          final here = <String, List<SphereButton>>{};
          final menu = <String, List<SphereButton>>{};
          for (final b in _sortedBy(all, at)) {
            if (signs.containsKey(_sameAs[b.title])) continue;
            final key = signs[b.entry]!.length > 1
                ? '${sphere.signOf(b)} ${b.entry}'.trim()
                : b.entry;
            final stands =
                page == null && !own ? !_ends(b) : order.contains(b.entry);
            ((stands ? here : menu)[key] ??= []).add(b);
          }
          // One field on a page: that of the first button in the order whose
          // value is typed.  Another message is behind the menu, and another
          // name has a form.
          final typed = [
            for (final e in here.entries)
              if (_typed(e.value.first) != null) e.key
          ];
          final rest = page != null || own ? typed.skip(1).toSet() : <String>{};
          for (final t in rest) {
            if (_typed(here[t]!.first)!.type == 'message') {
              menu[t] = here.remove(t)!;
            }
          }
          List<List<SphereWord>> rowsOf(String name) => [
                for (final r in _rowsOf(s, name))
                  if (_message(r) == null &&
                      (own ||
                          r.any((w) => w.value != null && _id(w.value!) == id)))
                    r
              ];
          // A list after "more" is behind the menu, with what it has.
          final lists = {
            for (final name
                in (own ? sphere.onMore[list] : page?.more) ?? const <String>[])
              if (rowsOf(name) case final rows when rows.isNotEmpty) name: rows
          };
          final foot = [
            for (final e in here.entries)
              if (_typed(e.value.first) != null && !rest.contains(e.key)) e
          ];
          final key = textOf(item);
          final agent = view.isAgent(key);
          // A text too long for the bar, as a pupil's work, stands on the page,
          // with who wrote it, and the bar has the name of its list.
          final text = agent || own ? '' : view.show(item);
          final of = text.length <= 26
              ? null
              : [
                  for (final l in page?.of ?? const <String>[])
                    for (final r in _rowsOf(s, l))
                      if (r.any((w) => w.value != null && _id(w.value!) == id))
                        (list: l, row: r)
                ].firstOrNull;
          return Scaffold(
            appBar: AppBar(
              leading: IconButton(
                  key: const Key('back'),
                  tooltip: view.word('back'),
                  icon: const BackButtonIcon(),
                  onPressed: () => Navigator.maybePop(context)),
              title: Row(children: [
                if (agent) ...[_Avatar(view, item), const SizedBox(width: 12)],
                Expanded(
                    child: Text(help
                        ? '🆘 ${view.helpTitle}'.trim()
                        : own
                            ? view.word('homepage')
                            : of != null
                                ? view.word(of.list)
                                : view.show(item))),
              ]),
              actions: [
                if (!help) _Help(view: view, sphere: sphere),
                if (menu.isNotEmpty || lists.isNotEmpty)
                  IconButton(
                    key: const Key('ends'),
                    tooltip: view.word('menu'),
                    icon: const Icon(Icons.more_horiz),
                    onPressed: view.busy != null
                        ? null
                        : () => _menu(context, menu, lists),
                  ),
              ],
              bottom: _progress(view),
            ),
            body: Column(children: [
              Expanded(
                child: ListView(padding: const EdgeInsets.all(12), children: [
                  if (view.notice != null) Text(view.notice!),
                  if (of != null)
                    Card(
                        child: Padding(
                            padding: const EdgeInsets.all(16),
                            child: Column(
                                crossAxisAlignment: CrossAxisAlignment.start,
                                children: [
                                  for (final w in of.row)
                                    if (w.value case final v?
                                        when textOf(v) != view.me &&
                                            view.isAgent(textOf(v)))
                                      _digits(view.show(v),
                                          style: Theme.of(context)
                                              .textTheme
                                              .titleMedium),
                                  const SizedBox(height: 8),
                                  Text(text,
                                      style: Theme.of(context)
                                          .textTheme
                                          .bodyLarge),
                                ]))),
                  for (final q in s.questions)
                    if (q.words
                        .any((w) => w.value != null && _id(w.value!) == id))
                      _Question(view: view, question: q),
                  // What the person asked of the one of this page waits.
                  if (!own)
                    for (final v in s.waiting)
                      if (!view.isHelp(v) &&
                          _agentsOf(v).any((a) => _id(a) == id))
                        _Waiting(view: view, vol: v),
                  // A report that waits for a phone that is off.
                  if (help)
                    _HelpTiles(
                        view: view,
                        ways: here[sphere.help] ?? const [],
                        text: about),
                  if (help)
                    for (final v in s.waiting)
                      if (view.isHelp(v))
                        _Waiting(view: view, vol: v, help: true),
                  if (help) _Helplines(sphere),
                  for (final name in order)
                    if ([
                      for (final r in rowsOf(name))
                        if (r.first.text == null) r
                    ]
                        case final rows when rows.isNotEmpty) ...[
                      _heading(context, view.word(name)),
                      if (agent && rows.every((r) => _isShort(r, own)))
                        Wrap(spacing: 8, runSpacing: 8, children: [
                          for (final r in rows)
                            _small(context, itemOf(view, r, item)!)
                        ])
                      else
                        for (final r in rows)
                          _ItemRow(
                              view: view,
                              sphere: sphere,
                              words: r,
                              besides: item),
                    ],
                  for (final g in _games(s))
                    Padding(
                      padding: const EdgeInsets.only(bottom: 12),
                      child: ChessBoard(position: g.position, mine: g.mine),
                    ),
                  // What the owner sent stands with what came, by the minute.
                  for (final (:message, :last) in _talk([
                    for (final name in order)
                      for (final r in rowsOf(name).reversed)
                        if (r.first.text != null)
                          if (itemOf(view, r, item) case final v?)
                            (
                              from: GAtom(view.me),
                              text: textOf(v),
                              since: r.last.minute
                            ),
                  ], messagesOf(s, item)))
                    _Bubble(
                        view: view,
                        message: message,
                        time: last,
                        report: s.buttons.any((b) => b.entry == sphere.help)
                            ? () => _report(context, message)
                            : null),
                  const SizedBox(height: 8),
                  Wrap(spacing: 8, runSpacing: 4, children: [
                    for (final t in here.entries)
                      if ((_typed(t.value.first) == null ||
                              rest.contains(t.key)) &&
                          !(help && t.key == sphere.help))
                        OutlinedButton(
                          onPressed: view.busy != null
                              ? null
                              : () => pressOne(context, view, t.value,
                                  besides: item),
                          child: Text(_label(t)),
                        ),
                  ]),
                ]),
              ),
              for (final e in foot)
                _Bottom(view: view, ways: e.value, besides: item),
            ]),
          );
        },
      ));

  /// Whether [row] is no more than a person, or a thing of a short name, beside
  /// the one of this page.  A name that the owner wrote is no thing.
  bool _isShort(List<SphereWord> row, bool own) {
    final values = [
      for (final w in row)
        if (w.value case final v?
            when textOf(v) != view.me && _id(v) != _id(item))
          v
    ];
    return values.length == 1 &&
        row.every((w) => w.minute == null) &&
        itemOf(view, row, item) != null &&
        view.show(values.single).length <= 26 &&
        (!own ||
            view.isAgent(textOf(values.single)) ||
            pageFor(view, sphere, values.single) != null);
  }

  /// A person or a thing that stands beside others of its list.
  Widget _small(BuildContext context, GTerm of) {
    final chip = Container(
      padding: const EdgeInsets.symmetric(horizontal: 12, vertical: 8),
      constraints: const BoxConstraints(minHeight: 48),
      decoration: BoxDecoration(
          color: Colors.white,
          border: Border.all(color: _rim),
          borderRadius: BorderRadius.circular(14)),
      child: Row(mainAxisSize: MainAxisSize.min, children: [
        if (view.isAgent(textOf(of))) ...[
          _Avatar(view, of, size: 28),
          const SizedBox(width: 8),
        ],
        Flexible(
            child: _digits(view.show(of),
                style: Theme.of(context)
                    .textTheme
                    .bodyLarge
                    ?.copyWith(fontWeight: FontWeight.w600))),
      ]),
    );
    if (pageFor(view, sphere, of) == null) return chip;
    return InkWell(
        borderRadius: BorderRadius.circular(14),
        onTap: () => Navigator.of(context).push(MaterialPageRoute<void>(
            builder: (_) => _ItemPage(view: view, sphere: sphere, item: of))),
        child: chip);
  }

  /// What the person reads on the buttons [e], with the sign that tells them
  /// from others of their title.
  String _label(MapEntry<String, List<SphereButton>> e) {
    final b = e.value.first;
    final label = sphere.labelOf(b);
    return e.key == b.entry ? label : '${sphere.signOf(b)} $label'.trim();
  }

  /// The position of the game that the item is, with the owner's side: a
  /// move is offered to the one whose turn it is.
  Iterable<({String position, int mine})> _games(SphereScreenTerm s) sync* {
    for (final l in s.lists) {
      for (final r in l.rows) {
        final values = [
          for (final w in r)
            if (w.value case final v?) v
        ];
        final p = _position(values);
        final game = itemOf(view, r);
        if (p == null || game == null || _id(game) != _id(item)) continue;
        final turn = s.buttons.any((b) =>
            b.fields.any((f) => f.type == 'position') &&
            _position(b.shown.map((v) => v.value)) == p);
        final side = ChessPosition.of(p)!.side;
        yield (position: p, mine: turn ? side : 3 - side);
      }
    }
  }

  /// The person picks to whom to report [m].  The report begins with the name
  /// of the sender and a copy of the message (Children, 2026-12-31 13:47 UTC).
  Future<void> _report(BuildContext context, SphereMessage m) {
    final who = '${view.show(m.from)}: ', p = pictureOf(m.text);
    final about = p == null
        ? '$who${m.text}\n'
        : messageWith(p, '$who${wordsOf(m.text)}');
    return Navigator.of(context).push(MaterialPageRoute<void>(
        builder: (_) => _ItemPage(
            view: view,
            sphere: sphere,
            item: GAtom(view.me),
            list: 'Help',
            about: about)));
  }

  Future<void> _menu(BuildContext context, Map<String, List<SphereButton>> menu,
      Map<String, List<List<SphereWord>>> lists) async {
    final t = await showModalBottomSheet<String>(
      context: context,
      isScrollControlled: true,
      useSafeArea: true,
      builder: (context) => SafeArea(
        child: ListView(shrinkWrap: true, children: [
          for (final l in lists.entries)
            ExpansionTile(title: Text(l.key), children: [
              for (final r in l.value) ListTile(title: Text(sentence(view, r))),
            ]),
          // The acts by the headings of their lines in the contracts.
          for (final h in {for (final b in menu.values) b.first.heading}) ...[
            if (h.isNotEmpty)
              Padding(
                  padding: const EdgeInsets.fromLTRB(16, 12, 16, 0),
                  child: Semantics(
                      header: true,
                      child: Text(h,
                          style: Theme.of(context).textTheme.labelLarge))),
            for (final e in menu.entries)
              if (e.value.first.heading == h)
                ListTile(
                    title: Text(_label(e)),
                    onTap: () => Navigator.pop(context, e.key)),
          ],
          ListTile(
              title: Text(view.word('cancel')),
              textColor: Theme.of(context).colorScheme.primary,
              onTap: () => Navigator.pop(context)),
        ]),
      ),
    );
    if (t == null || !context.mounted) return;
    await pressOne(context, view, menu[t]!, besides: item);
  }
}

/// The text of the first of [values] that is a position of chess, or none.
String? _position(Iterable<GTerm> values) =>
    values.map(textOf).where((t) => ChessPosition.of(t) != null).firstOrNull;

/// A message on the page of a person or a group: who sent it, its text,
/// and the minute since which the phone has it, if the program told it.
typedef SphereMessage = ({GTerm from, String text, int? since});

/// The messages of the state that are of [item], the oldest first: the rows of
/// a list whose phrase is `X has the message T from Y`, on the page of Y, or
/// `X has the post T of Y in Z`, on that of Z.
List<SphereMessage> messagesOf(SphereScreenTerm s, GTerm item) {
  final id = _id(item);
  final found = <SphereMessage>[];
  for (final l in s.lists) {
    for (final (i, r) in l.rows.indexed) {
      if (_message(r) case (:final from, :final text, :final into)
          when _id(into ?? from) == id) {
        found.add((from: from, text: text, since: l.since[i]));
      }
    }
  }
  // The state has the newest first.
  return found.reversed.toList();
}

/// The messages [sent] and [came], each the oldest first, in one order by the
/// minute, and whether each is the last of its minute and its sender.
List<({SphereMessage message, bool last})> _talk(
    List<SphereMessage> sent, List<SphereMessage> came) {
  final all = [...sent, ...came];
  if (all.every((m) => m.since != null)) {
    final at = {for (final (i, m) in all.indexed) m: i};
    all.sort((a, b) => switch (a.since!.compareTo(b.since!)) {
          0 => at[a]!.compareTo(at[b]!),
          final c => c,
        });
  }
  return [
    for (final (i, m) in all.indexed)
      (
        message: m,
        last: i + 1 == all.length ||
            all[i + 1].since != m.since ||
            _id(all[i + 1].from) != _id(m.from)
      )
  ];
}

/// The message of a row, `X has the message T from Y` or `X has the message T of
/// Y in Z`, or none.
({GTerm from, String text, GTerm? into})? _message(List<SphereWord> r) {
  GTerm? after(String word) {
    for (final (i, w) in r.indexed) {
      if (w.text?.trim() == word && i + 1 < r.length) return r[i + 1].value;
    }
    return null;
  }

  final text = after('has the message') ?? after('has the post');
  final from = after('from'), of = after('of'), into = after('in');
  if (text == null) return null;
  if (from != null) return (from: from, text: textOf(text), into: null);
  return of == null || into == null
      ? null
      : (from: of, text: textOf(text), into: into);
}

class _Bubble extends StatelessWidget {
  final SphereView view;
  final SphereMessage message;

  /// Has the person report the message, or null where they may not.
  final VoidCallback? report;

  /// Whether the time of the message stands under it.
  final bool time;
  const _Bubble(
      {required this.view,
      required this.message,
      this.report,
      this.time = false});

  @override
  Widget build(BuildContext context) {
    final mine = textOf(message.from) == view.me;
    final colours = Theme.of(context).colorScheme;
    final bubble = Container(
        margin: const EdgeInsets.symmetric(vertical: 4),
        padding: const EdgeInsets.symmetric(horizontal: 12, vertical: 8),
        constraints:
            BoxConstraints(maxWidth: MediaQuery.sizeOf(context).width * .74),
        decoration: BoxDecoration(
            color: mine ? colours.primary : Colors.white,
            border: mine ? null : Border.all(color: _rim),
            borderRadius: BorderRadius.circular(18)),
        child: Column(crossAxisAlignment: CrossAxisAlignment.start, children: [
          if (!mine)
            _digits(view.show(message.from),
                style: TextStyle(
                    fontSize: 12,
                    fontWeight: FontWeight.bold,
                    color: colours.primary)),
          if (pictureOf(message.text) case final p?)
            MessagePicture(p, label: view.word('picture')),
          if (pictureOf(message.text) == null)
            Text(lineOf(message.text),
                style: TextStyle(color: mine ? colours.onPrimary : null))
          else if (wordsOf(message.text) case final t when t.isNotEmpty)
            Padding(
                padding: const EdgeInsets.only(top: 6),
                child: Text(t,
                    style: TextStyle(color: mine ? colours.onPrimary : null))),
        ]));
    final since = message.since;
    return Column(
        crossAxisAlignment:
            mine ? CrossAxisAlignment.end : CrossAxisAlignment.start,
        children: [
          _row(context, bubble, mine),
          if (time && since != null)
            Text(minuteOf(since), style: Theme.of(context).textTheme.bodySmall),
        ]);
  }

  Widget _row(BuildContext context, Widget bubble, bool mine) {
    final colours = Theme.of(context).colorScheme;
    return Align(
      alignment: mine ? Alignment.centerRight : Alignment.centerLeft,
      child: mine || report == null
          ? bubble
          : Row(mainAxisSize: MainAxisSize.min, children: [
              Flexible(child: bubble),
              IconButton(
                  tooltip: view.helpTitle,
                  icon: Icon(Icons.flag_outlined,
                      size: 20, color: colours.onSurfaceVariant),
                  onPressed: view.busy != null ? null : report),
            ]),
    );
  }
}

/// The way that the person picks of [ways], by what each names besides
/// [besides]: the first of them as its name, the others under it.
Future<SphereButton?> _pick(BuildContext context, SphereView view,
    List<SphereButton> ways, GTerm? besides) async {
  if (ways.length == 1) return ways.first;
  final skip = besides == null ? null : _id(besides);
  return showModalBottomSheet<SphereButton>(
    context: context,
    isScrollControlled: true,
    useSafeArea: true,
    builder: (context) => SafeArea(
      child: ConstrainedBox(
        constraints:
            BoxConstraints(maxHeight: MediaQuery.sizeOf(context).height * .8),
        child: ListView(shrinkWrap: true, children: [
          ListTile(
              title: Text(view.sphere.labelOf(ways.first),
                  style: Theme.of(context).textTheme.titleMedium)),
          for (final w in ways)
            if ([
              for (final v in w.shown)
                if (_id(v.value) != skip) v.value
            ]
                case [final one, ...final more])
              ListTile(
                leading: _Avatar(view, one),
                title: _digits(view.show(one)),
                subtitle: more.isEmpty
                    ? null
                    : _digits(more.map(view.show).join(', ')),
                onTap: () => Navigator.pop(context, w),
              ),
          ListTile(
              title: Text(view.word('cancel')),
              textColor: Theme.of(context).colorScheme.primary,
              onTap: () => Navigator.pop(context)),
        ]),
      ),
    ),
  );
}

/// Presses one of [ways], the buttons of one title: with more than one, the
/// person picks; then the person fills in the fields.  [text] stands in the
/// first field for a text, which the person may change.
Future<void> pressOne(
    BuildContext context, SphereView view, List<SphereButton> ways,
    {GTerm? besides, String? text}) async {
  final b = await _pick(context, view, ways, besides);
  if (b == null) return;
  if (b.fields.isEmpty) return view.press(b, const []);
  if (!context.mounted) return;
  final values = await showModalBottomSheet<List<GTerm>>(
      context: context,
      isScrollControlled: true,
      useSafeArea: true,
      builder: (_) => _Form(view: view, button: b, text: text));
  if (values != null) view.press(b, values);
}

/// The value of a field from the text [t]: a name or a message is a text,
/// whatever its characters; else a number is a number.  Null for no text.
GTerm? _fieldValue(SphereField f, String t) {
  final v = t.trim();
  if (v.isEmpty) return null;
  const texts = {'message', 'group', 'ward', 'act', 'contract'};
  final n = texts.contains(f.type) || f.name == 'name' ? null : int.tryParse(v);
  return n == null ? GAtom(v) : GInt(n);
}

/// What the person gives for a field: the fields of a motion are entries too.
class _Entry {
  final SphereField field;
  final text = TextEditingController();

  /// The end of the hours, whose beginning is [text].
  final until = TextEditingController();

  /// The agent, or the value of a choice.
  String? pick;
  Uint8List? picture;
  DateTime? day;

  /// The move that the person picked on the board of a position.
  GTerm? move;

  /// The motion of the state that the person took, or the one of the menu whose
  /// [parts] the person fills in.
  GStruct? standing;
  SphereMotion? motion;
  List<_Entry> parts = const [];
  _Entry(this.field);

  void take(SphereMotion? m, [GStruct? t]) {
    for (final p in parts) {
      p.dispose();
    }
    motion = m;
    standing = t;
    parts = [for (final f in m?.fields ?? const <SphereField>[]) _Entry(f)];
  }

  void dispose() {
    text.dispose();
    until.dispose();
    for (final p in parts) {
      p.dispose();
    }
  }

  bool get isAgent => const {'met', 'agent', 'new_phone'}.contains(field.from);

  /// The value, or null while the person has not given it.
  GTerm? value(SphereFile sphere) {
    if (isAgent || sphere.choices.containsKey(field.type)) {
      return pick == null ? null : GAtom(pick!);
    }
    if (picture case final p?) return GAtom(messageWith(p, text.text.trim()));
    switch (field.type) {
      case 'motion':
        final vs = [for (final p in parts) p.value(sphere)];
        return standing ??
            (motion == null || vs.contains(null)
                ? null
                : motionTerm(motion!, [for (final v in vs) v!]));
      case 'hours':
        final f = dayTimeOf(text.text), u = dayTimeOf(until.text);
        return f == null || u == null ? null : hoursTerm(f, u);
      case 'position':
        return move;
      case 'date':
        return day == null ? null : GInt(dayNumber(day!));
      case 'bylaws':
        final t = text.text.trim();
        return t.isEmpty ? null : officerBylaws(t);
    }
    return _fieldValue(field, text.text);
  }
}

/// The fields of a button: a menu of agents, of motions or of the values of a
/// choice, a time or a day that the person picks, or a text.
class _Form extends StatefulWidget {
  final SphereView view;
  final SphereButton button;
  final String? text;
  const _Form({required this.view, required this.button, this.text});

  @override
  State<_Form> createState() => _FormState();
}

class _FormState extends State<_Form> {
  late final List<_Entry> _entries = [
    for (final f in widget.button.fields) _Entry(f)
  ];

  @override
  void initState() {
    super.initState();
    final given = widget.text ?? '';
    if (_entries.where((e) => !e.isAgent).firstOrNull case final e?) {
      e.picture = pictureOf(given);
      e.text.text = e.picture == null ? given : wordsOf(given);
    }
  }

  @override
  void dispose() {
    for (final e in _entries) {
      e.dispose();
    }
    super.dispose();
  }

  /// The things that the lists name, for a field of a thing that is there: a
  /// group, or an act or a contract, by the words before it.
  List<String> _things(SphereField f) {
    final s = widget.view.screen;
    if (s == null || f.name == 'name' || f.type == 'message') return const [];
    return {
      for (final l in s.lists)
        for (final r in l.rows)
          for (final (i, w) in r.indexed)
            if (w.value != null &&
                i > 0 &&
                (r[i - 1].text ?? '').contains(f.type))
              textOf(w.value!)
    }.toList();
  }

  @override
  Widget build(BuildContext context) => ListenableBuilder(
      listenable: widget.view, builder: (context, _) => _sheet(context));

  Widget _sheet(BuildContext context) {
    final b = widget.button, view = widget.view;
    // The phones of a field are near only while the place is open.
    final closed = !view.placeOpen &&
        b.fields
            .any((f) => const {'met', 'new_phone', 'created'}.contains(f.from));
    final values = [for (final e in _entries) e.value(view.sphere)];
    // An agent that is created takes the key of a new phone.
    final noPhone = b.fields.any((f) => f.from == 'created') &&
        (view.screen?.newPhones.isEmpty ?? true);
    final ready = !values.contains(null) && !noPhone;
    return SafeArea(
      child: Padding(
        padding: EdgeInsets.fromLTRB(
            16, 16, 16, 16 + MediaQuery.viewInsetsOf(context).bottom),
        child: Column(
          mainAxisSize: MainAxisSize.min,
          crossAxisAlignment: CrossAxisAlignment.stretch,
          children: [
            if (closed)
              FilledButton(
                  key: const Key('open place'),
                  onPressed:
                      view.busy != null ? null : () => view.place(open: true),
                  child: Text(view.word('Open place'))),
            if (noPhone) _Nobody(view),
            Flexible(
              child: SingleChildScrollView(
                child: Column(
                    crossAxisAlignment: CrossAxisAlignment.stretch,
                    children: [
                      for (final e in _entries) ..._entry(context, e, '')
                    ]),
              ),
            ),
            const SizedBox(height: 12),
            Row(children: [
              Expanded(
                child: FilledButton(
                    key: const Key('send'),
                    onPressed: ready
                        ? () =>
                            Navigator.pop(context, [for (final v in values) v!])
                        : null,
                    child: Text(view.sphere.labelOf(b))),
              ),
              const SizedBox(width: 8),
              OutlinedButton(
                  onPressed: () => Navigator.pop(context),
                  child: Text(view.word('cancel'))),
            ]),
          ],
        ),
      ),
    );
  }

  /// The field [e]; [at] is the way to it from the button, for its key.
  List<Widget> _entry(BuildContext context, _Entry e, String at) {
    final f = e.field, view = widget.view, key = '$at${f.name}';
    final alone = widget.button.fields.length == 1 && at.isEmpty;
    final choices = view.sphere.choices[f.type];
    return [
      _heading(context, f.from == 'met' ? f.type : f.name),
      if (e.isAgent)
        _agents(e)
      else if (choices != null)
        for (final c in choices)
          _choice(Key('choice ${c.name}'), '${c.icon} ${c.name}'.trim(),
              e.pick == c.name, () => e.pick = c.name)
      else
        ...switch (f.type) {
          'motion' => _motions(context, e, at),
          'hours' => [
              Row(children: [
                const ExcludeSemantics(
                    child: Text('🌙', style: TextStyle(fontSize: 24))),
                for (final (c, w) in [(e.text, 'from'), (e.until, 'to')]) ...[
                  const SizedBox(width: 12),
                  Expanded(
                      child: _text(context, c,
                          key: Key('field $key $w'),
                          label: view.word(w),
                          time: true)),
                ],
              ]),
            ],
          'position' => [
              if (_position(widget.button.shown.map((v) => v.value))
                  case final p?)
                ChessBoard(
                    key: Key('field $key'),
                    position: p,
                    mine: ChessPosition.of(p)!.side,
                    onPicked: (m) => setState(() => e.move = m?.on(p))),
            ],
          'date' => [
              OutlinedButton(
                  key: Key('field $key'),
                  onPressed: () => _pickDay(context, e),
                  child: Text(e.day == null
                      ? view.word('choose a day')
                      : MaterialLocalizations.of(context)
                          .formatFullDate(e.day!))),
            ],
          'bylaws' => [
              _text(context, e.text,
                  key: Key('field $key'), label: view.word('purpose')),
              _choice(null, view.word('Any officer decides'), true, () {}),
            ],
          _ => [
              _text(context, e.text,
                  key: Key('field $key'), first: alone, time: _isTime(f)),
              if (e.picture case final p?)
                _Attached(view, p,
                    onRemove: () => setState(() => e.picture = null)),
              Wrap(spacing: 4, children: [
                if (f.type == 'message')
                  PictureButton(
                      word: view.word,
                      pick: view.pickPicture,
                      onPicture: (p) {
                        if (mounted) setState(() => e.picture = p);
                      }),
                for (final t in _things(f))
                  ActionChip(
                      label: Text(t),
                      onPressed: () => setState(() => e.text.text = t)),
              ]),
            ],
        },
    ];
  }

  Widget _text(BuildContext context, TextEditingController c,
          {required Key key,
          String? label,
          bool first = false,
          bool time = false}) =>
      TextField(
        key: key,
        controller: c,
        autofocus: first && !time,
        readOnly: time,
        onTap: time ? () => _pickTime(context, c, () => setState(() {})) : null,
        decoration: InputDecoration(
            labelText: label,
            isDense: true,
            border:
                OutlineInputBorder(borderRadius: BorderRadius.circular(12))),
        onChanged: (_) => setState(() {}),
      );

  /// A line with a round sign, which is on where it is taken.
  Widget _choice(Key? key, String title, bool taken, VoidCallback take) =>
      ListTile(
        key: key,
        dense: true,
        title: Text(title),
        selected: taken,
        trailing:
            Icon(taken ? Icons.radio_button_checked : Icons.radio_button_off),
        onTap: () => setState(take),
      );

  /// The motions that the person gave or the state has, then those of the menu, each by its words,
  /// with the fields of the one that is taken under it.
  List<Widget> _motions(BuildContext context, _Entry e, String at) {
    final view = widget.view, s = view.screen;
    if (s == null) return const [];
    return [
      for (final (i, t) in view.standing.indexed)
        for (final m in s.motions)
          if (m.name == t.functor)
            _choice(
                Key('standing $at$i'),
                view.motionWords(m, t),
                e.standing != null && formatTerm(e.standing!) == formatTerm(t),
                () => e.take(null, t)),
      for (final m in s.motions) ...[
        _choice(Key('motion $at${m.name}'), view.motionWords(m),
            identical(e.motion, m) || e.motion?.name == m.name, () {
          if (e.motion?.name != m.name) e.take(m);
        }),
        if (e.motion?.name == m.name)
          Padding(
            padding: const EdgeInsets.only(left: 16),
            child: Column(
                crossAxisAlignment: CrossAxisAlignment.stretch,
                children: [
                  for (final (i, p) in e.parts.indexed)
                    ..._entry(context, p, '$at${m.name} ${i + 1} '),
                ]),
          ),
      ],
    ];
  }

  Future<void> _pickDay(BuildContext context, _Entry e) async {
    final now = DateTime.now();
    final d = await showDatePicker(
        context: context,
        initialDate: e.day ?? now,
        firstDate: DateTime(now.year, now.month, now.day),
        lastDate: DateTime(now.year + 5));
    if (d != null && mounted) setState(() => e.day = d);
  }

  Widget _agents(_Entry e) {
    final f = e.field, view = widget.view, s = view.screen;
    final agents = [
      for (final k in switch (f.from) {
            'met' => s?.near,
            'new_phone' => s?.newPhones,
            _ => s?.known
          } ??
          const <String>[])
        if (view.mayBe(k, f.type == 'ward' ? 'child' : f.type)) k
    ];
    if (agents.isEmpty && f.from != 'agent') return _Nobody(view);
    return Column(children: [
      for (final k in agents)
        ListTile(
          leading: _Avatar(view, GAtom(k)),
          title: _digits(view.show(GAtom(k))),
          selected: e.pick == k,
          trailing: Icon(e.pick == k
              ? Icons.radio_button_checked
              : Icons.radio_button_off),
          onTap: () => setState(() => e.pick = k),
        ),
    ]);
  }
}
