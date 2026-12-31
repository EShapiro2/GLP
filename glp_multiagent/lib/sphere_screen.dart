/// The screens of a Grassroots Sphere App, drawn from what the program of the
/// sphere told its person ([SphereView]) and from nothing else.
///
/// Before the person has undertaken the contract, its text and one button.
/// Then a tab for each list of the sphere, with its rows; the open questions
/// above them, each with yes and no; the volitions that wait, each with
/// cancel; and the buttons that name nobody.  A row opens the page of the
/// person or the thing that it names, with each button that names it; the
/// persons and the things that such a button names besides are rows to pick
/// from.  An act that only ends something stands behind a menu.  Nobody types
/// a name but that of a new thing.
library;

import 'package:flutter/material.dart';

import 'sphere_host.dart';
import 'ui_runtime/term.dart';

/// The acts that only end something, by their titles, where the program does
/// not say it of a button ([SphereButton.ends]).
const Set<String> _ending = {
  'Unfriend', 'Person unfriend', 'Child unfriend', 'Child end', //
  'Guardian unfriend', 'Resign', 'End guardian', 'Of age', 'Leave', 'Close',
  'Remove', 'Child leave', 'Child close', 'Child remove', 'Child withdraw',
  'Guardian close', 'Withdraw agreement to guardian', 'Agree to end',
  'Withdraw agreement to end',
};

/// The types of a field that names a part of a contract: its button stands
/// behind the menu too.
const Set<String> _ofContract = {'act', 'contract'};

bool _behindMenu(SphereButton b) =>
    (b.ends ?? _ending.contains(b.title)) ||
    b.fields.any((f) => _ofContract.contains(f.type));

class SphereSurface extends StatefulWidget {
  final SphereView view;

  /// The sphere's name.
  final String title;

  /// Shows what a tester reports, if the build has it.
  final VoidCallback? onReport;
  const SphereSurface(
      {super.key, required this.view, required this.title, this.onReport});

  @override
  State<SphereSurface> createState() => _SphereSurfaceState();
}

class _SphereSurfaceState extends State<SphereSurface> {
  String? _tab;

  SphereView get view => widget.view;

  @override
  Widget build(BuildContext context) => ListenableBuilder(
        listenable: view,
        builder: (context, _) {
          final s = view.screen;
          return Scaffold(
            appBar: AppBar(
              title: Text('${view.icon} ${widget.title}'.trim()),
              actions: [
                if (s != null && s.undertaken && view.placeOpen != null)
                  Row(children: [
                    const Text('Nearby'),
                    Switch(
                        key: const Key('nearby'),
                        value: view.placeOpen!,
                        onChanged: view.busy != null
                            ? null
                            : (on) => view.place(open: on)),
                  ]),
                if (widget.onReport != null)
                  IconButton(
                      key: const Key('report'),
                      tooltip: 'Report',
                      icon: const Icon(Icons.article_outlined),
                      onPressed: widget.onReport),
              ],
              bottom: PreferredSize(
                preferredSize: const Size.fromHeight(4),
                child: view.busy == null
                    ? const SizedBox(height: 4)
                    : const LinearProgressIndicator(),
              ),
            ),
            body: s == null
                ? const Center(child: Text('Starting…'))
                : s.undertaken
                    ? _sphere(context, s)
                    : _Undertake(view: view),
          );
        },
      );

  Widget _sphere(BuildContext context, SphereScreenTerm s) {
    final names = [for (final l in s.lists) l.name];
    // The first tab is that of the first list with a row, until the person
    // chooses one.
    final open = names.contains(_tab)
        ? _tab
        : (s.lists.where((l) => l.rows.isNotEmpty).firstOrNull ??
                s.lists.firstOrNull)
            ?.name;
    final list = s.lists.where((l) => l.name == open).firstOrNull;
    final free = [
      for (final b in s.buttons)
        if (b.shown.isEmpty) b
    ];
    return ListView(
      padding: const EdgeInsets.all(12),
      children: [
        if (view.notice != null)
          Card(
              child: ListTile(
                  leading: const Icon(Icons.info_outline),
                  title: Text(view.notice!))),
        for (final q in s.questions) _Question(view: view, question: q),
        for (final v in s.waiting) _Waiting(view: view, vol: v, screen: s),
        if (view.placeOpen ?? false) _Nearby(view: view, screen: s),
        SingleChildScrollView(
          scrollDirection: Axis.horizontal,
          child: Row(children: [
            for (final l in s.lists)
              Padding(
                padding: const EdgeInsets.symmetric(horizontal: 4),
                child: ChoiceChip(
                  key: Key('tab ${l.name}'),
                  label: Text(l.rows.isEmpty
                      ? l.name
                      : '${l.name} ${l.rows.length}'),
                  selected: l.name == open,
                  onSelected: (_) => setState(() => _tab = l.name),
                ),
              ),
          ]),
        ),
        const SizedBox(height: 8),
        if (list != null && list.rows.isEmpty)
          Padding(
              padding: const EdgeInsets.all(16),
              child: Text('${list.name}: nothing here yet.',
                  style: Theme.of(context).textTheme.bodyMedium)),
        if (list != null)
          for (final r in list.rows) _row(context, r),
        const Divider(),
        Wrap(spacing: 8, runSpacing: 8, children: [
          for (final b in free)
            if (!(b.fields.length == 1 && b.fields.single.from == 'met'))
              _ActButton(view: view, button: b),
        ]),
      ],
    );
  }

  Widget _row(BuildContext context, List<SphereWord> words) {
    final item = itemOf(words, view.me);
    return Card(
      child: ListTile(
        title: Text(item == null ? sentence(view, words) : view.show(item)),
        subtitle: item == null ? null : Text(sentence(view, words)),
        trailing: item == null ? null : const Icon(Icons.chevron_right),
        onTap: item == null
            ? null
            : () => Navigator.of(context).push(MaterialPageRoute<void>(
                builder: (_) => _ItemPage(view: view, item: item))),
      ),
    );
  }
}

/// The person or the thing that a row is of: the first value that is not the
/// owner of the phone.
GTerm? itemOf(List<SphereWord> words, String me) {
  for (final w in words) {
    final v = w.value;
    if (v != null && textOf(v) != me) return v;
  }
  return null;
}

/// The words of a phrase as the person reads them.
String sentence(SphereView view, List<SphereWord> words) {
  final b = StringBuffer();
  for (final w in words) {
    b.write(w.text ?? view.show(w.value!));
  }
  // The program's phrases are of a person named: "Alice knows Bob".
  final t = b
      .toString()
      .replaceFirst(RegExp(r'^you is '), 'You are ')
      .replaceFirst(RegExp(r'^you has '), 'You have ')
      .replaceFirst(RegExp(r'^you knows '), 'You know ')
      .replaceFirst(RegExp(r'^you counts '), 'You count ');
  return t.isEmpty ? t : t[0].toUpperCase() + t.substring(1);
}

class _Undertake extends StatelessWidget {
  final SphereView view;
  const _Undertake({required this.view});

  @override
  Widget build(BuildContext context) => Column(children: [
        Expanded(
          child: ListView(padding: const EdgeInsets.all(16), children: [
            for (final (i, t) in view.texts.indexed)
              ExpansionTile(
                key: PageStorageKey('text ${t.name}'),
                initiallyExpanded: i == 0,
                title: Text(t.name),
                children: [
                  for (final l in t.lines)
                    Padding(
                        padding: const EdgeInsets.fromLTRB(16, 4, 16, 4),
                        child: Align(
                            alignment: Alignment.centerLeft, child: Text(l))),
                ],
              ),
          ]),
        ),
        Padding(
          padding: const EdgeInsets.all(16),
          child: SizedBox(
            width: double.infinity,
            child: FilledButton(
                key: const Key('undertake'),
                onPressed: view.busy != null ? null : view.undertake,
                child: const Text('I undertake to keep this contract')),
          ),
        ),
      ]);
}

class _Question extends StatelessWidget {
  final SphereView view;
  final SphereQuestion question;
  const _Question({required this.view, required this.question});

  @override
  Widget build(BuildContext context) => Card(
        color: Theme.of(context).colorScheme.secondaryContainer,
        child: Padding(
          padding: const EdgeInsets.all(12),
          child: Column(crossAxisAlignment: CrossAxisAlignment.start, children: [
            Text(sentence(view, question.words),
                style: Theme.of(context).textTheme.titleMedium),
            Row(mainAxisAlignment: MainAxisAlignment.end, children: [
              TextButton(
                  onPressed: view.busy != null
                      ? null
                      : () => view.answer(question, false),
                  child: const Text('No')),
              FilledButton(
                  onPressed: view.busy != null
                      ? null
                      : () => view.answer(question, true),
                  child: const Text('Yes')),
            ]),
          ]),
        ),
      );
}

class _Waiting extends StatelessWidget {
  final SphereView view;
  final GTerm vol;
  final SphereScreenTerm screen;
  const _Waiting(
      {required this.view, required this.vol, required this.screen});

  @override
  Widget build(BuildContext context) => Card(
        child: ListTile(
          leading: const Icon(Icons.hourglass_empty),
          title: Text('Waits: ${volText(view, vol)}'),
          trailing: TextButton(
              onPressed: view.busy != null ? null : () => view.cancel(vol),
              child: const Text('Cancel')),
        ),
      );
}

/// What a volition is of: the names of the other agents that its act needs.
String volText(SphereView view, GTerm vol) {
  if (vol case GStruct(functor: 'vol', args: [_, GList(:final items), ...])) {
    final others = [
      for (final a in items)
        if (textOf(a) != view.me) view.show(a)
    ];
    return others.isEmpty ? 'your act' : 'an act with ${others.join(' and ')}';
  }
  return 'your act';
}

/// The persons whose phones are near, each with the acts that need a phone
/// that is near.
class _Nearby extends StatelessWidget {
  final SphereView view;
  final SphereScreenTerm screen;
  const _Nearby({required this.view, required this.screen});

  @override
  Widget build(BuildContext context) {
    final met = [
      for (final b in screen.buttons)
        if (b.shown.isEmpty &&
            b.fields.length == 1 &&
            b.fields.single.from == 'met')
          b
    ];
    return Card(
      child: Column(crossAxisAlignment: CrossAxisAlignment.start, children: [
        ListTile(
            title: const Text('Nearby'),
            subtitle: screen.near.isEmpty
                ? const Text('No phone is near. Both phones must have '
                    'Nearby on.')
                : null),
        for (final k in screen.near)
          ListTile(
            title: Text(view.show(GAtom(k))),
            trailing: Wrap(spacing: 4, children: [
              for (final b in met)
                FilledButton.tonal(
                    onPressed: view.busy != null
                        ? null
                        : () => view.press(b, [GAtom(k)]),
                    child: Text(b.title)),
            ]),
          ),
      ]),
    );
  }
}

/// The page of a person or a thing: its name, and each button that names it.
class _ItemPage extends StatelessWidget {
  final SphereView view;
  final GTerm item;
  const _ItemPage({required this.view, required this.item});

  @override
  Widget build(BuildContext context) => ListenableBuilder(
        listenable: view,
        builder: (context, _) {
          final s = view.screen ?? const SphereScreenTerm();
          final id = formatTerm(item);
          final here = <String, List<SphereButton>>{};
          final menu = <String, List<SphereButton>>{};
          for (final b in s.buttons) {
            if (!b.shown.any((v) => formatTerm(v.value) == id)) continue;
            ((_behindMenu(b) ? menu : here)[b.title] ??= []).add(b);
          }
          final key = textOf(item);
          final person = SphereView.isKey(key) || s.known.contains(key);
          return Scaffold(
            appBar: AppBar(
              title: Text(view.show(item)),
              actions: [
                if (person)
                  IconButton(
                      key: const Key('name'),
                      tooltip: 'Give a name',
                      icon: const Icon(Icons.edit),
                      onPressed: () => _name(context, key)),
                if (menu.isNotEmpty)
                  PopupMenuButton<String>(
                    key: const Key('ends'),
                    icon: const Icon(Icons.more_horiz),
                    onSelected: (t) =>
                        pressOne(context, view, menu[t]!, besides: item),
                    itemBuilder: (_) => [
                      for (final t in menu.keys)
                        PopupMenuItem(value: t, child: Text(t))
                    ],
                  ),
              ],
              bottom: PreferredSize(
                  preferredSize: const Size.fromHeight(4),
                  child: view.busy == null
                      ? const SizedBox(height: 4)
                      : const LinearProgressIndicator()),
            ),
            body: ListView(padding: const EdgeInsets.all(12), children: [
              for (final l in s.lists)
                for (final r in l.rows)
                  if (r.any((w) => w.value != null && formatTerm(w.value!) == id))
                    ListTile(
                        dense: true,
                        title: Text(sentence(view, r)),
                        subtitle: Text(l.name)),
              const Divider(),
              for (final t in here.entries)
                Padding(
                  padding: const EdgeInsets.symmetric(vertical: 4),
                  child: FilledButton.tonal(
                    onPressed: view.busy != null
                        ? null
                        : () => pressOne(context, view, t.value, besides: item),
                    child: Text(t.key),
                  ),
                ),
            ]),
          );
        },
      );

  Future<void> _name(BuildContext context, String key) async {
    final name = await _askText(context, 'Name', view.screen?.names[key] ?? '');
    if (name != null && name.isNotEmpty) view.giveName(key, name);
  }
}

class _ActButton extends StatelessWidget {
  final SphereView view;
  final SphereButton button;
  const _ActButton({required this.view, required this.button});

  @override
  Widget build(BuildContext context) => FilledButton.tonal(
        onPressed: view.busy != null
            ? null
            : () => pressOne(context, view, [button]),
        child: Text(button.title),
      );
}

/// Presses one of [ways], the buttons of one title: with more than one, the
/// person picks by what they name besides [besides]; then the person fills in
/// the fields.
Future<void> pressOne(
    BuildContext context, SphereView view, List<SphereButton> ways,
    {GTerm? besides}) async {
  var b = ways.first;
  if (ways.length > 1) {
    final skip = besides == null ? null : formatTerm(besides);
    final picked = await showModalBottomSheet<SphereButton>(
      context: context,
      builder: (context) => SafeArea(
        child: ListView(shrinkWrap: true, children: [
          ListTile(title: Text('${ways.first.title}: with whom?')),
          for (final w in ways)
            ListTile(
              title: Text([
                for (final v in w.shown)
                  if (formatTerm(v.value) != skip) view.show(v.value)
              ].join(', ')),
              onTap: () => Navigator.pop(context, w),
            ),
        ]),
      ),
    );
    if (picked == null) return;
    b = picked;
  }
  if (b.fields.isEmpty) return view.press(b, const []);
  if (!context.mounted) return;
  final values = await showModalBottomSheet<List<GTerm>>(
      context: context,
      isScrollControlled: true,
      builder: (_) => _Form(view: view, button: b));
  if (values != null) view.press(b, values);
}

/// The fields of a button: a menu of agents, or a text.
class _Form extends StatefulWidget {
  final SphereView view;
  final SphereButton button;
  const _Form({required this.view, required this.button});

  @override
  State<_Form> createState() => _FormState();
}

class _FormState extends State<_Form> {
  late final List<TextEditingController> _texts = [
    for (final _ in widget.button.fields) TextEditingController()
  ];
  late final List<String?> _picks = [
    for (final _ in widget.button.fields) null
  ];

  @override
  void dispose() {
    for (final t in _texts) {
      t.dispose();
    }
    super.dispose();
  }

  /// The groups, or other things, that the lists name, for a field of a thing
  /// that is there.
  List<String> _things(SphereField f) {
    final s = widget.view.screen;
    if (s == null || f.name == 'name' || f.type != 'group') return const [];
    return {
      for (final l in s.lists)
        for (final r in l.rows)
          for (final (i, w) in r.indexed)
            if (w.value != null &&
                i > 0 &&
                (r[i - 1].text ?? '').contains('group'))
              textOf(w.value!)
    }.toList();
  }

  GTerm? _value(int i) {
    final f = widget.button.fields[i];
    if (f.from == 'met' || f.from == 'agent') {
      return _picks[i] == null ? null : GAtom(_picks[i]!);
    }
    final t = _texts[i].text.trim();
    if (t.isEmpty) return null;
    // A name or a message is a text, whatever its characters; else a number
    // is a number.
    const texts = {'message', 'group', 'ward', 'act', 'contract'};
    final n = texts.contains(f.type) ? null : int.tryParse(t);
    return n == null ? GAtom(t) : GInt(n);
  }

  @override
  Widget build(BuildContext context) {
    final b = widget.button;
    final values = [for (var i = 0; i < b.fields.length; i++) _value(i)];
    final ready = !values.contains(null);
    return Padding(
      padding: EdgeInsets.fromLTRB(
          16, 16, 16, 16 + MediaQuery.viewInsetsOf(context).bottom),
      child: Column(
        mainAxisSize: MainAxisSize.min,
        crossAxisAlignment: CrossAxisAlignment.stretch,
        children: [
          Text(b.title, style: Theme.of(context).textTheme.titleLarge),
          for (final (i, f) in b.fields.indexed)
            if (f.from == 'met' || f.from == 'agent')
              _menu(i, f)
            else ...[
              TextField(
                key: Key('field ${f.name}'),
                controller: _texts[i],
                autofocus: i == 0,
                decoration: InputDecoration(labelText: _label(f)),
                onChanged: (_) => setState(() {}),
              ),
              Wrap(spacing: 4, children: [
                for (final t in _things(f))
                  ActionChip(
                      label: Text(t),
                      onPressed: () => setState(() => _texts[i].text = t)),
              ]),
            ],
          const SizedBox(height: 12),
          FilledButton(
              key: const Key('send'),
              onPressed: ready
                  ? () => Navigator.pop(context, [for (final v in values) v!])
                  : null,
              child: Text(b.title)),
        ],
      ),
    );
  }

  String _label(SphereField f) =>
      f.name == 'name' ? 'Name of the ${f.type}' : _capital(f.name);

  Widget _menu(int i, SphereField f) {
    final s = widget.view.screen;
    final agents = f.from == 'met' ? s?.near : s?.known;
    return Wrap(spacing: 8, children: [
      if (agents == null || agents.isEmpty)
        Text(f.from == 'met' ? 'No phone is near.' : 'You know nobody yet.'),
      for (final k in agents ?? const <String>[])
        ChoiceChip(
            label: Text(widget.view.show(GAtom(k))),
            selected: _picks[i] == k,
            onSelected: (_) => setState(() => _picks[i] = k)),
    ]);
  }
}

String _capital(String s) =>
    s.isEmpty ? s : s[0].toUpperCase() + s.substring(1);

Future<String?> _askText(BuildContext context, String label, String now) {
  final c = TextEditingController(text: now);
  return showDialog<String>(
    context: context,
    builder: (context) => AlertDialog(
      content: TextField(
          key: const Key('text'),
          controller: c,
          autofocus: true,
          decoration: InputDecoration(labelText: label)),
      actions: [
        TextButton(
            onPressed: () => Navigator.pop(context),
            child: const Text('Cancel')),
        FilledButton(
            onPressed: () => Navigator.pop(context, c.text.trim()),
            child: const Text('Save')),
      ],
    ),
  );
}
