/// `people_home`, the widget home.vglp declares for its output, Stream(Output)
/// (programs/social/graph/core/home.vglp; self.glp, Output ::= Notice ;
/// PersonStatus): each person the agent knows listed once, by the latest
/// status the agent wrote for them, status(K, R, M, L, V), with its
/// Relationship, Link and Vouch; and under it the thread of notices, drawn by
/// the default widget of its type as it was drawn before (the browser design,
/// "Screens", "Each person's status": "Home now also lists each person the
/// agent knows, once, with a status read from the agent's own state, never
/// from the notices"; "The thread of notices stays as it is").
///
/// - Relationship: Friend, Ward or Known, R being friend, ward or known; for
///   a browser, M marked(V), also "vouched by G", V vouched(G), or
///   "unvouched", V nobody, but for the person's own ward, which reads Ward
///   alone.  A person whose latest status is stranger is not listed.
/// - Link, the network first ([linkStatus]): the layer's sessions with K,
///   read from [PeerSessionsScope], and L, linked or unlinked.  Where no
///   sessions are above the widget, no session is held.
/// - Vouch: "Vouch ended" where V is ended.
library;

import 'package:flutter/material.dart';

import 'bridge.dart';
import 'construct_family.dart';
import 'named_widgets.dart' show personName;
import 'nicknames.dart';
import 'peer_sessions.dart';
import 'term.dart';

/// The name a widget declaration gives [peopleHome]:
/// `Stream(Output) =::= people_home.`
const String peopleHomeName = 'people_home';

/// The key the construct family finds [peopleHome] by.
const String peopleHomeKey = '$peopleHomeName/0';

/// The key of the row of the person of key [k] in the list of construct [id].
ValueKey<String> personRowKey(int id, String k) => ValueKey('$id:person:$k');

/// One person's status as the agent last wrote it.
class PersonStatusView {
  final GTerm key;
  final String relation;
  final GTerm marked;
  final bool linked;
  final bool vouchEnded;
  const PersonStatusView(
      this.key, this.relation, this.marked, this.linked, this.vouchEnded);

  /// `status(K, R, M, L, V)`, or null where [t] is not one.
  static PersonStatusView? of(GTerm t) {
    final (f, xs) = ctorArgs(t);
    if (f != 'status' || xs.length != 5) return null;
    return PersonStatusView(xs[0], ctorArgs(xs[1]).$1, xs[2],
        ctorArgs(xs[3]).$1 == 'linked', ctorArgs(xs[4]).$1 == 'ended');
  }

  /// The person's Relationship in words.  Since fix round 1 (2026-12-19,
  /// device run 9): a ward, the person's own, reads Ward alone, the person
  /// being its voucher, neither "vouched by G" nor "unvouched" (the browser
  /// design, "Screens", "Each person's status", Relationship).  Until then
  /// its mark was read as any browser's, and Bob's own ward read "Ward,
  /// unvouched".
  String get relationWords {
    if (relation == 'ward') return 'Ward';
    final r = switch (relation) {
      'friend' => 'Friend',
      _ => 'Known',
    };
    final (m, ms) = ctorArgs(marked);
    if (m != 'marked' || ms.length != 1) return r;
    final (v, vs) = ctorArgs(ms[0]);
    if (v == 'vouched' && vs.length == 1) {
      return '$r, vouched by ${personName(vs[0])}';
    }
    return '$r, unvouched';
  }
}

/// The persons of the output [items], each once, by the latest status
/// written for them, in the order each was first written; a person whose
/// latest status is stranger left out.
List<PersonStatusView> latestStatuses(List<GTerm> items) {
  final latest = <String, PersonStatusView>{};
  for (final e in items) {
    final s = PersonStatusView.of(e);
    if (s == null) continue;
    latest[displayText(s.key)] = s;
  }
  return [
    for (final s in latest.values)
      if (s.relation != 'stranger') s
  ];
}

Widget peopleHome(
    BuildContext context,
    OpenConstruct construct,
    GTerm dflt,
    GTerm view,
    List<int> at,
    void Function(GTerm path, GTerm raw) grant,
    GTerm? output) {
  final items = view is GList ? view.items : const <GTerm>[];
  final people = latestStatuses(items);
  final notices = [
    for (final e in items)
      if (PersonStatusView.of(e) == null) e
  ];
  final sessions = PeerSessionsScope.of(context);
  return Column(
    crossAxisAlignment: CrossAxisAlignment.start,
    children: [
      for (final p in people)
        _personRow(construct.id, p,
            sessions?.hasSession(displayText(p.key)) ?? false),
      if (people.isNotEmpty && notices.isNotEmpty) const Divider(),
      // The thread of notices, by the default widget of its type, as it was
      // drawn before people_home was declared.
      ConstructView(
        construct: OpenConstruct(construct.id, dflt, GList(notices)),
        grant: grant,
        output: output,
        card: false,
      ),
    ],
  );
}

/// The key of the button that names a person on their row, and of its dialog's field.
ValueKey<String> nicknameButtonKey(int id, String k) => ValueKey('$id:nickname:$k');
const ValueKey<String> nicknameFieldKey = ValueKey('nickname:field');

/// The key shown short beside a nickname: its first eight characters.
String shortKey(String k) => k.length > 12 ? '${k.substring(0, 8)}…' : k;

/// Since 2026-12-27: the row names the person by their nickname where the device's person gave one, the key beside
/// it, and has a button to give, change or take away the nickname (nicknames.dart).
Widget _personRow(int id, PersonStatusView p, bool session) {
  final link = linkStatusWords(
      linkStatus(session: session, glpLinkOpen: p.linked));
  final k = displayText(p.key);
  final nick = nicknames.of(k);
  return Padding(
    key: personRowKey(id, k),
    padding: const EdgeInsets.symmetric(vertical: 3),
    child: Row(children: [
      Expanded(
        child: Text([
          if (nick != null) '$nick (${shortKey(k)})' else personName(p.key),
          p.relationWords,
          link,
          if (p.vouchEnded) 'Vouch ended',
        ].join(' · ')),
      ),
      Builder(
        builder: (context) => IconButton(
          key: nicknameButtonKey(id, k),
          tooltip: nick == null ? 'Give a nickname' : 'Change the nickname',
          visualDensity: VisualDensity.compact,
          icon: const Icon(Icons.edit_outlined, size: 18),
          onPressed: () => editNickname(context, k),
        ),
      ),
    ]),
  );
}

/// Ask the person for the nickname of [key], and keep it: Save keeps what she typed, an empty name taking the
/// nickname away, and Remove takes it away.
Future<void> editNickname(BuildContext context, String key) async {
  final had = nicknames.of(key);
  final field = TextEditingController(text: had ?? '');
  final name = await showDialog<String>(
    context: context,
    builder: (context) => AlertDialog(
      title: Text(had == null ? 'Give a nickname' : 'Change the nickname'),
      content: Column(mainAxisSize: MainAxisSize.min, crossAxisAlignment: CrossAxisAlignment.start, children: [
        Text('Only you see it, on this device. Their key: ${shortKey(key)}',
            style: Theme.of(context).textTheme.bodySmall),
        TextField(
          key: nicknameFieldKey,
          controller: field,
          autofocus: true,
          maxLength: Nicknames.maxLength,
          decoration: const InputDecoration(labelText: 'Nickname'),
          onSubmitted: (v) => Navigator.of(context).pop(v),
        ),
      ]),
      actions: [
        if (had != null) TextButton(onPressed: () => Navigator.of(context).pop(''), child: const Text('Remove')),
        TextButton(onPressed: () => Navigator.of(context).pop(), child: const Text('Cancel')),
        FilledButton(onPressed: () => Navigator.of(context).pop(field.text), child: const Text('Save')),
      ],
    ),
  );
  if (name != null) nicknames.set(key, name);
}
