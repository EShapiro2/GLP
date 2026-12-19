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

Widget _personRow(int id, PersonStatusView p, bool session) {
  final link = linkStatusWords(
      linkStatus(session: session, glpLinkOpen: p.linked));
  return Padding(
    key: personRowKey(id, displayText(p.key)),
    padding: const EdgeInsets.symmetric(vertical: 3),
    child: Text([
      personName(p.key),
      p.relationWords,
      link,
      if (p.vouchEnded) 'Vouch ended',
    ].join(' · ')),
  );
}
