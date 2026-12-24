/// `people_card`, the widget home.vglp declares for its cards about people
/// (programs/social/graph/core/home.vglp): each card one sentence, the
/// person's mark in it where home wrote one ("Wendy, browser, vouched for by
/// Alice, unverified"), and one button labelled for the act, in place of the
/// default form's field names (Friend, Other, List(Word), Introduce):
///
/// - `nearby(F, B?)`: "Bob is nearby", Befriend, granting `befriend`;
/// - `introduction(F, O, Ws, I?)`: home's words, Introduce them, `introduce`;
/// - `ward_introduction(W, F, Ws, I?)`: home's words, Introduce,
///   `introduce`;
/// - `invitation(F, App, Ws, I?)`: "Invite Bob to Tic-tac-toe", Invite,
///   `invite`;
/// - `from(F, Ws, D?)`: home's words, Accept (`yes`) and Decline (`no`).
///
/// A card answered shows what was done in place of its button.  A browser is
/// marked in the words home writes, so a phone and a browser read alike but
/// for that mark (the browser design, "Screens").
///
/// Since 2026-12-24 (dan/browser-integration).
library;

import 'package:flutter/material.dart';

import 'bridge.dart';
import 'named_widgets.dart' show personName;
import 'term.dart';

const String peopleCardKey = 'people_card/0';

/// The key of the button granting [raw] on construct [id].
ValueKey<String> peopleCardButtonKey(int id, String raw) =>
    ValueKey('$id:people_card:$raw');

String _words(GTerm ws) {
  if (ws is! GList) return '';
  final b = StringBuffer();
  for (final w in ws.items) {
    final (f, xs) = ctorArgs(w);
    if (f == 'text' && xs.length == 1) b.write(displayText(xs[0]));
    if (f == 'person' && xs.length == 1) b.write(personName(xs[0]));
  }
  return b.toString();
}

String _appTitle(GTerm app) => switch (ctorArgs(app).$1) {
      'ttt' => 'Tic-tac-toe',
      'ping' => 'Ping',
      final a => a,
    };

Widget peopleCard(
    BuildContext context,
    OpenConstruct construct,
    GTerm dflt,
    GTerm view,
    List<int> at,
    void Function(GTerm path, GTerm raw) grant,
    GTerm? output) {
  final (f, xs) = ctorArgs(view);
  final theme = Theme.of(context);
  // (icon, sentence, the question's term, buttons: (raw, label, done))
  final (IconData, String, GTerm, List<(String, String, String)>)? card = switch (f) {
    'nearby' when xs.length == 2 => (
        Icons.near_me,
        '${personName(xs[0])} is nearby',
        xs[1],
        [('befriend', 'Befriend', 'Asked to befriend')]
      ),
    'introduction' when xs.length == 4 => (
        Icons.people_alt_outlined,
        _words(xs[2]),
        xs[3],
        [('introduce', 'Introduce them', 'Introduced')]
      ),
    'ward_introduction' when xs.length == 4 => (
        Icons.laptop,
        _words(xs[2]),
        xs[3],
        [('introduce', 'Introduce', 'Introduced')]
      ),
    'invitation' when xs.length == 4 => (
        Icons.sports_esports_outlined,
        'Invite ${_words(xs[2])} to ${_appTitle(xs[1])}',
        xs[3],
        [('invite', 'Invite', 'Invitation sent')]
      ),
    'from' when xs.length == 3 => (
        Icons.person_add_alt,
        _words(xs[1]),
        xs[2],
        [('yes', 'Accept', 'Accepted'), ('no', 'Decline', 'Declined')]
      ),
    _ => null,
  };
  if (card == null) {
    return Text('people_card cannot draw ${formatTerm(view)}',
        style: TextStyle(color: Colors.red.shade700));
  }
  final (icon, sentence, q, buttons) = card;
  final p = questionAt(q);
  final answered = ctorArgs(q).$1;
  return Row(
    crossAxisAlignment: CrossAxisAlignment.center,
    children: [
      Icon(icon, color: theme.colorScheme.primary),
      const SizedBox(width: 10),
      Expanded(child: Text(sentence, style: theme.textTheme.bodyLarge)),
      const SizedBox(width: 8),
      if (p == null)
        Text(
            [for (final (raw, _, done) in buttons) if (raw == answered) done]
                    .firstOrNull ??
                '',
            style: theme.textTheme.bodySmall
                ?.copyWith(fontStyle: FontStyle.italic))
      else
        Wrap(spacing: 6, children: [
          for (final (i, (raw, label, _)) in buttons.indexed)
            i == 0
                ? FilledButton(
                    key: peopleCardButtonKey(construct.id, raw),
                    onPressed: () => grant(p, GAtom(raw)),
                    child: Text(label))
                : OutlinedButton(
                    key: peopleCardButtonKey(construct.id, raw),
                    onPressed: () => grant(p, GAtom(raw)),
                    child: Text(label)),
        ]),
    ],
  );
}
