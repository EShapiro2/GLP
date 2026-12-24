/// `ward_consent`, the widget home.vglp declares for the guardian's card of
/// consent, `WardRequest =::= ward_consent.`
/// (programs/social/graph/core/home.vglp): a short consent form on the
/// guardian's phone for one act of her ward, a browser, with a friend of
/// hers, its view `approval(Parties, Words, Decision?)`:
///
/// - `ward_befriend(W, B)`: B asks that he and her browser W befriend (GnW's
///   Ward befriend);
/// - `ward_play(W, B, App)`: B asks to play one game of App with W
///   (core/agent.glp, play_gate/11).
///
/// It says what is asked, in the program's words, and what the consent covers
/// and does not, so that she consents to that act alone; her answer, Allow
/// (`yes`) or Don't allow (`no`), is granted at the question's position.
/// Nothing the browser sends is her consent: the card is drawn on her phone
/// from her friend's ask.
///
/// Since 2026-12-24 (dan/browser-integration).  Until then the card was
/// drawn by approval_sentence, its words and Yes and No.
library;

import 'package:flutter/material.dart';

import 'bridge.dart';
import 'named_widgets.dart' show personName;
import 'term.dart';

const String wardConsentKey = 'ward_consent/0';

/// The key of the answer [a], yes or no, of construct [id].
ValueKey<String> wardConsentButtonKey(int id, String a) =>
    ValueKey('$id:ward_consent:$a');

/// The words of a card, `text(S)` and `person(K)`, as one line.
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

/// The name a person reads for the mini-app installed as [app].
String _appTitle(GTerm app) => switch (ctorArgs(app).$1) {
      'ttt' => 'Tic-tac-toe',
      'ping' => 'Ping',
      final a => a,
    };

Widget wardConsent(
    BuildContext context,
    OpenConstruct construct,
    GTerm dflt,
    GTerm view,
    List<int> at,
    void Function(GTerm path, GTerm raw) grant,
    GTerm? output) {
  final (f, xs) = ctorArgs(view);
  if (f != 'approval' || xs.length != 3) {
    return Text('ward_consent cannot draw ${formatTerm(view)}',
        style: TextStyle(color: Colors.red.shade700));
  }
  final (act, ps) = ctorArgs(xs[0]);
  final theme = Theme.of(context);
  final ward = ps.isNotEmpty ? personName(ps[0]) : 'your browser';
  final friend = ps.length > 1 ? personName(ps[1]) : 'a friend';
  final (List<String> covers, String allow) = switch (act) {
    'ward_play' when ps.length == 3 => (
        [
          'One game of ${_appTitle(ps[2])}, with $friend only.',
          'The next game, or any other app, is asked again.',
          '$ward stays marked "browser, unverified" to $friend.',
        ],
        'Allow this game'
      ),
    _ => (
        [
          '$ward and $friend become friends.',
          'Retiring $ward as your ward ends it.',
          '$ward stays marked "browser, unverified" to $friend.',
        ],
        'Allow'
      ),
  };
  final p = questionAt(xs[2]);
  final answered = ctorArgs(xs[2]).$1;
  return Container(
    padding: const EdgeInsets.all(12),
    decoration: BoxDecoration(
      border: Border.all(color: theme.colorScheme.primary.withValues(alpha: 0.4)),
      borderRadius: BorderRadius.circular(12),
    ),
    child: Column(
      crossAxisAlignment: CrossAxisAlignment.start,
      children: [
        Row(children: [
          Icon(Icons.laptop, size: 18, color: theme.colorScheme.primary),
          const SizedBox(width: 6),
          Text('Consent for your browser $ward',
              style: theme.textTheme.labelLarge
                  ?.copyWith(color: theme.colorScheme.primary)),
        ]),
        const SizedBox(height: 8),
        Text('${_words(xs[1])}.', style: theme.textTheme.titleMedium),
        const SizedBox(height: 6),
        for (final c in covers)
          Padding(
            padding: const EdgeInsets.only(top: 2),
            child: Row(crossAxisAlignment: CrossAxisAlignment.start, children: [
              const Text('•  '),
              Expanded(child: Text(c, style: theme.textTheme.bodyMedium)),
            ]),
          ),
        const SizedBox(height: 10),
        if (p == null)
          Text(answered == 'yes' ? 'You allowed it.' : 'You did not allow it.',
              style: theme.textTheme.bodyMedium
                  ?.copyWith(fontStyle: FontStyle.italic))
        else
          Wrap(spacing: 8, children: [
            FilledButton(
                key: wardConsentButtonKey(construct.id, 'yes'),
                onPressed: () => grant(p, const GAtom('yes')),
                child: Text(allow)),
            OutlinedButton(
                key: wardConsentButtonKey(construct.id, 'no'),
                onPressed: () => grant(p, const GAtom('no')),
                child: const Text("Don't allow")),
          ]),
      ],
    ),
  );
}
