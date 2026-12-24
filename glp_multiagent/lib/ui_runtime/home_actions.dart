/// `home_actions`, the widget home.vglp declares for its request question,
/// `Stream(Request)? =::= home_actions.` (programs/social/graph/core/home.vglp):
/// the acts a person takes most, each named in words with one tap or one
/// field, and every other act of the request type under More, drawn by the
/// default widget of the type as before.
///
/// Each tile grants one request at the question's position, as the default
/// widget's form would (vGLP, Definition "Widget Declaration, Default
/// Widget": a stream the person writes, one element per submission):
///
/// - Meet people: Invite by link, `invite_link`; Open an invitation,
///   `open_link(Link)`, the link pasted; Be findable nearby and Stop,
///   `open_place` and `close_place` (GPE:1).
/// - Your browser: Scan a browser's code, which opens the pairing of a
///   browser and this phone (pairing.dart, [PhoneCode]) with the camera on,
///   where an app gives [HomeActionsScope.scanBrowser]; its yes grants
///   `make_this_browser_my_ward(W)` (the browser design, "Pairing (Enter)").
///   With no scope, as in a test, the tile opens a field for the browser's
///   key typed.
/// - Games: Add Tic-tac-toe, `add_game(tic_tac_toe)`, which trusts the
///   compiler that certified the game and installs it admitting browsers.
///
/// Since 2026-12-24 (dan/browser-integration).  Until then the request
/// question was drawn by the default widget alone, a menu of the request
/// type's functors (trust, install, install_any, ...).
library;

import 'package:flutter/material.dart';

import 'bridge.dart';
import 'term.dart';

/// The name the widget declaration gives [homeActions].
const String homeActionsName = 'home_actions';

/// The key the construct family finds [homeActions] by.
const String homeActionsKey = '$homeActionsName/0';

/// The key of the tile of [act] in construct [id].
ValueKey<String> homeActionKey(int id, String act) =>
    ValueKey('$id:home_action:$act');

/// What the app around home gives its actions: [scanBrowser] opens the
/// pairing of a browser with its camera on (superapp_apps.dart).  Since
/// 2026-12-24: Dan asked that a browser be introduced by scanning a QR code.
class HomeActionsScope extends InheritedWidget {
  final VoidCallback? scanBrowser;
  const HomeActionsScope({super.key, required this.scanBrowser, required super.child});

  static HomeActionsScope? of(BuildContext context) =>
      context.dependOnInheritedWidgetOfExactType<HomeActionsScope>();

  @override
  bool updateShouldNotify(HomeActionsScope old) => old.scanBrowser != scanBrowser;
}

/// A key: letters, digits and `_` (programs/self.glp, `Key ::= String`).
final RegExp _keyText = RegExp(r'^[A-Za-z0-9_]+$');

/// `home_actions`, drawn with [byDefault], the default widget of the request
/// type, under More.
Widget homeActions(
    BuildContext context,
    OpenConstruct construct,
    GTerm dflt,
    GTerm view,
    List<int> at,
    void Function(GTerm path, GTerm raw) grant,
    GTerm? output,
    Widget byDefault) {
  final p = questionAt(view);
  return _HomeActions(
      id: construct.id,
      grant: p == null ? null : (raw) => grant(p, raw),
      more: byDefault);
}

class _HomeActions extends StatefulWidget {
  final int id;
  final void Function(GTerm raw)? grant;
  final Widget more;
  const _HomeActions({required this.id, required this.grant, required this.more});

  @override
  State<_HomeActions> createState() => _HomeActionsState();
}

class _HomeActionsState extends State<_HomeActions> {
  final _link = TextEditingController();
  final _browser = TextEditingController();
  String? _open; // the tile whose field is open
  bool _more = false;
  String? _sent; // the last act sent, shown once

  @override
  void dispose() {
    _link.dispose();
    _browser.dispose();
    super.dispose();
  }

  void _send(String act, GTerm raw) {
    final g = widget.grant;
    if (g == null) return;
    g(raw);
    setState(() {
      _sent = act;
      _open = null;
      _link.clear();
      _browser.clear();
    });
  }

  /// One act: an icon over a short label, tapped to send it or to open its
  /// field.
  Widget _action(BuildContext context,
      {required String act,
      required IconData icon,
      required String label,
      required VoidCallback onTap}) {
    final theme = Theme.of(context);
    final done = _sent == act;
    final open = _open == act;
    return SizedBox(
      width: 100,
      child: InkWell(
        key: homeActionKey(widget.id, act),
        borderRadius: BorderRadius.circular(12),
        onTap: widget.grant == null ? null : onTap,
        child: Container(
          padding: const EdgeInsets.symmetric(vertical: 10, horizontal: 4),
          decoration: BoxDecoration(
            color: open
                ? theme.colorScheme.primaryContainer.withValues(alpha: 0.5)
                : null,
            border: Border.all(color: Colors.grey.shade300),
            borderRadius: BorderRadius.circular(12),
          ),
          child: Column(children: [
            Icon(done ? Icons.check_circle : icon,
                color: done ? Colors.green.shade600 : theme.colorScheme.primary),
            const SizedBox(height: 4),
            Text(done ? 'Sent' : label,
                textAlign: TextAlign.center,
                style: theme.textTheme.bodySmall),
          ]),
        ),
      ),
    );
  }

  Widget _field(BuildContext context,
      {required String act,
      required TextEditingController c,
      required String hint,
      required String button,
      required GTerm? Function(String) raw}) {
    final v = raw(c.text.trim());
    return Padding(
      padding: const EdgeInsets.fromLTRB(12, 4, 12, 10),
      child: Row(children: [
        Expanded(
          child: TextField(
            key: ValueKey('${widget.id}:home_action:$act:field'),
            controller: c,
            decoration: InputDecoration(hintText: hint, isDense: true),
            onChanged: (_) => setState(() {}),
          ),
        ),
        const SizedBox(width: 8),
        FilledButton(
          key: ValueKey('${widget.id}:home_action:$act:send'),
          onPressed: v == null ? null : () => _send(act, v),
          child: Text(button),
        ),
      ]),
    );
  }

  @override
  Widget build(BuildContext context) {
    void toggle(String act) => setState(() {
          _open = _open == act ? null : act;
          _sent = null;
        });
    final scan = HomeActionsScope.of(context)?.scanBrowser;
    return Column(
      crossAxisAlignment: CrossAxisAlignment.stretch,
      children: [
        Wrap(
          spacing: 8,
          runSpacing: 8,
          alignment: WrapAlignment.center,
          children: [
            _action(context,
                act: 'invite_link',
                icon: Icons.qr_code_2,
                label: 'Invite someone',
                onTap: () => _send('invite_link', const GAtom('invite_link'))),
            _action(context,
                act: 'open_link',
                icon: Icons.link,
                label: 'Open an invitation',
                onTap: () => toggle('open_link')),
            _action(context,
                act: 'open_place',
                icon: Icons.near_me,
                label: 'Be findable nearby',
                onTap: () => _send('open_place', const GAtom('open_place'))),
            _action(context,
                act: 'close_place',
                icon: Icons.near_me_disabled,
                label: 'Stop being findable',
                onTap: () => _send('close_place', const GAtom('close_place'))),
            _action(context,
                act: 'ward',
                icon: scan == null ? Icons.laptop : Icons.qr_code_scanner,
                label: scan == null ? 'Make a browser my ward' : 'Scan a browser\'s code',
                onTap: scan ?? () => toggle('ward')),
            _action(context,
                act: 'add_game',
                icon: Icons.grid_3x3,
                label: 'Add Tic-tac-toe',
                onTap: () => _send('add_game',
                    const GStruct('add_game', [GAtom('tic_tac_toe')]))),
          ],
        ),
        if (_open == 'open_link')
          _field(context,
              act: 'open_link',
              c: _link,
              hint: 'Paste the invitation link',
              button: 'Open',
              raw: (s) =>
                  s.isEmpty ? null : GStruct('open_link', [GString(s)])),
        if (_open == 'ward')
          _field(context,
              act: 'ward',
              c: _browser,
              hint: 'The code your browser shows, or scan it in My code',
              button: 'Make ward',
              raw: (s) => _keyText.hasMatch(s)
                  ? GStruct('make_this_browser_my_ward', [GAtom(s)])
                  : null),
        Align(
          alignment: Alignment.centerRight,
          child: TextButton.icon(
            key: ValueKey('${widget.id}:home_action:more'),
            onPressed: () => setState(() => _more = !_more),
            icon: Icon(_more ? Icons.expand_less : Icons.expand_more),
            label: Text(_more ? 'Fewer actions' : 'More actions'),
          ),
        ),
        if (_more) widget.more,
      ],
    );
  }
}
