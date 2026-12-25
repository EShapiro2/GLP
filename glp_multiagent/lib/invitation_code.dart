/// An invitation link shown as a QR code and as text, and a link scanned or pasted, on a phone and in a
/// browser alike: the way a person befriends a browser, or a browser a person.  The browser design,
/// docs/superpowers/specs/2026-12-11-vouched-browser-design.md, "Meeting and befriending", "Befriending a
/// browser by link or QR code" (Dan, 2026-12-18: "browsers should be befriended thru qr codes or invite
/// links that contain also the webrtc card and whats needed to connect. Build it.").
///
/// The link is GNA's (Section 6, "Invitation links"), made by home's button Invite by link, `invite_link`,
/// and told the person as its web address, https://peoplesweb.org/i# and the link's text
/// (programs/social/graph/core/self.glp, notice/5).  It carries the inviter's key and her rendezvous
/// server's key and address, and no card: the server swaps the two sides' fresh cards when the link is
/// redeemed (core/links.glp, registered/2 and redeemed/5).  A link scanned or pasted is opened as a tapped
/// address is, by home's form Open link (invitation_link.dart, [openLinkGrant]).  The QR code, the scanning
/// and the pasting are the pairing's (pairing.dart), GNA's demo's.
library;

import 'package:flutter/material.dart';
import 'package:flutter/services.dart';
import 'package:grassroots_networking/connect_codes.dart' as gna;

import 'invitation_link.dart';
import 'ui_runtime/bridge.dart';
import 'ui_runtime/term.dart';

/// The request of home that makes a link, its button `button(invite_link)` (home.glp).
const String inviteLinkCtor = 'invite_link';

const invitationMakeKey = ValueKey('invitation:make');
const invitationScanKey = ValueKey('invitation:scan');
const invitationPasteKey = ValueKey('invitation:paste');
const invitationAddressKey = ValueKey('invitation:address');

/// The address prefix the person is told, https://peoplesweb.org/i# (GNA, Section 6).
const String _told = 'https://$invitationHost$invitationPath#';

/// The text of the link the person was last told, off the output thread: the last text of the bridge's
/// views that starts with the address prefix, the rest of it being the link's text, as notice/5 writes it,
/// not percent-encoded.  Null where none was told.
String? toldInvitation(Bridge bridge) {
  String? last;
  void walk(GTerm t) {
    switch (t) {
      case GString(:final value) || GAtom(name: final value):
        if (value.startsWith(_told) && value.length > _told.length) last = value.substring(_told.length);
      case GStruct(:final args):
        for (final a in args) {
          walk(a);
        }
      case GList(:final items):
        for (final i in items) {
          walk(i);
        }
      default:
    }
  }

  for (final c in bridge.constructs) {
    walk(c.view);
  }
  return last;
}

/// The web address of [link], its text percent-encoded, so that a phone that scans it opens the Grassroots
/// App, and [invitationLinkText] reads it back.
String invitationAddress(String link) => '$_told${Uri.encodeComponent(link)}';

/// The link in [text], scanned or pasted: its web address, percent-encoded or as the person was told it,
/// or the link's text itself, a signed term, `signed(...)`.  Null for anything else.
String? linkOfText(String text) {
  final t = text.trim();
  if (t.isEmpty) return null;
  if (t.startsWith(_told)) {
    final encoded = Uri.tryParse(t);
    final read = encoded == null ? null : invitationLinkText(encoded);
    if (read != null) return read;
    final raw = t.substring(_told.length);
    return raw.isEmpty ? null : raw;
  }
  if (t.startsWith('signed(') && t.endsWith(')')) return t;
  return null;
}

/// The grant of home's button Invite by link on the open construct of [bridge] whose question is the
/// person's stream of requests with that button: `(Id, P, invite_link)`, as the button grants it.  Null
/// where no such construct is open.
(int, GList, GTerm)? inviteLinkGrant(Bridge bridge) {
  for (final c in bridge.constructs) {
    final path = _questionOf(c.view);
    if (path == null) continue;
    if (!_hasButton(c.widget, inviteLinkCtor)) continue;
    return (c.id, path, const GAtom(inviteLinkCtor));
  }
  return null;
}

GList? _questionOf(GTerm view) {
  var v = view;
  while (v is GStruct && v.functor == '.' && v.args.length == 2) {
    v = v.args[1];
  }
  return questionAt(v);
}

bool _hasButton(GTerm widget, String c) {
  final (k, ws) = ctorArgs(_unnamed(widget));
  if (k != 'input_box' || ws.length != 1) return false;
  final (ek, es) = ctorArgs(ws[0]);
  final alternatives = ek == 'menu' && es.length == 1 && es[0] is GList ? (es[0] as GList).items : [ws[0]];
  for (final a in alternatives) {
    final (bk, bs) = ctorArgs(a);
    if (bk == 'button' && bs.length == 1 && ctorArgs(bs[0]).$1 == c) return true;
  }
  return false;
}

/// Invite by link: the button that makes a link; the link last told, as a QR code and as its address, with
/// a button that copies it; and the scanning and pasting of a link, which home's form Open link opens.
class InvitationCode extends StatefulWidget {
  final Bridge bridge;

  /// The scanner: the app's for a value given face to face on a phone, GNA's in a browser.
  final Future<String?> Function(BuildContext context) scan;

  /// The pasting of a text.
  final Future<String?> Function(BuildContext context) paste;

  const InvitationCode({super.key, required this.bridge, required this.scan, this.paste = gna.pasteCode});

  @override
  State<InvitationCode> createState() => _InvitationCodeState();
}

class _InvitationCodeState extends State<InvitationCode> {
  String? _said;

  void _make() {
    final g = inviteLinkGrant(widget.bridge);
    if (g == null) {
      setState(() => _said = 'Home is not ready yet.');
      return;
    }
    final (id, path, raw) = g;
    widget.bridge.grant(id, path, raw);
    setState(() => _said = 'Making a link…');
  }

  void _open(String? text) {
    if (text == null) return;
    final link = linkOfText(text);
    if (link == null) {
      setState(() => _said = 'That is not an invitation link.');
      return;
    }
    final g = openLinkGrant(widget.bridge, link);
    if (g == null) {
      setState(() => _said = 'Home is not ready yet.');
      return;
    }
    final (id, path, raw) = g;
    widget.bridge.grant(id, path, raw);
    setState(() => _said = 'Opening the link…');
  }

  @override
  Widget build(BuildContext context) {
    final theme = Theme.of(context);
    final link = toldInvitation(widget.bridge);
    final address = link == null ? null : invitationAddress(link);
    return Padding(
      padding: const EdgeInsets.all(16),
      child: Column(crossAxisAlignment: CrossAxisAlignment.start, children: [
        Text('Invite by link', style: theme.textTheme.titleMedium),
        const SizedBox(height: 8),
        if (address != null) ...[
          Center(child: gna.QrView(address, size: 240)),
          const SizedBox(height: 8),
          Row(children: [
            Expanded(
                child: SelectableText(address,
                    key: invitationAddressKey,
                    semanticsLabel: address,
                    style: const TextStyle(fontSize: 12, fontFamily: 'monospace'))),
            IconButton(
                tooltip: 'Copy the link',
                icon: const Icon(Icons.copy),
                onPressed: () => Clipboard.setData(ClipboardData(text: address))),
          ]),
          const SizedBox(height: 8),
        ],
        Wrap(spacing: 8, runSpacing: 8, children: [
          OutlinedButton(
              key: invitationMakeKey,
              onPressed: _make,
              child: Text(address == null ? 'Make an invitation link' : 'Make a new invitation link')),
          OutlinedButton(
              key: invitationScanKey,
              onPressed: () async => _open(await widget.scan(context)),
              child: const Text('Scan an invitation')),
          OutlinedButton(
              key: invitationPasteKey,
              onPressed: () async => _open(await widget.paste(context)),
              child: const Text('Paste an invitation')),
        ]),
        if (_said != null) Padding(padding: const EdgeInsets.only(top: 8), child: Text(_said!)),
      ]),
    );
  }
}

/// [w] with the names of declared widgets taken off its top: home's request form is drawn as
/// `named(home_actions, input_box(...))` since 2026-12-24 (home.vglp, `Stream(Request)? =::= home_actions.`),
/// and the form looked for is its default widget (bridge.dart, [namedWidget]).
GTerm _unnamed(GTerm w) {
  var cur = w;
  for (var step = 0; step < 8; step++) {
    final n = namedWidget(cur);
    if (n == null) return cur;
    cur = n.$2;
  }
  return cur;
}
