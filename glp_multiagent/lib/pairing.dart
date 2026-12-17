/// The pairing of a browser and its guardian's phone, in the apps.  The browser design,
/// docs/superpowers/specs/2026-12-11-vouched-browser-design.md, "Pairing (Enter)", verbatim:
///
///   1. The browser shows its key as a QR code and as text.
///   2. Alice's phone scans it and shows her own code, which the browser scans.  This is the same exchange
///      as GNA's demo.
///   3. Alice confirms "make this browser my ward".
///   4. GnW Enter commits: Alice's agent writes `ward(W)` and `known(W)`.
///   5. The browser stores Alice as its guardian, in local storage.
///   6. The channel is made by the smaller key, as for any person known.
///
/// Here: 1 is [BrowserCode]; 2 is [PhoneCode], the phone's own code and its scanning of the browser's with
/// the app's scanner for a value given face to face, and the browser's scanning or pasting of the phone's
/// code in [BrowserCode]; 3 is the confirmation in [PhoneCode], whose yes grants home's request
/// make_this_browser_my_ward(W) ([wardGrant]; programs/social/graph/core/home.vglp), the person's act
/// ward(W, 3600000), which the agent commits (4); 5 is [GuardianKeeper] and [BrowserSide.pair].
///
/// My reading, not the spec's text: for 6, the browser's agent, told `guardian(G)` ([BrowserSide]), writes
/// `guardian(G)` and then `known(G)` to its operating system (programs/social/graph/core/agent.glp), so that
/// the channel to the guardian is made as for any person known; the operating system's guardian clause adds
/// nothing to the set of persons known (core/channels.glp).  The spec does not say who writes `known(G)` on
/// the browser's side.
///
/// At each start the browser tells its agent its side, `browser`, and the guardian it keeps, `guardian(G)`,
/// each the person's act, which the agent forwards to the operating system (programs/social/graph/self.glp,
/// UserContent; core/self.glp, split_grants/4 and app_acts/3).  A phone tells neither.
///
/// The QR code and the browser's scanning and pasting are GNA's demo's (networking/lib/connect_codes.dart,
/// as networking/lib/main_web.dart shows a code and takes the phone's); a code here is a key alone, 64
/// lowercase hex digits.
library;

import 'package:flutter/material.dart';
import 'package:flutter/services.dart';
import 'package:grassroots_networking/connect_codes.dart' as gna;

import 'ui_runtime/bridge.dart';
import 'ui_runtime/qr_code.dart' as face_to_face;
import 'ui_runtime/term.dart';

/// The request of home that makes a browser the person's ward, `make_this_browser_my_ward(Browser)`
/// (programs/social/graph/core/home.vglp).
const String wardCtor = 'make_this_browser_my_ward';

/// The key of the code's text; of the guardian's line; of the browser's buttons, Scan and Paste the
/// phone's code; of the phone's button, Scan a browser's code; and of Yes in its confirmation.
const ValueKey<String> pairingCodeKey = ValueKey('pairing:code');
const ValueKey<String> pairingGuardianKey = ValueKey('pairing:guardian');
const ValueKey<String> pairingScanKey = ValueKey('pairing:scan');
const ValueKey<String> pairingPasteKey = ValueKey('pairing:paste');
const ValueKey<String> pairingWardYesKey = ValueKey('pairing:ward-yes');

/// A person's key, 64 lowercase hex digits (GNA's keys, as `ConnectCode` reads them).
final RegExp _personKey = RegExp(r'^[0-9a-f]{64}$');

/// The key a code's text carries, surrounding white space ignored, or null where it carries none.
String? keyOfCode(String text) {
  final t = text.trim();
  return _personKey.hasMatch(t) ? t : null;
}

/// Where the browser keeps its guardian's key across reloads.
abstract class GuardianKeeper {
  /// The guardian's key kept, or null where none is.
  String? read();

  /// Keep [key]; whether it was kept.
  bool write(String key);
}

/// A [GuardianKeeper] in memory, which a test reloads by making a new [BrowserSide] over it.
class MemoryGuardianKeeper implements GuardianKeeper {
  String? _key;

  @override
  String? read() => _key;

  @override
  bool write(String key) {
    _key = key;
    return true;
  }
}

/// The browser's side, as its app tells its agent: `browser` at each start, and `guardian(G)` for the
/// guardian it keeps, at each start and when the phone's code gives one.  [act] hands a person's act to
/// the agent ([SuperAppHost.act]).
class BrowserSide extends ChangeNotifier {
  final GuardianKeeper kept;
  final Future<void> Function(GTerm act) act;

  /// The guardian's key, or null where the browser has none yet.
  String? guardian;

  BrowserSide(this.kept, this.act) : guardian = kept.read();

  static GTerm _guardian(String g) => GStruct('guardian', [GAtom(g)]);

  /// Tell the agent this side, then the guardian kept, where there is one.
  Future<void> start() async {
    await act(const GAtom('browser'));
    final g = guardian;
    if (g != null) await act(_guardian(g));
  }

  /// The phone's code [text]: its key the guardian, kept and told the agent.  False where the text
  /// carries no key, and nothing is kept or told.
  Future<bool> pair(String text) async {
    final g = keyOfCode(text);
    if (g == null) return false;
    kept.write(g);
    guardian = g;
    notifyListeners();
    await act(_guardian(g));
    return true;
  }
}

/// A key shown as a QR code and as text, with a button that copies it.
class _Code extends StatelessWidget {
  final String me;
  const _Code(this.me);

  @override
  Widget build(BuildContext context) => Column(children: [
        Center(child: gna.QrView(me, size: 240)),
        const SizedBox(height: 8),
        Row(children: [
          Expanded(
              child: SelectableText(me,
                  key: pairingCodeKey,
                  // The key whole, for a screen reader and for automation.
                  semanticsLabel: me,
                  style: const TextStyle(fontSize: 12, fontFamily: 'monospace'))),
          IconButton(
              tooltip: 'Copy the code',
              icon: const Icon(Icons.copy),
              onPressed: () => Clipboard.setData(ClipboardData(text: me))),
        ]),
      ]);
}

/// The browser's code, [me], for the guardian's phone to scan, and the guardian: none yet, or the key the
/// phone's code gave, which the person scans or pastes here ([BrowserSide.pair]).
class BrowserCode extends StatefulWidget {
  final String me;
  final BrowserSide side;
  const BrowserCode({super.key, required this.me, required this.side});

  @override
  State<BrowserCode> createState() => _BrowserCodeState();
}

class _BrowserCodeState extends State<BrowserCode> {
  String? _said;

  @override
  void initState() {
    super.initState();
    widget.side.addListener(_changed);
  }

  @override
  void dispose() {
    widget.side.removeListener(_changed);
    super.dispose();
  }

  void _changed() {
    if (mounted) setState(() {});
  }

  Future<void> _use(String? text) async {
    if (text == null) return;
    final ok = await widget.side.pair(text);
    if (mounted) setState(() => _said = ok ? null : 'That is not a phone\'s code.');
  }

  @override
  Widget build(BuildContext context) {
    final theme = Theme.of(context);
    final g = widget.side.guardian;
    return Padding(
      padding: const EdgeInsets.all(16),
      child: Column(crossAxisAlignment: CrossAxisAlignment.start, children: [
        Text('This browser\'s code, for your phone to scan', style: theme.textTheme.titleMedium),
        const SizedBox(height: 8),
        _Code(widget.me),
        const Divider(),
        Text(g == null ? 'No guardian yet' : 'Guardian: $g', key: pairingGuardianKey),
        const SizedBox(height: 8),
        Wrap(spacing: 8, runSpacing: 8, children: [
          OutlinedButton(
              key: pairingScanKey,
              onPressed: () async => _use(await gna.scanCode(context)),
              child: const Text('Scan the phone\'s code')),
          OutlinedButton(
              key: pairingPasteKey,
              onPressed: () async => _use(await gna.pasteCode(context)),
              child: const Text('Paste the phone\'s code')),
        ]),
        if (_said != null) Padding(padding: const EdgeInsets.only(top: 8), child: Text(_said!)),
      ]),
    );
  }
}

/// The phone's code, [me], for a browser to scan, and the scanning of a browser's code: once the person
/// confirms "Make this browser my ward", [onWard] with the browser's key.  [scan] is the app's scanner for
/// a value given face to face (ui_runtime/qr_code.dart).
class PhoneCode extends StatelessWidget {
  final String me;
  final Future<void> Function(String browser) onWard;
  final Future<String?> Function(BuildContext context) scan;
  const PhoneCode({super.key, required this.me, required this.onWard, this.scan = face_to_face.scanCode});

  Future<void> _scan(BuildContext context) async {
    final text = await scan(context);
    if (text == null || !context.mounted) return;
    final w = keyOfCode(text);
    if (w == null) {
      ScaffoldMessenger.maybeOf(context)?.showSnackBar(const SnackBar(content: Text('That is not a browser\'s code.')));
      return;
    }
    final yes = await showDialog<bool>(
      context: context,
      builder: (ctx) => AlertDialog(
        title: const Text('Make this browser my ward'),
        content: SelectableText(w),
        actions: [
          TextButton(onPressed: () => Navigator.of(ctx).pop(false), child: const Text('Cancel')),
          TextButton(key: pairingWardYesKey, onPressed: () => Navigator.of(ctx).pop(true), child: const Text('Yes')),
        ],
      ),
    );
    if (yes == true) await onWard(w);
  }

  @override
  Widget build(BuildContext context) {
    final theme = Theme.of(context);
    return Padding(
      padding: const EdgeInsets.all(16),
      child: Column(crossAxisAlignment: CrossAxisAlignment.start, children: [
        Text('My code, for a browser to scan', style: theme.textTheme.titleMedium),
        const SizedBox(height: 8),
        _Code(me),
        const Divider(),
        OutlinedButton(
            key: pairingScanKey, onPressed: () => _scan(context), child: const Text('Scan a browser\'s code')),
      ]),
    );
  }
}

/// The grant that makes [browser] the person's ward on the open construct of [bridge] whose question is
/// the person's stream of requests with the form Make this browser my ward: `(Id, P,
/// make_this_browser_my_ward(W))`, as the form grants it when the person enters the browser's key in its
/// one field, a peer's, and submits it (construct_family.dart, `_value`: a peer field's text an atom).
/// Null where no such construct is open.
(int, GList, GTerm)? wardGrant(Bridge bridge, String browser) {
  for (final c in bridge.constructs) {
    final path = _questionOf(c.view);
    if (path == null) continue;
    if (!_hasWardForm(c.widget)) continue;
    return (c.id, path, GStruct(wardCtor, [GAtom(browser)]));
  }
  return null;
}

/// The position of the question of a stream the person writes, in its view: the tail after the elements
/// drawn (as invitation_link.dart reads it).
GList? _questionOf(GTerm view) {
  var v = view;
  while (v is GStruct && v.functor == '.' && v.args.length == 2) {
    v = v.args[1];
  }
  return questionAt(v);
}

/// Whether [widget] is the widget of a stream the person writes, `input_box(E)`, with E the form Make
/// this browser my ward, `form(make_this_browser_my_ward, [field(B, peer)])`, or a menu with it among
/// its alternatives.
bool _hasWardForm(GTerm widget) {
  final (k, ws) = ctorArgs(widget);
  if (k != 'input_box' || ws.length != 1) return false;
  final (ek, es) = ctorArgs(ws[0]);
  final alternatives = ek == 'menu' && es.length == 1 && es[0] is GList ? (es[0] as GList).items : [ws[0]];
  for (final a in alternatives) {
    final (fk, fs) = ctorArgs(a);
    if (fk != 'form' || fs.length != 2 || fs[1] is! GList) continue;
    if (ctorArgs(fs[0]).$1 != wardCtor) continue;
    final fields = (fs[1] as GList).items;
    if (fields.length != 1) continue;
    final (dk, ds) = ctorArgs(fields.single);
    if (dk == 'field' && ds.length == 2 && formatTerm(ds[1]) == 'peer') return true;
  }
  return false;
}
