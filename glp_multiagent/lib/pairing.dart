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
/// Since Task 10c (2026-12-18; the spec, "Pairing (Enter)", 4 and 6, and "A channel is made once a message has
/// come over the session"), the paragraph above is replaced: the browser's agent, told `guardian(G)`, writes
/// `guardian(G)` and sends G Knowledge:2's request by cold call, which the layer holds until the session the
/// pairing's cards make stands; it writes `known(G)` on G's yes, and G's agent, its person having made this
/// browser her ward, answers yes unasked and writes `known(W)` then (programs/social/graph/core/agent.glp,
/// guardian_step/8 and acquaint_from/5).  So each side makes its end only after a message has come over the
/// session.  This file's code is unchanged by it.
///
/// At each start the browser tells its agent its side, `browser`, and the guardian it keeps, `guardian(G)`,
/// each the person's act, which the agent forwards to the operating system (programs/social/graph/self.glp,
/// UserContent; core/self.glp, split_grants/4 and app_acts/3).  A phone tells neither.
///
/// The QR code and the browser's scanning and pasting are GNA's demo's (networking/lib/connect_codes.dart,
/// as networking/lib/main_web.dart shows a code and takes the phone's).  Was (Task 10): "a code here is a key
/// alone, 64 lowercase hex digits."
///
/// Since Task 10b (the device test, phones/plays/p4-vouched-browser.md, failed at 6: a browser has a session
/// only with a peer whose WebRTC card was swapped, and the codes carried none): the codes are GNA's demo's
/// connection codes, [gna.ConnectCode], `gna1:` and JSON, and carry what its codes carry, the key and the
/// card, read by its own parsing, [gna.ConnectCode.decode].  The exchange is its demo's (connect_codes.dart's
/// header), with no rendezvous server in the browser's first code, the two sides' operating systems each
/// declaring their own (services.json):
///   1. The browser shows its key, [BrowserCode].
///   2. The phone reads it, and once the person confirms the ward, declares the browser a known peer, makes
///      its card toward it, `webRtcCard`, and shows its key and its card, [PhoneCode].
///   3. The browser reads that code: it declares the phone a known peer, makes its own card toward it, punches
///      the phone's card, `punchWebRtc`, and shows its key and its card ([BrowserSide.pair]).
///   4. The phone reads the browser's second code and punches its card.
/// Each side hands its layer the card it read through the runtime's network, [GlpNetwork] (`putKnownPeer`,
/// `webRtcCard`, `punchWebRtc`), the same functions punch_webrtc/3 stands on.  The connection opened, the
/// smaller key starts the session in it (GNA, the WebRTC carrier), and the channel of step 6 finds its path.
/// A bare key typed is still taken as a code that carries the key alone ([codeOf]); it gives no card.
library;

import 'package:flutter/material.dart';
import 'package:flutter/services.dart';
import 'package:glp_runtime/multiagent/glp_network.dart';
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

/// The code [text] carries, surrounding white space ignored: GNA's connection code, or a bare key, taken as a
/// code that carries the key alone; null where it is neither.
gna.ConnectCode? codeOf(String text) {
  final t = text.trim();
  return _personKey.hasMatch(t) ? gna.ConnectCode(key: t) : gna.ConnectCode.decode(t);
}

/// The key a code's text carries, surrounding white space ignored, or null where it carries none.
/// Was (Task 10): a bare key only, `_personKey.hasMatch(t) ? t : null`.
String? keyOfCode(String text) => codeOf(text)?.key;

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
/// the agent ([SuperAppHost.act]).  Since Task 10b, [network], the runtime's network over the browser's
/// layer, takes the card the phone's code carries, and makes this browser's toward the phone.
class BrowserSide extends ChangeNotifier {
  final GuardianKeeper kept;
  final Future<void> Function(GTerm act) act;

  /// The network the cards go to, or null where there is none (the browser's code then never carries one).
  final GlpNetwork? network;

  /// The guardian's key, or null where the browser has none yet.
  String? guardian;

  /// This browser's card toward its guardian, made when the phone's code gave the phone's card, for the
  /// phone to read in the browser's next code; null until then, and after a reload.
  String? card;

  BrowserSide(this.kept, this.act, {this.network}) : guardian = kept.read();

  static GTerm _guardian(String g) => GStruct('guardian', [GAtom(g)]);

  /// Tell the agent this side, then the guardian kept, where there is one.
  Future<void> start() async {
    await act(const GAtom('browser'));
    final g = guardian;
    if (g != null) await act(_guardian(g));
  }

  /// The phone's code [text]: its key the guardian, kept and told the agent; and where it carries the
  /// phone's card, as GNA's demo does (networking/lib/main_web.dart, _usePhoneCode): the phone declared a
  /// known peer, this browser's card toward it made, the phone's punched, and this browser's kept in [card]
  /// to show.  False where the text carries no key, and nothing is kept or told.  A failure of the layer
  /// is thrown, the guardian kept and told already.
  Future<bool> pair(String text) async {
    final code = codeOf(text);
    if (code == null) return false;
    final g = code.key;
    kept.write(g);
    guardian = g;
    card = null;
    notifyListeners();
    await act(_guardian(g));
    final theirs = code.card, net = network;
    if (theirs != null && net != null) {
      final pk = PubKey.fromHex(g);
      net.putKnownPeer(pk);
      final mine = await net.webRtcCard(pk);
      await net.punchWebRtc(pk, theirs);
      card = mine;
      notifyListeners();
    }
    return true;
  }
}

/// A code shown as a QR code and as text, with a button that copies it.  Was (Task 10): "A key shown as a
/// QR code and as text"; since Task 10b it is GNA's connection code, [gna.ConnectCode.encode].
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
    String? said;
    try {
      if (!await widget.side.pair(text)) said = 'That is not a phone\'s code.';
    } catch (e) {
      said = 'Could not connect to the phone: $e';
    }
    if (mounted) setState(() => _said = said);
  }

  @override
  Widget build(BuildContext context) {
    final theme = Theme.of(context);
    final g = widget.side.guardian;
    final card = widget.side.card;
    return Padding(
      padding: const EdgeInsets.all(16),
      child: Column(crossAxisAlignment: CrossAxisAlignment.start, children: [
        Text(card == null ? 'This browser\'s code, for your phone to scan' : 'This browser\'s next code, for your phone to scan, to finish',
            style: theme.textTheme.titleMedium),
        const SizedBox(height: 8),
        _Code(gna.ConnectCode(key: widget.me, card: card).encode()),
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

/// The phone's code, [me], for a browser to scan (since Task 10b's fix round 1, shown only once a browser's
/// code is read and the phone's card made), and the scanning of a browser's code: once the person
/// confirms "Make this browser my ward", [onWard] with the browser's key.  [scan] is the app's scanner for
/// a value given face to face (ui_runtime/qr_code.dart).
///
/// Since Task 10b, as GNA's demo's phone does (networking/lib/connect_browser_screen.dart): a browser's code
/// is scanned or pasted; once the ward is confirmed, where there is a [network], the browser is declared a
/// known peer, the phone's card toward it is made and shown in the phone's code, and the browser's next code,
/// which carries its card, is read the same way and its card punched, with no second confirmation.  The
/// card waits for the browser's for two minutes (GNA's WebRTC carrier, cardLifetime).
class PhoneCode extends StatefulWidget {
  final String me;
  final Future<void> Function(String browser) onWard;
  final Future<String?> Function(BuildContext context) scan;

  /// The network the cards go to and come from, the host's ([SuperAppHost.network]), or null where there
  /// is none: then a browser's code is only the ward act, as before Task 10b.
  final GlpNetwork? network;
  /// Whether the scanner opens as the screen is first shown, the person having asked to scan a browser's code
  /// on home (home_actions.dart, [HomeActionsScope]).  Since 2026-12-24.
  final bool scanAtStart;
  const PhoneCode({super.key, required this.me, required this.onWard, this.scan = face_to_face.scanCode, this.network, this.scanAtStart = false});

  @override
  State<PhoneCode> createState() => _PhoneCodeState();
}

class _PhoneCodeState extends State<PhoneCode> {
  /// The browser whose code was read and confirmed, and this phone's card toward it.
  String? _browser;
  String? _card;

  /// What the screen says of the last step, or null.
  String? _said;

  void _say(String? s) {
    if (mounted) setState(() => _said = s);
  }

  @override
  void initState() {
    super.initState();
    if (widget.scanAtStart) {
      WidgetsBinding.instance.addPostFrameCallback((_) async {
        if (mounted) _use(await widget.scan(context));
      });
    }
  }

  Future<void> _use(String? text) async {
    if (text == null || !mounted) return;
    final code = codeOf(text);
    if (code == null) {
      ScaffoldMessenger.maybeOf(context)?.showSnackBar(const SnackBar(content: Text('That is not a browser\'s code.')));
      return;
    }
    final theirs = code.card;
    if (theirs != null) return _punch(code.key, theirs);
    final w = code.key;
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
    if (yes != true) return;
    await widget.onWard(w);
    final net = widget.network;
    if (net == null) return;
    try {
      final pk = PubKey.fromHex(w);
      net.putKnownPeer(pk);
      final card = await net.webRtcCard(pk);
      if (mounted) {
        setState(() {
          _browser = w;
          _card = card;
          _said = 'Show this code to the browser, then scan or paste its next code.';
        });
      }
    } catch (e) {
      _say('Could not make this phone\'s card: $e');
    }
  }

  /// The browser's next code, its key [b] and its card [theirs]: punched where [b] is the browser this
  /// phone's card was made for.
  Future<void> _punch(String b, String theirs) async {
    final net = widget.network;
    if (net == null || b != _browser) {
      _say('That is not the next code of the browser this phone\'s code is for.');
      return;
    }
    try {
      await net.punchWebRtc(PubKey.fromHex(b), theirs);
      _say('Connecting to the browser.');
    } catch (e) {
      _say('Could not connect to the browser: $e');
    }
  }

  @override
  Widget build(BuildContext context) {
    final theme = Theme.of(context);
    final card = _card;
    return Padding(
      padding: const EdgeInsets.all(16),
      child: Column(crossAxisAlignment: CrossAxisAlignment.start, children: [
        // Since Task 10b's fix round 1 (review I1): no code until the phone has read a browser's and made its
        // card, as spec step 2 orders it ("Alice's phone scans it and shows her own code") and GNA's phone
        // does; a code with the key alone, scanned by the browser, would pair the two with no path.  Was:
        // the title 'My code, for a browser to scan' and `_Code(gna.ConnectCode(key: widget.me, card:
        // card).encode())` shown before any code was read.
        if (card == null)
          Text('Scan or paste the browser\'s code.  This phone then shows its own code, for the browser.',
              style: theme.textTheme.titleMedium)
        else ...[
          Text('My code, for this browser to scan', style: theme.textTheme.titleMedium),
          const SizedBox(height: 8),
          _Code(gna.ConnectCode(key: widget.me, card: card).encode()),
        ],
        const Divider(),
        Wrap(spacing: 8, runSpacing: 8, children: [
          OutlinedButton(
              key: pairingScanKey,
              onPressed: () async => _use(await widget.scan(context)),
              child: const Text('Scan a browser\'s code')),
          OutlinedButton(
              key: pairingPasteKey,
              onPressed: () async => _use(await gna.pasteCode(context)),
              child: const Text('Paste a browser\'s code')),
        ]),
        if (_said != null) Padding(padding: const EdgeInsets.only(top: 8), child: Text(_said!)),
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
  final (k, ws) = ctorArgs(_unnamed(widget));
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
