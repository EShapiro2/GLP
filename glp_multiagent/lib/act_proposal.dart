/// A proposal of an act another app hands Grassapp through the phone's
/// operating system: the companion browser of
/// udi-shapiro/Grassroots-Audit#271, a test prototype and not a feature
/// (docs/superpowers/specs/2026-12-11-companion-prototype-design.md, "The
/// proposal" and "Grassapp side").
///
/// The proposal is the address
///
///     grassroots-propose://act?app=coins&act=pay&friend=<key, hex>&amount=<n>
///
/// registered by an intent filter on the main activity on Android
/// (android/app/src/main/AndroidManifest.xml) and by `CFBundleURLTypes` on
/// iOS (ios/Runner/Info.plist).  The phone hands it to Flutter's deep
/// linking, as it hands an invitation link (invitation_link.dart): on
/// Android the address that starts the app is the platform's initial route
/// and every later one is pushed as route information, the whole address,
/// whatever its scheme; on iOS every one is pushed, the whole address.
/// [ActProposals.listen] reads both, and takes a pushed route only where it
/// is of this scheme, leaving every other to the invitation links.
///
/// The one difference from an invitation link is the point of the test: an
/// invitation link is granted at once as the person's act; a proposal is
/// never granted.  It only fills the editor of Coins' open pay form, `form(pay,
/// [field('Friend', peer), field('Amount', number)])` in Coins' request form
/// (programs/currencies/coins/currency/coins_agent.glp:187), and the form's
/// own submit button, the person's tap, is the one path to the act; what is
/// granted is what the form shows ([EditorFill]).  Nothing in a proposal can
/// submit, approve or confirm: any parameter other than the four is ignored.
///
/// A proposal is refused --- nothing filled, and one notice shown --- where
/// its host, app or act differ; where `friend` is not the key of a friend
/// Coins offers to pay, one it has a conversation with, shown on its output
/// as `opened(Q)` (coins_agent.vglp, the conversation clause of serve: a pay
/// to any other is not sent); where `amount` is not a positive integer in
/// decimal digits that an `Integer` holds; or where a parameter repeats.  An
/// address of another scheme is no proposal and is not this file's.  A
/// proposal is held until Coins' request form is on the screen, and a
/// proposal arriving while one is shown replaces it, so the form shows the
/// last proposal only; a refused one empties the form of the earlier one.
library;

import 'package:flutter/material.dart';

import 'ui_runtime/bridge.dart';
import 'ui_runtime/construct_family.dart';
import 'ui_runtime/term.dart';

/// The scheme, the host and the parameters of a proposal.
const String proposalScheme = 'grassroots-propose';
const String proposalHost = 'act';
const String coinsApp = 'coins';
const String payAct = 'pay';

/// A proposal read: pay [amount] to the friend whose key is [friend].
class ActProposal {
  final String friend;
  final int amount;
  const ActProposal(this.friend, this.amount);
}

/// What an address of a proposal's scheme reads as: a proposal, or a refusal
/// with its reason.
sealed class ProposalRead {
  const ProposalRead();
}

class Proposed extends ProposalRead {
  final ActProposal proposal;
  const Proposed(this.proposal);
}

class Refused extends ProposalRead {
  final String reason;
  const Refused(this.reason);
}

/// An amount: decimal digits, the first not 0.
final RegExp _amount = RegExp(r'^[1-9][0-9]*$');

/// [address] read as a proposal; null where its scheme is not a proposal's,
/// the address being no proposal at all.
ProposalRead? readProposal(Uri address) {
  if (address.scheme != proposalScheme) return null;
  if (address.host != proposalHost ||
      address.hasPort ||
      address.userInfo.isNotEmpty ||
      address.path.isNotEmpty ||
      address.hasFragment) {
    return const Refused('it is not of the form grassroots-propose://act?...');
  }
  final Map<String, List<String>> ps;
  try {
    ps = address.queryParametersAll;
  } on ArgumentError {
    return const Refused('its parameters do not decode');
  } on FormatException {
    return const Refused('its parameters do not decode');
  }
  for (final MapEntry(:key, :value) in ps.entries) {
    if (value.length != 1) return Refused('the parameter $key repeats');
  }
  String? one(String k) => ps[k]?.single;
  if (one('app') != coinsApp) return const Refused('its app is not coins');
  if (one('act') != payAct) return const Refused('its act is not pay');
  final friend = one('friend');
  if (friend == null || friend.isEmpty) {
    return const Refused('it names no friend');
  }
  final a = one('amount');
  final amount = a != null && _amount.hasMatch(a) ? int.tryParse(a) : null;
  if (amount == null || amount < 1) {
    return const Refused('its amount is not a positive integer');
  }
  return Proposed(ActProposal(friend, amount));
}

/// Coins' pay form open on [bridge]: the construct of the request stream, the
/// position of its question, the index of the pay form among the menu's
/// alternatives (null where the stream's element is the form itself), and
/// the indices of its Friend and Amount fields.
typedef PayForm = ({
  OpenConstruct construct,
  List<int> at,
  int? alternative,
  int friend,
  int amount,
});

/// Coins' pay form where [bridge] has it open at a question: a stream the
/// person writes, `input_box(E)`, `E` the form `form(pay, [field(L1, peer),
/// field(L2, number)])` or a menu with it among its alternatives; null
/// otherwise.
PayForm? payFormOf(Bridge bridge) {
  for (final c in bridge.constructs) {
    final path = _questionOf(c.view);
    if (path == null) continue;
    final box = _plain(c.widget);
    if (box == null) continue;
    final (k, ws) = ctorArgs(box);
    if (k != 'input_box' || ws.length != 1) continue;
    final element = _plain(ws[0]);
    if (element == null) continue;
    final (ek, es) = ctorArgs(element);
    final menu = ek == 'menu' && es.length == 1 && es[0] is GList;
    final alternatives = menu ? (es[0] as GList).items : [element];
    for (var i = 0; i < alternatives.length; i++) {
      if (!_isPay(alternatives[i])) continue;
      return (
        construct: c,
        at: [for (final p in path.items) (p as GInt).value],
        alternative: menu ? i : null,
        friend: 0,
        amount: 1,
      );
    }
  }
  return null;
}

/// Whether [w] is the pay form, `form(pay, [field(L1, peer), field(L2,
/// number)])`, its Friend a peer field and its Amount a number field.
bool _isPay(GTerm w) {
  final form = _plain(w);
  if (form == null) return false;
  final (fk, fs) = ctorArgs(form);
  if (fk != 'form' || fs.length != 2 || fs[1] is! GList) return false;
  if (ctorArgs(fs[0]).$1 != payAct) return false;
  final fields = (fs[1] as GList).items;
  if (fields.length != 2) return false;
  String? kind(GTerm f) {
    final (dk, ds) = ctorArgs(f);
    if (dk != 'field' || ds.length != 2) return null;
    final w = _plain(ds[1]);
    return w == null ? null : formatTerm(w);
  }

  return kind(fields[0]) == 'peer' && kind(fields[1]) == 'number';
}

/// The keys of the friends Coins offers to pay on [bridge]: those it has a
/// conversation with, each shown on its output, construct 0, as `opened(Q)`.
Set<String> offeredFriends(Bridge bridge) {
  final out = bridge.construct(0)?.view;
  final friends = <String>{};
  void entry(GTerm e) {
    final (f, args) = ctorArgs(e);
    if (f != 'opened' || args.length != 1) return;
    switch (args.single) {
      case GAtom(:final name):
        friends.add(name);
      case GString(:final value):
        friends.add(value);
      default:
    }
  }

  var v = out;
  while (v is GStruct && v.functor == '.' && v.args.length == 2) {
    entry(v.args[0]);
    v = v.args[1];
  }
  if (v is GList) v.items.forEach(entry);
  return friends;
}

/// The position of the question of a stream the person writes, in its view
/// (invitation_link.dart, `_questionOf`).
GList? _questionOf(GTerm view) {
  var v = view;
  while (v is GStruct && v.functor == '.' && v.args.length == 2) {
    v = v.args[1];
  }
  return questionAt(v);
}

/// [w] with its label, its declared widget's name and the binding of a
/// recursive type taken off its top, as the construct family draws it
/// (invitation_link.dart, `_plain`).
GTerm? _plain(GTerm w) {
  var cur = w;
  for (var step = 0; step < 16; step++) {
    final u = unfoldWidget(cur, const {});
    if (u == null) return null;
    cur = unlabelled(u.$1);
    final named = namedWidget(cur);
    if (named == null) return cur;
    cur = named.$2;
  }
  return null;
}

/// A notice that a proposal was refused, shown once.
class ProposalNotice {
  final String text;
  bool shown = false;
  ProposalNotice(this.text);
}

/// The key of the notice on the screen.
const ValueKey<String> proposalNoticeKey = ValueKey('act_proposal:notice');

/// The proposals the phone hands the app: the last one not yet shown, held
/// until Coins' request form is on the screen; the fill of the form's editor
/// that shows the last one ([fill]); and the notice of the last refusal
/// ([notice]).  Nothing here grants: the app has no bridge to grant on but
/// the one it reads the form from, and grants nothing on it.
class ActProposals with WidgetsBindingObserver {
  /// The fill of Coins' pay form showing the last proposal; null where none
  /// is shown.
  final ValueNotifier<EditorFill?> fill = ValueNotifier(null);

  /// The last refusal's notice; null before any.
  final ValueNotifier<ProposalNotice?> notice = ValueNotifier(null);

  ActProposal? _held;
  Bridge? _bridge;

  /// The proposal waiting for Coins' request form; null where none waits.
  ActProposal? get held => _held;

  /// The proposal of the address that started the app, where it is one, and
  /// of every address the phone hands the app from now on.  Called before
  /// runApp and before `InvitationLinks.listen` (invitation_link.dart), so that it reads a pushed
  /// proposal before the invitation links, which take every pushed route.
  static ActProposals listen() {
    final binding = WidgetsFlutterBinding.ensureInitialized();
    final proposals = ActProposals();
    final initial = Uri.tryParse(binding.platformDispatcher.defaultRouteName);
    if (initial != null) proposals.handOver(initial);
    binding.addObserver(proposals);
    return proposals;
  }

  /// The address the phone handed the app: a proposal waits for Coins'
  /// request form, and fills it at once where it is on the screen; a refused
  /// one is noticed.  Returns whether the address is of a proposal's scheme;
  /// any other is not this file's.
  bool handOver(Uri address) {
    final read = readProposal(address);
    switch (read) {
      case null:
        return false;
      case Refused(:final reason):
        _refuse(reason);
      case Proposed(:final proposal):
        _held = proposal;
        deliver(_bridge);
    }
    return true;
  }

  /// Fill Coins' pay form on [bridge] with the held proposal, where the form
  /// is open at a question, refusing it where its friend is none the form
  /// offers; the proposal waits otherwise.  A fill shown at a question no
  /// longer open is withdrawn.  The app calls it whenever Coins' screen
  /// changes, with Coins' bridge, null where Coins has drawn nothing.
  void deliver(Bridge? bridge) {
    _bridge = bridge;
    final form = bridge == null ? null : payFormOf(bridge);
    final shown = fill.value;
    if (shown != null &&
        (form == null ||
            !identical(form.construct, shown.construct) ||
            pathText(form.at) != pathText(shown.at))) {
      fill.value = null;
    }
    final p = _held;
    if (p == null || form == null) return;
    _held = null;
    if (!offeredFriends(bridge!).contains(p.friend)) {
      _refuse('its friend is not one Coins offers to pay');
      return;
    }
    final at = form.at;
    final alternative = form.alternative;
    fill.value = EditorFill(
      construct: form.construct,
      at: at,
      alternatives: {if (alternative != null) pathText(at): alternative},
      texts: {
        pathText([...at, form.friend + 1]): p.friend,
        pathText([...at, form.amount + 1]): '${p.amount}',
      },
    );
  }

  /// Refuse a proposal: nothing filled, the form emptied of an earlier
  /// proposal it shows, and one notice.
  void _refuse(String reason) {
    _held = null;
    final shown = fill.value;
    if (shown != null) {
      fill.value = EditorFill(construct: shown.construct, at: shown.at);
    }
    notice.value = ProposalNotice(
        'A proposal from another app was refused: $reason.  Nothing was filled in.');
  }

  @override
  Future<bool> didPushRouteInformation(RouteInformation routeInformation) =>
      Future.value(handOver(routeInformation.uri));
}

/// The scope of the proposals on the screen: the construct views under it
/// fill their editors with [ActProposals.fill], and each refusal is shown
/// once, as a snack bar.
class ActProposalScope extends StatefulWidget {
  final ActProposals proposals;
  final Widget child;
  const ActProposalScope(
      {super.key, required this.proposals, required this.child});

  @override
  State<ActProposalScope> createState() => _ActProposalScopeState();
}

class _ActProposalScopeState extends State<ActProposalScope> {
  @override
  void initState() {
    super.initState();
    widget.proposals.notice.addListener(_show);
    // A refusal before the screen was drawn, as of the address that started
    // the app, is shown once it is.
    WidgetsBinding.instance.addPostFrameCallback((_) => _show());
  }

  @override
  void didUpdateWidget(ActProposalScope old) {
    super.didUpdateWidget(old);
    if (!identical(old.proposals, widget.proposals)) {
      old.proposals.notice.removeListener(_show);
      widget.proposals.notice.addListener(_show);
    }
  }

  @override
  void dispose() {
    widget.proposals.notice.removeListener(_show);
    super.dispose();
  }

  void _show() {
    final n = widget.proposals.notice.value;
    if (n == null || n.shown || !mounted) return;
    final messenger = ScaffoldMessenger.maybeOf(context);
    if (messenger == null) return;
    n.shown = true;
    messenger
      ..hideCurrentSnackBar()
      ..showSnackBar(
          SnackBar(key: proposalNoticeKey, content: Text(n.text)));
  }

  @override
  Widget build(BuildContext context) =>
      EditorFills(fill: widget.proposals.fill, child: widget.child);
}
