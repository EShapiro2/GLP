/// A bot person on the Grassroots App with home as App (app_home.dart): a person like any other to
/// everyone else, by its key, whose answers are scripted.  It sets up its identity and opens its place
/// in App, says yes to whoever befriends it and to every question any of its apps asks, publishes the
/// mini-apps the phone carries as a developer and offers them to each friend it has in App, and sets up
/// its identity in each mini-app it installs.  For trying a phone alone (fork prototype, #189).
library;

import 'dart:async';
import 'dart:io';

import 'app_home.dart';
import 'apps/bot_skills.dart';
import 'apps/mini_app.dart';
import 'ui_runtime/described_names.dart';
import 'superapp_host.dart';
import 'ui_runtime/bridge.dart';
import 'ui_runtime/runtime.dart';
import 'ui_runtime/term.dart';

class AppBot {
  final SuperAppHost host;
  final AppHome home;
  Timer? _timer;
  final Map<String, DateTime> _done = {};
  final Set<String> _activated = {};
  final Map<String, int> _tries = {};
  final Map<String, DateTime> _friendSince = {};
  final Set<String> _answered = {};
  DateTime _lastOffer = DateTime(2000);

  /// The mini-apps it publishes, by the title App's program has.
  final List<String> publishes;

  void Function(String what)? onAct;

  /// What it does, says and plays (programs/gce/bot/bot.glp), loaded from the host's programs unless given.
  late final BotMind? mind = _mind ?? BotMind.load(File(host.rootSelfGlpPath).parent.path);
  final BotMind? _mind;

  /// Messages it answered, kept across its restarts by whoever runs it.
  final Set<String> answered;

  late final ChatReplier? chat =
      mind == null ? null : (ChatReplier(MiniApp(host, 'chat'), mind!, personName, answered)..onAct = ((w) => onAct?.call(w)));
  late final ChessPlayer? chessPlayer = mind == null ? null : (ChessPlayer(MiniApp(host, 'chess'), mind!)..onAct = ((w) => onAct?.call(w)));

  /// Whether a person is here now (heard lately); offers and standing proposals go only to one who is.  Null:
  /// everyone is.
  bool Function(String key)? present;

  AppBot(this.host, {this.publishes = const ['Chat', 'Chess', 'Friendship'], BotMind? mind, Set<String>? answered})
      : _mind = mind,
        home = AppHome(host),
        answered = answered ?? {};

  void start() {
    home.onAct = (w) => onAct?.call(w);
    home.start();
    _timer ??= Timer.periodic(const Duration(milliseconds: 400), (_) {
      try {
        tick();
      } catch (e, st) {
        onAct?.call('ERROR $e ${st.toString().split('\n').take(3).join(' | ')}');
      }
    });
  }

  void dispose() {
    _timer?.cancel();
    home.dispose();
  }

  String get me => host.key;

  List<GTerm> get _atoms => AppHomeAtoms.of(host);

  bool _has(String f, [String? arg]) => _atoms.any((a) =>
      (a is GAtom && a.name == f && arg == null) || (a is GStruct && a.functor == f && (arg == null || formatTerm(a).contains(arg))));

  OpenConstruct? _menu(UiRuntime r) {
    for (final c in r.bridge.constructs) {
      if (c.id != 0 && formatTerm(c.widget).contains('social_menu')) return c;
    }
    return null;
  }

  bool _propose(String app, GTerm act, String once) {
    // An act whose effect has not come is proposed again after a while; offers and trusts once.
    // Offers and trusts, whose effect is the friend's or not seen here, are proposed again a few times.
    final at = _done[once];
    final limited = once.startsWith('offer') || once.startsWith('trust') || once.startsWith('invite');
    final wait = limited ? const Duration(seconds: 40) : const Duration(seconds: 6);
    if (at != null && DateTime.now().difference(at) < wait) return false;
    // An invitation is refused till the friend trusts it as a developer: tried longer.
    if (limited && (_tries[once] ?? 0) >= (once.startsWith('offer') ? 3 : once.startsWith('invite') ? 10 : 4)) return false;
    // Offers and invitations one at a time, ten seconds apart: the machine takes one act at a time and refuses the next.
    final paced = once.startsWith('offer') || once.startsWith('invite');
    if (paced && DateTime.now().difference(_lastOffer) < const Duration(seconds: 10)) return false;
    if (paced) _lastOffer = DateTime.now();
    _tries[once] = (_tries[once] ?? 0) + 1;
    final r = host.apps[app];
    final m = r == null ? null : _menu(r);
    if (m == null) return false;
    _done[once] = DateTime.now();
    r!.bridge.grant(m.id, questionAt(m.view) ?? const GList([]), GStruct('propose', [act]));
    onAct?.call('proposed in $app ${formatTerm(act)}');
    return true;
  }

  GTerm _speech(String title) => GStruct('speech', [GStruct('utterance', [GString(title)]), GAtom(me)]);

  /// The program titles of App's facts of [f] that name one (program, installed), and the keys of those that
  /// name a person (friend, knows, trusts_developer).
  List<String> _titles(String f) => [
        for (final a in _atoms)
          if (a is GStruct && a.functor == f && a.args.isNotEmpty)
            if (RegExp(r"utterance\('([^']*)'\)").firstMatch(formatTerm(a.args.first)) case final m?) m[1]!
      ];
  List<String> _persons(String f) => [
        for (final a in _atoms)
          if (a is GStruct && a.functor == f && a.args.length == 1) formatTerm(a.args.single).replaceAll("'", '')
      ];

  List<GTerm> _policy = const [];
  String _lastPolicy = '';

  void tick() {
    // Each mini-app it has, App among them: opened once (a phone's screen opens it; the bot has none).
    for (final app in host.apps.keys.toList()) {
      if (host.apps[app]!.bridge.constructs.isEmpty && _activated.add(app)) {
        host.activate(app);
        onAct?.call('opened $app');
      }
    }
    // Its own standing acts, as a scripted person's: its identity in App and in each app it has, and its place
    // open in App (a person's phone takes none of these for her unless she chose it: ui_runtime/routing.dart).
    for (final e in host.apps.entries) {
      final st = AppHome.atomsOfView(e.value.bridge.construct(0)?.view);
      if (st != null && !AppHome.holds(st, 'identity')) _propose(e.key, GStruct('establish', [GAtom(me)]), 'establish ${e.key}');
    }
    if (_has('identity') && !_has('open_place')) _propose('app', GStruct('open_place', [GAtom(me)]), 'open_place');
    final m = mind;
    if (m == null || !host.apps.containsKey('app') || _menu(host.apps['app']!) == null || !_has('identity')) return;
    // What it does, its program's (bot.glp, policy/8).
    final key = [publishes, _titles('program'), _titles('installed'), _persons('friend'), _persons('knows'), _persons('trusts_developer')]
        .map((x) => x.join(','))
        .join('|');
    if (key != _lastPolicy) {
      _lastPolicy = key;
      _policy = m.policy(me, publishes, _titles('program'), _titles('installed'), _persons('friend'), _persons('knows'),
          _persons('trusts_developer'));
    }
    final pending = AppHome.pendingOfView(host.apps['app']!.bridge.construct(0)?.view);
    final now = DateTime.now();
    var offered = false;
    for (final a in _policy) {
      if (a is GAtom && a.name == 'yes_all') {
        _yesAll();
        continue;
      }
      if (a is! GStruct || a.args.isEmpty) continue;
      String arg(int i) => a.args[i] is GString ? (a.args[i] as GString).value : (a.args[i] as GAtom).name;
      switch (a.functor) {
        case 'publish':
          _propose('app', GStruct('publish', [GAtom(me), _speech(arg(0))]), 'publish ${arg(0)}');
        case 'install_own':
          _propose('app', GStruct('install_own', [GAtom(me), _speech(arg(0))]), 'install_own ${arg(0)}');
        case 'trust':
          _propose('app', GStruct('trust', [GAtom(me), GAtom(arg(0))]), 'trust ${arg(0)}');
        case 'offer':
          // One offer at a time, a few seconds after the friendship, to a friend here now (present), none while an
          // act of its with that friend waits: an act waits for every party, and one offered to a friend who left
          // waits till the friend is back.
          final f = arg(0), since = _friendSince.putIfAbsent(f, () => now);
          if (offered || now.difference(since) < const Duration(seconds: 3)) continue;
          if (present != null && !present!(f)) continue;
          if (pending.any((p) => formatTerm(p).contains(f))) continue;
          offered = _propose('app', GStruct('offer', [GAtom(f), GAtom(me), _speech(arg(1)), GAtom(me)]), 'offer ${arg(1)} $f');
      }
    }
    // Each friend invited to each app it installed, a few times, one at a time (App: Invite); the friend says yes
    // or no on her phone.
    // Each friend not yet in the app with it (App's participant(Prog, Developer, Friend)).
    bool together(String t, String f) => _atoms.any((a) =>
        a is GStruct && a.functor == 'participant' && a.args.length == 3 && formatTerm(a.args[0]).contains("'$t'") &&
        formatTerm(a.args[2]).replaceAll("'", '') == f);
    for (final f in _persons('friend')) {
      for (final t in _titles('installed')) {
        // Only to a friend here now (present): an invitation waits for her answer, and the bot's next act for it.
        if (offered || together(t, f) || (present != null && !present!(f)) || pending.any((p) => formatTerm(p).contains(f))) continue;
        offered = _propose('app', GStruct('invite', [GAtom(f), GAtom(me), _speech(t), GAtom(me)]), 'invite $t $f');
      }
    }
    // Its chats answered, its games played.
    if (host.apps.containsKey('chat')) chat?.tick();
    if (host.apps.containsKey('chess')) chessPlayer?.tick();
  }

  /// Yes to whoever asks to connect, to every invitation and to every question of every app, each once.
  void _yesAll() {
    for (final c in host.ui.bridge.constructs) {
      final w = formatTerm(c.widget), q = c.id == 0 ? null : AppHome.questionIn(c.view);
      if (q == null || !(w.startsWith('form(from,') || w.startsWith('form(invited,'))) continue;
      if (_answered.add('home ${c.id} ${formatTerm(q)}')) {
        host.ui.bridge.grant(c.id, q, const GAtom('yes'));
        onAct?.call('yes on home');
      }
    }
    for (final e in host.apps.entries) {
      for (final c in e.value.bridge.constructs) {
        if (c.id == 0 || formatTerm(c.widget).contains('social_menu')) continue;
        final q = AppHome.questionIn(c.view);
        // Each question once: a yes waits for the act's commit, and the question may show till then.
        if (q != null && _answered.add('${e.key} ${c.id} ${formatTerm(q)}')) {
          e.value.bridge.grant(c.id, q, const GAtom('yes'));
          onAct?.call('yes in ${e.key}');
        }
      }
    }
  }
}
