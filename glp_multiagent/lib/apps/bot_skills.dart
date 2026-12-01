/// What the Grassroots Bot does in its apps beyond saying yes (app_bot.dart): it answers each message a friend
/// writes it in Chat, writes first to a new friend there, and plays each game of Chess it is in.  What it says and
/// which move it makes are its program's, programs/gce/bot/bot.glp; here its screens are read and its answers
/// given, as a person's fingers would.  Flutter-free.
library;

import '../ui_runtime/glp_program.dart';
import '../ui_runtime/term.dart';
import 'mini_app.dart';

/// The bot's program, bot.glp, and Chess's functions it uses.
class BotMind {
  final GlpProgram _p;
  BotMind._(this._p);

  static BotMind? load(String programs) {
    final p = GlpProgram.load('$programs/gce/bot/bot.glp', '$programs/self.glp');
    return p == null ? null : BotMind._(p);
  }

  String hello(String name) => GlpProgram.text(_p.run('hello(${GlpProgram.string(name)}, R)', 'R'));
  String reply(String name, String text) =>
      GlpProgram.text(_p.run('reply(${GlpProgram.string(name)}, ${GlpProgram.string(text)}, R)', 'R'));
  String choose(String board) => GlpProgram.text(_p.run('choose(${GlpProgram.quoted(board)}, N)', 'N'));
  int side(String board) => GlpProgram.integer(_p.run('side(${GlpProgram.quoted(board)}, S)', 'S'));
  bool mate(String board) => GlpProgram.integer(_p.run('mate(${GlpProgram.quoted(board)}, V)', 'V')) == 1;
  bool autodraw(String board) => GlpProgram.integer(_p.run('autodraw(${GlpProgram.quoted(board)}, V)', 'V')) == 1;

  static String _names(List<String> xs) => '[${xs.map(GlpProgram.quoted).join(', ')}]';

  /// What it does in App (bot.glp, policy/8): yes_all, publish(T), install_own(T), offer(F, T), trust(K).
  List<GTerm> policy(String me, List<String> titles, List<String> published, List<String> installed, List<String> friends,
          List<String> knows, List<String> trusted) =>
      [
        for (final t in GlpProgram.list(_p.run(
            'policy(${GlpProgram.quoted(me)}, ${_names(titles)}, ${_names(published)}, ${_names(installed)}, '
                '${_names(friends)}, ${_names(knows)}, ${_names(trusted)}, A)',
            'A')))
          GlpProgram.term(t)
      ];
}

/// Today, as the compiled agents read it: the date in UTC, in whole days since 1970.
int todayUtc() => DateTime.now().toUtc().millisecondsSinceEpoch ~/ 86400000;

class ChatReplier {
  final MiniApp chat;
  final BotMind mind;
  final String Function(String key) nameOf;

  /// What it answered, `<from> <note>`, and to whom it wrote first, `hello <friend>`; kept by whoever runs the bot
  /// across its restarts.
  final Set<String> answered;
  void Function(String)? onAct;
  int _n = 0;

  ChatReplier(this.chat, this.mind, this.nameOf, this.answered);

  /// A name of its own for each message it sends (Chat: "Each message a person sends has a name of its own"): m and
  /// the number after the last it has, as the phone's UI style names a message (Chat.style, `Note IS NEW AS m1`),
  /// so that a conversation reads in the order it was written.
  GTerm _note() {
    var n = _n;
    for (final p in ['message', 'sent']) {
      for (final f in chat.facts(p)) {
        for (final x in f) {
          final m = RegExp(r'^m(\d+)$').firstMatch(textOf(x));
          if (m != null && int.parse(m[1]!) > n) n = int.parse(m[1]!);
        }
      }
    }
    _n = n + 1;
    return GString('m$_n');
  }

  bool _send(String to, String text) =>
      chat.propose(GStruct('message', [GAtom(to), GAtom(chat.me), speechOf(text, chat.me), _note()]));

  void tick() {
    for (final f in chat.friends) {
      if (answered.contains('hello $f')) continue;
      final h = mind.hello(nameOf(f));
      if (h.isNotEmpty && _send(f, h)) {
        answered.add('hello $f');
        onAct?.call('wrote first to ${f.substring(0, 8)}');
      }
      return;
    }
    for (final m in chat.facts('message')) {
      if (m.length != 3) continue;
      final from = textOf(m[0]), text = saidOf(m[1]), k = '$from ${textOf(m[2])}';
      if (text == null || answered.contains(k) || !chat.friends.contains(from)) continue;
      final r = mind.reply(nameOf(from), text);
      if (r.isNotEmpty && _send(from, r)) {
        answered.add(k);
        onAct?.call('replied to ${from.substring(0, 8)}: $r');
      }
      return;
    }
  }
}

class ChessPlayer {
  final MiniApp chess;
  final BotMind mind;
  void Function(String)? onAct;
  final Map<String, DateTime> _done = {};

  ChessPlayer(this.chess, this.mind);

  void tick() {
    final colours = {
      for (final c in chess.facts('colour'))
        if (c.length == 2 && c[1] is GInt) textOf(c[0]): (c[1] as GInt).value
    };
    for (final a in chess.facts('at')) {
      if (a.length != 4) continue;
      final game = a[0], opp = a[1], board = a[2], day = a[3];
      final b = textOf(board), mine = colours[textOf(game)];
      if (mine == null) continue;
      final key = '${textOf(game)} $b';
      final at = _done[key];
      if (at != null && DateTime.now().difference(at) < const Duration(seconds: 30)) continue;
      if (mind.side(b) != mine) {
        // The friend to move, checkmated: the bot claims the game.
        if (mind.mate(b) && chess.propose(GStruct('win', [GAtom(chess.me), opp, game, board, day]))) {
          _done[key] = DateTime.now();
          onAct?.call('claimed ${textOf(game)}');
        }
        continue;
      }
      // Checkmated, the bot resigns, so that its friend has the game.
      if (mind.mate(b)) {
        if (chess.propose(GStruct('resign', [GAtom(chess.me), opp, game, board, day]))) {
          _done[key] = DateTime.now();
          onAct?.call('resigned ${textOf(game)}');
        }
        continue;
      }
      final next = mind.choose(b);
      if (next.isEmpty) continue;
      final act = mind.autodraw(next)
          ? GStruct('drawing_move', [GAtom(chess.me), opp, game, board, day, GString(next)])
          : GStruct('move', [GAtom(chess.me), opp, game, board, day, GString(next), GInt(todayUtc())]);
      if (chess.propose(act)) {
        _done[key] = DateTime.now();
        onAct?.call('moved in ${textOf(game)}');
      }
    }
  }
}
