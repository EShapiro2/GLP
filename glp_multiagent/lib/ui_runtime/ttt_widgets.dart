/// The widgets tic-tac-toe declares (programs/social/graph/tttapp/game.vglp):
///
/// - `ttt_board`, its question TttTurn, `turn(F, M, Bd, C?)`: the board
///   with each empty cell to tap, the tap granting that cell, `c1` to `c9`,
///   at the question's position;
/// - `ttt_again`, its question TttAgain, `again(F, R, A?)`: how the game
///   ended and two buttons, Play again (`yes`) and Not now (`no`);
/// - `ttt_games`, its output thread, `Stream(Output)`, each item
///   `game(F, M, Bd, S)`: for each opponent the latest board and where the
///   game stands, in words.
///
/// Since 2026-12-24 (dan/browser-integration).
library;

import 'package:flutter/material.dart';

import 'bridge.dart';
import 'named_widgets.dart' show personName;
import 'term.dart';

const String tttBoardKey = 'ttt_board/0';
const String tttAgainKey = 'ttt_again/0';
const String tttGamesKey = 'ttt_games/0';

/// The key of cell [i], from 1, of the board of construct [id].
ValueKey<String> tttCellKey(int id, int i) => ValueKey('$id:ttt_cell:$i');

/// The key of the answer [a], yes or no, of construct [id].
ValueKey<String> tttAgainButtonKey(int id, String a) =>
    ValueKey('$id:ttt_again:$a');

/// The marks of a board `b(M1, ..., M9)`, each 'x', 'o' or 'e', or null.
List<String>? _marks(GTerm bd) {
  final (f, xs) = ctorArgs(bd);
  if (f != 'b' || xs.length != 9) return null;
  return [for (final x in xs) ctorArgs(x).$1];
}

String _markText(String m) => switch (m) { 'x' => 'X', 'o' => 'O', _ => '' };

/// The board drawn, each empty cell tapped by [onTap] where given.
Widget _board(BuildContext context, List<String> ms,
    {int? id, void Function(int cell)? onTap, double size = 240}) {
  final theme = Theme.of(context);
  Widget cell(int i) {
    final m = ms[i];
    final tappable = onTap != null && m == 'e';
    return Material(
      color: tappable
          ? theme.colorScheme.primaryContainer.withValues(alpha: 0.35)
          : theme.colorScheme.surfaceContainerHighest.withValues(alpha: 0.5),
      borderRadius: BorderRadius.circular(8),
      child: InkWell(
        key: id == null ? null : tttCellKey(id, i + 1),
        borderRadius: BorderRadius.circular(8),
        onTap: tappable ? () => onTap(i + 1) : null,
        child: Center(
          child: Text(_markText(m),
              style: TextStyle(
                  fontSize: size / 6,
                  fontWeight: FontWeight.bold,
                  color: m == 'x'
                      ? theme.colorScheme.primary
                      : theme.colorScheme.tertiary)),
        ),
      ),
    );
  }

  return SizedBox(
    width: size,
    height: size,
    child: GridView.count(
      crossAxisCount: 3,
      mainAxisSpacing: 6,
      crossAxisSpacing: 6,
      physics: const NeverScrollableScrollPhysics(),
      children: [for (var i = 0; i < 9; i++) cell(i)],
    ),
  );
}

Widget _cannot(String name, GTerm view) =>
    Text('$name cannot draw ${formatTerm(view)}',
        style: TextStyle(color: Colors.red.shade700));

/// `ttt_board`: the person's move.
Widget tttBoard(
    BuildContext context,
    OpenConstruct construct,
    GTerm dflt,
    GTerm view,
    List<int> at,
    void Function(GTerm path, GTerm raw) grant,
    GTerm? output) {
  final (f, xs) = ctorArgs(view);
  if (f != 'turn' || xs.length != 4) return _cannot('ttt_board', view);
  final ms = _marks(xs[2]);
  if (ms == null) return _cannot('ttt_board', view);
  final p = questionAt(xs[3]);
  final me = _markText(ctorArgs(xs[1]).$1);
  return Column(
    crossAxisAlignment: CrossAxisAlignment.center,
    children: [
      Text(
          p == null
              ? 'Move sent'
              : 'Your move against ${personName(xs[0])}. You play $me.',
          style: Theme.of(context).textTheme.titleMedium),
      const SizedBox(height: 10),
      _board(context, ms,
          id: construct.id,
          onTap: p == null ? null : (i) => grant(p, GAtom('c$i'))),
    ],
  );
}

/// `ttt_again`: whether to play again.
Widget tttAgain(
    BuildContext context,
    OpenConstruct construct,
    GTerm dflt,
    GTerm view,
    List<int> at,
    void Function(GTerm path, GTerm raw) grant,
    GTerm? output) {
  final (f, xs) = ctorArgs(view);
  if (f != 'again' || xs.length != 3) return _cannot('ttt_again', view);
  final who = personName(xs[0]);
  final r = ctorArgs(xs[1]).$1;
  final said = switch (r) {
    'won' => 'You won against $who.',
    'lost' => '$who won this one.',
    _ => 'A draw with $who.',
  };
  final p = questionAt(xs[2]);
  return Column(
    crossAxisAlignment: CrossAxisAlignment.start,
    children: [
      Text(said, style: Theme.of(context).textTheme.titleMedium),
      const SizedBox(height: 8),
      if (p == null)
        Text(ctorArgs(xs[2]).$1 == 'yes'
            ? 'Waiting for $who to play again'
            : 'Not playing again')
      else
        Wrap(spacing: 8, children: [
          FilledButton(
              key: tttAgainButtonKey(construct.id, 'yes'),
              onPressed: () => grant(p, const GAtom('yes')),
              child: const Text('Play again')),
          OutlinedButton(
              key: tttAgainButtonKey(construct.id, 'no'),
              onPressed: () => grant(p, const GAtom('no')),
              child: const Text('Not now')),
        ]),
    ],
  );
}

/// Where a game stands, in words.
String _status(String s, String who, GTerm st) => switch (s) {
      'your_turn' => 'Your turn',
      'their_turn' => "$who's turn",
      'won' => 'You won',
      'lost' => '$who won',
      'drawn' => 'A draw',
      'taken' => 'That cell is taken, pick another',
      'bad_move' => '$who made a move that is not allowed; the game ended',
      'left' => '$who left the game',
      'no_rematch' => '$who is not playing again',
      _ => formatTerm(st),
    };

/// `ttt_games`: each opponent's latest board.
Widget tttGames(
    BuildContext context,
    OpenConstruct construct,
    GTerm dflt,
    GTerm view,
    List<int> at,
    void Function(GTerm path, GTerm raw) grant,
    GTerm? output) {
  final items = view is GList ? view.items : const <GTerm>[];
  final latest = <String, List<GTerm>>{};
  for (final e in items) {
    final (f, xs) = ctorArgs(e);
    if (f == 'game' && xs.length == 4) latest[formatTerm(xs[0])] = xs;
  }
  if (latest.isEmpty) {
    return Padding(
      padding: const EdgeInsets.all(12),
      child: Text(
          'No game yet. On Home, invite a friend to Tic-tac-toe from their card, '
          'or accept their invitation.',
          style: TextStyle(color: Colors.grey.shade700)),
    );
  }
  return Column(
    crossAxisAlignment: CrossAxisAlignment.start,
    children: [
      for (final xs in latest.values)
        Padding(
          padding: const EdgeInsets.symmetric(vertical: 8),
          child: Row(
            crossAxisAlignment: CrossAxisAlignment.start,
            children: [
              _board(context, _marks(xs[2]) ?? List.filled(9, 'e'), size: 96),
              const SizedBox(width: 12),
              Expanded(
                child: Column(
                  crossAxisAlignment: CrossAxisAlignment.start,
                  children: [
                    Text(personName(xs[0]),
                        style: Theme.of(context).textTheme.titleMedium),
                    Text('You play ${_markText(ctorArgs(xs[1]).$1)}'),
                    Text(_status(ctorArgs(xs[3]).$1, personName(xs[0]), xs[3])),
                  ],
                ),
              ),
            ],
          ),
        ),
    ],
  );
}
