/// A board of chess, on which a person sees a position and picks a move.
///
/// A position is the text of the term `pos(Cells, Side, ...)` of
/// programs/vglp/cva/algorithms/chess.glp: 64 cells from a1 to h8, each 0 or
/// the colour of its piece times 10 plus its kind.  The board knows no rule but
/// who is to move, and that a pawn on the last rank becomes another piece: the
/// program says whether a move is legal, and which position is after it.
library;

import 'package:flutter/material.dart';

import 'ui_runtime/term.dart';

/// A move that a person picked: two squares from 0, a1, to 63, h8, and the kind
/// of piece that a pawn becomes, 2 to 5, or 0.
class ChessMove {
  final int from, to, kind;
  const ChessMove(this.from, this.to, [this.kind = 0]);

  /// The value of the field on the position [board], for the program.
  GTerm on(String board) => GStruct('picked', [
        GAtom(board),
        GStruct('move', [GInt(from), GInt(to), GInt(kind)]),
      ]);

  @override
  bool operator ==(Object other) =>
      other is ChessMove &&
      (from, to, kind) == (other.from, other.to, other.kind);
  @override
  int get hashCode => Object.hash(from, to, kind);
  @override
  String toString() => 'move($from,$to,$kind)';
}

/// What the board shows of a position.
class ChessPosition {
  static const int white = 1, black = 2;
  static const int _pawn = 1;

  final List<int> cells;

  /// The side that is to move.
  final int side;
  const ChessPosition._(this.cells, this.side);

  /// The position whose text is [text], or null.
  static ChessPosition? of(String text) {
    if (tryParseTerm(text)
        case GStruct(
          functor: 'pos',
          args: [GList(:final items), GInt(value: final side), ...]
        ) when items.length == 64 && (side == white || side == black)) {
      final cells = [
        for (final c in items)
          if (c case GInt(:final value) when _names(value)) value
      ];
      if (cells.length == 64) return ChessPosition._(cells, side);
    }
    return null;
  }

  static bool _names(int cell) =>
      cell == 0 ||
      (cell ~/ 10 == white || cell ~/ 10 == black) &&
          cell % 10 >= _pawn &&
          cell % 10 <= 6;

  int colour(int square) => cells[square] ~/ 10;

  /// Whether a move from [from] to [to] makes of a pawn another piece.
  bool promotes(int from, int to) =>
      cells[from] % 10 == _pawn &&
      to ~/ 8 == (colour(from) == white ? 7 : 0);
}

/// The board of [position].  The side of [mine], white or black, is below.
/// With [onPicked] a person whose turn it is picks a move by two taps, a piece
/// and its square; [onPicked] gets the move, or null when it is taken back.
class ChessBoard extends StatefulWidget {
  final String position;
  final int mine;
  final ValueChanged<ChessMove?>? onPicked;
  const ChessBoard(
      {super.key,
      required this.position,
      this.mine = ChessPosition.white,
      this.onPicked});

  @override
  State<ChessBoard> createState() => _ChessBoardState();
}

class _ChessBoardState extends State<ChessBoard> {
  late ChessPosition? _position = ChessPosition.of(widget.position);
  int? _from, _to;
  int _kind = 0;

  @override
  void didUpdateWidget(ChessBoard old) {
    super.didUpdateWidget(old);
    if (old.position == widget.position && old.mine == widget.mine) return;
    _position = ChessPosition.of(widget.position);
    // The move was one on the position before.
    final picked = _from != null && _to != null;
    _from = _to = null;
    _kind = 0;
    if (picked) {
      WidgetsBinding.instance.addPostFrameCallback((_) {
        if (mounted) widget.onPicked?.call(null);
      });
    }
  }

  bool _mayPick(ChessPosition p) =>
      widget.onPicked != null && p.side == widget.mine;

  void _tap(ChessPosition p, int square) {
    final had = _move(p);
    setState(() {
      _kind = 0;
      if (p.colour(square) == p.side) {
        _from = _from == square && _to == null ? null : square;
        _to = null;
      } else if (_from != null) {
        _to = _to == square ? null : square;
      }
    });
    _tell(p, had);
  }

  void _become(ChessPosition p, int kind) {
    final had = _move(p);
    setState(() => _kind = kind);
    _tell(p, had);
  }

  /// The move that is picked; a pawn on the last rank needs its new kind.
  ChessMove? _move(ChessPosition p) {
    final (from, to) = (_from, _to);
    if (from == null || to == null) return null;
    if (p.promotes(from, to) && _kind == 0) return null;
    return ChessMove(from, to, _kind);
  }

  void _tell(ChessPosition p, ChessMove? had) {
    final now = _move(p);
    if (now != had) widget.onPicked?.call(now);
  }

  @override
  Widget build(BuildContext context) {
    final p = _position;
    if (p == null) return const SizedBox.shrink();
    final colours = Theme.of(context).colorScheme;
    final below = widget.mine == ChessPosition.white;
    final (from, to) = (_from, _to);
    // The turn is a line at the side of the one who is to move.
    Widget turn(bool on) => Container(
        height: 5,
        margin: const EdgeInsets.symmetric(vertical: 3),
        decoration: BoxDecoration(
            color: on ? colours.primary : Colors.transparent,
            borderRadius: BorderRadius.circular(3)));
    return Column(mainAxisSize: MainAxisSize.min, children: [
      turn(p.side != widget.mine),
      ConstrainedBox(
        constraints: const BoxConstraints(maxWidth: 480),
        child: AspectRatio(
          aspectRatio: 1,
          // A board is the same in a language that is written from the right.
          child: Directionality(
            textDirection: TextDirection.ltr,
            child: ClipRRect(
              borderRadius: BorderRadius.circular(8),
              child: Column(children: [
                for (var row = 0; row < 8; row++)
                  Expanded(
                    child: Row(
                        crossAxisAlignment: CrossAxisAlignment.stretch,
                        children: [
                          for (var column = 0; column < 8; column++)
                            Expanded(
                                child: _square(p,
                                    below
                                        ? (7 - row) * 8 + column
                                        : row * 8 + 7 - column)),
                        ]),
                  ),
              ]),
            ),
          ),
        ),
      ),
      turn(p.side == widget.mine),
      if (from != null && to != null && p.promotes(from, to))
        Row(mainAxisAlignment: MainAxisAlignment.center, children: [
          for (final kind in const [5, 4, 3, 2])
            Semantics(
              button: true,
              selected: _kind == kind,
              label: _signs[kind],
              excludeSemantics: true,
              child: InkWell(
                key: Key('become $kind'),
                onTap: () => _become(p, kind),
                child: Container(
                  width: 56,
                  height: 56,
                  margin: const EdgeInsets.all(4),
                  decoration: BoxDecoration(
                      color: _light,
                      borderRadius: BorderRadius.circular(12),
                      border: Border.all(
                          width: _kind == kind ? 4 : 1,
                          color: _kind == kind ? colours.primary : _dark)),
                  child: _Piece(p.side * 10 + kind),
                ),
              ),
            ),
        ]),
    ]);
  }

  static const _light = Color(0xFFF1ECFB), _dark = Color(0xFFB4A2DC);

  Widget _square(ChessPosition p, int square) {
    final (from, to) = (_from, _to);
    // The piece stands where the move puts it, faintly where it was.
    var cell = p.cells[square];
    if (from != null && square == to) {
      cell = _kind == 0 ? p.cells[from] : p.side * 10 + _kind;
    }
    final on = square == from || square == to;
    final Widget face = Container(
      decoration: BoxDecoration(
          color: (square % 8 + square ~/ 8).isOdd ? _light : _dark,
          border: on
              ? Border.all(
                  width: 3, color: Theme.of(context).colorScheme.primary)
              : null),
      child: cell == 0
          ? null
          : Opacity(
              opacity: square == from && to != null ? .3 : 1,
              child: _Piece(cell)),
    );
    final free = _mayPick(p) && (p.colour(square) == p.side || from != null);
    return Semantics(
      label: [chessSquare(square), if (cell != 0) _sign(cell)].join(' '),
      button: free,
      selected: on,
      excludeSemantics: true,
      onTap: free ? () => _tap(p, square) : null,
      child: GestureDetector(
        key: Key('square $square'),
        behavior: HitTestBehavior.opaque,
        onTap: free ? () => _tap(p, square) : null,
        child: face,
      ),
    );
  }
}

/// The name of a square, as `e4`.
String chessSquare(int square) =>
    '${'abcdefgh'[square % 8]}${square ~/ 8 + 1}';

/// The signs of the pieces by their kind, first those of black, which are full.
const _signs = ['', '♟', '♞', '♝', '♜', '♛', '♚'];
const _whiteSigns = ['', '♙', '♘', '♗', '♖', '♕', '♔'];

String _sign(int cell) =>
    (cell ~/ 10 == ChessPosition.white ? _whiteSigns : _signs)[cell % 10];

/// A piece that fills its square, whatever the size of the letters: its full
/// sign in its colour, with a line round it in the other.
class _Piece extends StatelessWidget {
  final int cell;
  const _Piece(this.cell);

  static const _ink = Color(0xFF231A38);

  @override
  Widget build(BuildContext context) => LayoutBuilder(builder: (_, box) {
        final size = box.biggest.shortestSide * .82;
        final white = cell ~/ 10 == ChessPosition.white;
        Text sign(Paint paint) => Text(_signs[cell % 10],
            textScaler: TextScaler.noScaling,
            style: TextStyle(
                fontFamily: 'ChessGlyphs',
                fontSize: size,
                height: 1,
                foreground: paint));
        return Center(
          child: Stack(alignment: Alignment.center, children: [
            sign(Paint()
              ..style = PaintingStyle.stroke
              ..strokeJoin = StrokeJoin.round
              ..strokeWidth = size * .09
              ..color = white ? _ink : Colors.white),
            sign(Paint()..color = white ? Colors.white : _ink),
          ]),
        );
      });
}
