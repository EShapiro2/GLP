/// The drawing programs of the UI language (paper The Grassroots UI Layer, "Drawing programs";
/// programs/gce/ui/pictures): a UI style draws a value as a picture, "Board IS DRAWN BY chessboard", and lets the
/// person give a value by tapping one, "Next IS PICKED ON chessboard FROM Board".  Each program is a GLP program,
/// programs/gce/ui/pictures/NAME.glp, run here in an engine of its own, with the programs it names on a line
/// `%% uses: PATH` (relative to it) loaded with it.  It answers two questions: `draw(V, Taps, P)`, the picture of
/// the value V with the taps so far marked, `picture(Cols, Cells, Caption)`, each cell `cell(Symbol, Shade, Tap)`; and
/// `pick(Taps, V, R)`, for the taps so far on the picture of V, `value(W)`, `more` or `none`.  The renderer draws
/// only cells, and decides nothing of the contract.
library;

import 'package:glp_runtime/runtime/terms.dart' as rt;

import 'glp_program.dart';

/// A cell of a picture: what it shows, its shade (`light`, `dark`, `on`, `hint`, `off`) and what a tap on it gives.
typedef PictureCell = ({String sym, String shade, int tap});

/// A picture: its cells row by row from the top, [cols] a row, and a line said with it (empty for none).
typedef Picture = ({int cols, List<PictureCell> cells, String caption});

/// What the taps so far give: a value, one more tap needed, or nothing.
sealed class Picked {
  const Picked();
}

class PickedValue extends Picked {
  final String value;
  const PickedValue(this.value);
}

class PickedMore extends Picked {
  const PickedMore();
}

class PickedNone extends Picked {
  const PickedNone();
}

class PictureProgram {
  final GlpProgram _p;
  PictureProgram._(this._p);

  /// The program [name] of the programs' directory, with what it uses; null where it does not load.
  static PictureProgram? load(String programs, String name) {
    final p = GlpProgram.load('$programs/gce/ui/pictures/$name.glp', '$programs/self.glp');
    return p == null ? null : PictureProgram._(p);
  }

  static String _q(String s) => GlpProgram.quoted(s);
  rt.Term? _run(String goal, String out) => _p.run(goal, out);
  static List<rt.Term> _list(rt.Term? t) => GlpProgram.list(t);
  static String _text(rt.Term? t) => GlpProgram.text(t);
  static int _int(rt.Term? t) => GlpProgram.integer(t);

  /// The picture of [value] (null: none), the [taps] so far marked.
  Picture? draw(String? value, List<int> taps) {
    final t = _run('draw(${value == null ? 'nothing' : _q(value)}, [${taps.join(', ')}], P)', 'P');
    if (t is! rt.StructTerm || t.functor != 'picture' || t.args.length < 2) return null;
    return (
      cols: _int(t.args[0]),
      cells: [
        for (final c in _list(t.args[1]))
          if (c is rt.StructTerm && c.functor == 'cell' && c.args.length == 3)
            (sym: _text(c.args[0]), shade: _text(c.args[1]), tap: _int(c.args[2]))
      ],
      caption: t.args.length > 2 ? _text(t.args[2]) : ''
    );
  }

  /// What the [taps] so far on the picture of [value] give.
  Picked pick(List<int> taps, String value) {
    final t = _run('pick([${taps.join(', ')}], ${_q(value)}, R)', 'R');
    if (t is rt.StructTerm && t.functor == 'value' && t.args.length == 1) return PickedValue(_text(t.args[0]));
    if (t is rt.ConstTerm && t.value == 'more') return const PickedMore();
    return const PickedNone();
  }
}

/// The drawing programs of the programs' directory, each loaded once, when first named.
class Pictures {
  final String programs;
  final Map<String, PictureProgram?> _loaded = {};
  Pictures(this.programs);

  PictureProgram? of(String name) => _loaded.putIfAbsent(name, () => PictureProgram.load(programs, name));
}
