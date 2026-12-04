/// A value drawn by its drawing program (pictures.dart): the cells of its picture, and, where the person may give a
/// value by tapping it, her taps handed to the program until they give one.
library;

import 'package:flutter/material.dart';

import 'pictures.dart';

class PictureBox extends StatefulWidget {
  final PictureProgram program;

  /// The value drawn; null where there is none.
  final String? value;

  /// Told the value the taps give; null, and the picture takes no tap.
  final void Function(String value)? onPicked;
  final String keyName;
  const PictureBox({super.key, required this.program, required this.value, this.onPicked, required this.keyName});

  @override
  State<PictureBox> createState() => _PictureBoxState();
}

class _PictureBoxState extends State<PictureBox> {
  List<int> _taps = const [];
  String? _drawnFor;
  Picture? _picture;

  static const _shades = {
    'light': Color(0xFFF0D9B5),
    'dark': Color(0xFFB58863),
    'on': Color(0xFFF6E27A),
    'hint': Color(0xFFB9D98A),
    'off': Color(0xFFE6E6E6),
  };

  Picture? _draw() {
    final k = '${widget.value}|${_taps.join(',')}';
    if (_drawnFor != k) {
      _drawnFor = k;
      _picture = widget.program.draw(widget.value, _taps);
    }
    return _picture;
  }

  @override
  void didUpdateWidget(PictureBox old) {
    super.didUpdateWidget(old);
    if (old.value != widget.value) _taps = const [];
  }

  void _tap(int tap) {
    final v = widget.value, done = widget.onPicked;
    if (v == null || done == null) return;
    final taps = [..._taps, tap];
    switch (widget.program.pick(taps, v)) {
      case PickedValue(:final value):
        setState(() => _taps = const []);
        done(value);
      case PickedMore():
        setState(() => _taps = taps);
      case PickedNone():
        // The taps start again, from this one where it begins a value.
        final again = widget.program.pick([tap], v) is PickedMore ? [tap] : const <int>[];
        setState(() => _taps = again);
    }
  }

  @override
  Widget build(BuildContext context) {
    final p = _draw();
    if (p == null || p.cols < 1 || p.cells.isEmpty) return const SizedBox.shrink();
    final rows = (p.cells.length / p.cols).ceil();
    final board = AspectRatio(
      aspectRatio: p.cols / rows,
      child: LayoutBuilder(builder: (context, box) {
        final s = box.maxWidth / p.cols;
        return Stack(children: [
          for (final (i, c) in p.cells.indexed)
            Positioned(
              left: (i % p.cols) * s,
              top: (i ~/ p.cols) * s,
              width: s,
              height: s,
              child: GestureDetector(
                key: ValueKey('ui:pic:${widget.keyName}:${c.tap}'),
                onTap: () => _tap(c.tap),
                child: Container(
                  color: _shades[c.shade] ?? _shades['light'],
                  alignment: Alignment.center,
                  child: c.sym.isEmpty
                      ? null
                      : Text(c.sym,
                          style: TextStyle(
                              fontSize: s * .74,
                              height: 1,
                              color: Colors.black,
                              fontFamilyFallback: const ['ChessGlyphs'])),
                ),
              ),
            ),
        ]);
      }),
    );
    if (p.caption.isEmpty) return board;
    return Column(crossAxisAlignment: CrossAxisAlignment.stretch, children: [
      Padding(
        padding: const EdgeInsets.only(bottom: 6),
        child: Text(p.caption,
            key: ValueKey('ui:pic:${widget.keyName}:caption'),
            style: Theme.of(context).textTheme.titleMedium?.copyWith(fontWeight: FontWeight.w600)),
      ),
      board,
    ]);
  }
}
