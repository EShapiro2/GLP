import 'heap_fcp.dart' show HeapCell;

/// The tentative writer substitution σ̂w of a clause attempt: the goal writers
/// the head has assigned, each with what it is assigned, in the order they
/// were first assigned.
///
/// A head assigns a writer or two, so the pairs are held in two arrays and a
/// writer is found by comparing cells, which are identical or different.  The
/// arrays serve every clause attempt in turn: [clear] empties the entries used
/// and frees nothing.  A substitution past [_scanned] pairs, which only the
/// unification of two large goal terms makes (a repeated head writer), is
/// found by a map of its cells besides, so that no attempt costs the square of
/// its bindings.  Until 2026-12-29 every attempt that assigned a writer made a
/// hash map, and a commit a second one.
class WriterBindings {
  static const int _scanned = 16;

  List<HeapCell?> _cells = List<HeapCell?>.filled(_scanned, null);
  List<Object?> _values = List<Object?>.filled(_scanned, null);
  int _length = 0;

  /// The position of each cell, once there are more than [_scanned].
  Map<HeapCell, int>? _positions;

  int get length => _length;
  bool get isEmpty => _length == 0;
  bool get isNotEmpty => _length != 0;

  /// The writer assigned at position [i], from 0 in the order of assignment.
  HeapCell cellAt(int i) => _cells[i]!;

  /// What the writer at position [i] is assigned.
  Object? valueAt(int i) => _values[i];

  /// Replace what the writer at position [i] is assigned.
  void setValueAt(int i, Object? value) {
    _values[i] = value;
  }

  @pragma('vm:prefer-inline')
  int _find(HeapCell cell) {
    if (_length == 0) return -1;
    return _search(cell);
  }

  int _search(HeapCell cell) {
    final positions = _positions;
    if (positions != null) return positions[cell] ?? -1;
    final cells = _cells;
    for (var i = 0; i < _length; i++) {
      if (identical(cells[i], cell)) return i;
    }
    return -1;
  }

  bool containsKey(HeapCell cell) => _find(cell) >= 0;

  Object? operator [](HeapCell cell) {
    final i = _find(cell);
    return i < 0 ? null : _values[i];
  }

  void operator []=(HeapCell cell, Object? value) {
    final i = _find(cell);
    if (i >= 0) {
      _values[i] = value;
      return;
    }
    final n = _length;
    if (n == _cells.length) {
      _cells = List<HeapCell?>.filled(2 * n, null)..setRange(0, n, _cells);
      _values = List<Object?>.filled(2 * n, null)..setRange(0, n, _values);
    }
    _cells[n] = cell;
    _values[n] = value;
    _length = n + 1;
    if (n >= _scanned) {
      final positions = _positions;
      if (positions == null) {
        _positions = {for (var j = 0; j <= n; j++) _cells[j]!: j};
      } else {
        positions[cell] = n;
      }
    }
  }

  void clear() {
    final n = _length;
    if (n == 0) return;
    if (_positions != null) {
      // A large one is not kept for the attempts after it.
      _positions = null;
      _cells = List<HeapCell?>.filled(_scanned, null);
      _values = List<Object?>.filled(_scanned, null);
    } else {
      for (var i = 0; i < n; i++) {
        _cells[i] = null;
        _values[i] = null;
      }
    }
    _length = 0;
  }
}
