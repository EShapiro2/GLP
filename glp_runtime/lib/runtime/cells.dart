/// Tables and sets of heap cells for one clause try: small, short-lived, and
/// searched by comparing references.
///
/// A clause try assigns a goal writer or two, meets a reader or two and walks
/// a term of a few cells, so its tables have one or two entries as a rule.
/// They are arrays, searched from the start; the arrays of a table that serves
/// try after try are kept when it is cleared.  Past [_scanned] entries, which
/// a walk of a large term makes, an index by identity finds an entry, so no
/// walk costs the square of its size.  Until 2026-12-29 these were hash maps
/// and sets, made anew by nearly every clause try.
library;

import 'dart:collection' show SetBase;

import 'heap_fcp.dart' show HeapCell;

const int _scanned = 16;

/// A table from cells, or other objects compared by identity, to values, in
/// the order the keys were first entered.  It is the tentative writer
/// substitution σ̂w of a clause try (each goal writer the head has assigned,
/// with what it is assigned), and what a walk of a term notes of the variables
/// and structures it met.
class CellTable {
  List<Object?> _keys = _none;
  List<Object?> _values = _none;
  int _length = 0;

  /// The position of each key, once there are more than [_scanned].
  Map<Object, int>? _positions;

  static const List<Object?> _none = <Object?>[];

  int get length => _length;
  bool get isEmpty => _length == 0;
  bool get isNotEmpty => _length != 0;

  /// The cell entered at position [i], from 0 in the order of entry.
  HeapCell cellAt(int i) => _keys[i] as HeapCell;

  /// The value of the key at position [i].
  Object? valueAt(int i) => _values[i];

  /// Replace the value of the key at position [i].
  void setValueAt(int i, Object? value) {
    _values[i] = value;
  }

  @pragma('vm:prefer-inline')
  int _find(Object key) => _length == 0 ? -1 : _search(key);

  int _search(Object key) {
    final positions = _positions;
    if (positions != null) return positions[key] ?? -1;
    final keys = _keys;
    for (var i = 0; i < _length; i++) {
      if (identical(keys[i], key)) return i;
    }
    return -1;
  }

  bool containsKey(Object key) => _find(key) >= 0;

  Object? operator [](Object key) {
    final i = _find(key);
    return i < 0 ? null : _values[i];
  }

  void operator []=(Object key, Object? value) {
    final i = _find(key);
    if (i >= 0) {
      _values[i] = value;
      return;
    }
    final n = _length;
    if (n == _keys.length) {
      _keys = _grown(_keys, n);
      _values = _grown(_values, n);
    }
    _keys[n] = key;
    _values[n] = value;
    _length = n + 1;
    if (n >= _scanned) {
      final positions = _positions;
      if (positions == null) {
        final made = Map<Object, int>.identity();
        for (var j = 0; j <= n; j++) {
          made[_keys[j]!] = j;
        }
        _positions = made;
      } else {
        positions[key] = n;
      }
    }
  }

  void clear() {
    final n = _length;
    if (n == 0) return;
    _length = 0;
    if (_positions != null) {
      // The arrays of a large table are not kept for the tries after it.
      _positions = null;
      _keys = _none;
      _values = _none;
      return;
    }
    for (var i = 0; i < n; i++) {
      _keys[i] = null;
      _values[i] = null;
    }
  }
}

List<Object?> _grown(List<Object?> list, int n) {
  final grown = List<Object?>.filled(n == 0 ? 4 : 2 * n, null);
  for (var i = 0; i < n; i++) {
    grown[i] = list[i];
  }
  return grown;
}

/// A set of cells, in the order they were added.
class CellSet extends SetBase<HeapCell> {
  List<Object?> _cells = CellTable._none;
  int _length = 0;

  /// The cells, once there are more than [_scanned].
  Set<Object>? _index;

  /// The cell added at position [i], from 0.
  HeapCell cellAt(int i) => _cells[i] as HeapCell;

  @override
  int get length => _length;

  @override
  bool get isEmpty => _length == 0;

  @override
  bool get isNotEmpty => _length != 0;

  @override
  bool contains(Object? element) {
    if (_length == 0) return false;
    final index = _index;
    if (index != null) return index.contains(element);
    final cells = _cells;
    for (var i = 0; i < _length; i++) {
      if (identical(cells[i], element)) return true;
    }
    return false;
  }

  @override
  bool add(HeapCell value) {
    if (contains(value)) return false;
    final n = _length;
    if (n == _cells.length) _cells = _grown(_cells, n);
    _cells[n] = value;
    _length = n + 1;
    if (n >= _scanned) {
      final index = _index;
      if (index == null) {
        final made = Set<Object>.identity();
        for (var j = 0; j <= n; j++) {
          made.add(_cells[j]!);
        }
        _index = made;
      } else {
        index.add(value);
      }
    }
    return true;
  }

  /// Add every cell of [other], in its order.
  void addCells(CellSet other) {
    for (var i = 0; i < other._length; i++) {
      add(other.cellAt(i));
    }
  }

  @override
  void clear() {
    final n = _length;
    if (n == 0) return;
    _length = 0;
    if (_index != null) {
      _index = null;
      _cells = CellTable._none;
      return;
    }
    for (var i = 0; i < n; i++) {
      _cells[i] = null;
    }
  }

  @override
  HeapCell? lookup(Object? element) =>
      contains(element) ? element as HeapCell : null;

  @override
  bool remove(Object? value) {
    for (var i = 0; i < _length; i++) {
      if (!identical(_cells[i], value)) continue;
      for (var j = i + 1; j < _length; j++) {
        _cells[j - 1] = _cells[j];
      }
      _cells[--_length] = null;
      _index?.remove(value);
      return true;
    }
    return false;
  }

  @override
  Iterator<HeapCell> get iterator => _CellIterator(this);

  @override
  List<HeapCell> toList({bool growable = true}) =>
      List<HeapCell>.generate(_length, cellAt, growable: growable);

  @override
  Set<HeapCell> toSet() => {...this};
}

class _CellIterator implements Iterator<HeapCell> {
  final CellSet _set;
  int _at = -1;
  _CellIterator(this._set);

  @override
  bool moveNext() => ++_at < _set._length;

  @override
  HeapCell get current => _set.cellAt(_at);
}
