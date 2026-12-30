import 'heap_fcp.dart' show HeapCell;

/// A table of heap cells, each with a value, in the order they were entered:
/// the tentative writer substitution σ̂w of a clause try, each goal writer the
/// head assigned with what it is assigned; or, entered with [add], a set of
/// cells.  A guard's walk of a term enters structures too (`_termVariables`).
/// A key is compared by identity.
///
/// A clause try enters a cell or two, so the table is an array searched from
/// its start, which a cleared table keeps for the next try.  Past
/// [_scanned] entries, as a walk of a large term makes, a hash map finds an
/// entry's place.
class CellTable {
  static const int _scanned = 16;

  static final List<Object?> _none = List.filled(0, null);

  List<Object?> _entries = _none; // each key, then its value
  Map<Object, int>? _places;
  int length = 0;

  bool get isEmpty => length == 0;
  bool get isNotEmpty => length != 0;

  HeapCell cellAt(int i) => _entries[2 * i] as HeapCell;
  Object? valueAt(int i) => _entries[2 * i + 1];
  void setValueAt(int i, Object? value) => _entries[2 * i + 1] = value;

  /// The cells, in the order they were entered.
  List<HeapCell> get cells =>
      [for (var i = 0; i < length; i++) cellAt(i)];

  int _find(Object key) {
    final places = _places;
    if (places != null) return places[key] ?? -1;
    for (var i = 0; i < length; i++) {
      if (identical(_entries[2 * i], key)) return i;
    }
    return -1;
  }

  bool containsKey(Object key) => _find(key) >= 0;

  Object? operator [](Object key) {
    final i = _find(key);
    return i < 0 ? null : valueAt(i);
  }

  void operator []=(Object key, Object? value) {
    var i = _find(key);
    if (i < 0) {
      i = length++;
      if (2 * i == _entries.length) {
        _entries = List.filled(4 * i + 4, null)..setRange(0, 2 * i, _entries);
      }
      _entries[2 * i] = key;
      if (length == _scanned) {
        _places = Map.identity();
        for (var j = 0; j < i; j++) {
          _places![_entries[2 * j]!] = j;
        }
      }
      _places?[key] = i;
    }
    setValueAt(i, value);
  }

  /// Enter [key], with no value; false where the table has it.
  bool add(Object key) {
    if (containsKey(key)) return false;
    this[key] = null;
    return true;
  }

  void addAll(List<HeapCell> cells) {
    for (final cell in cells) {
      add(cell);
    }
  }

  void clear() {
    for (var i = 0; i < 2 * length; i++) {
      _entries[i] = null;
    }
    _places = null;
    length = 0;
  }
}
