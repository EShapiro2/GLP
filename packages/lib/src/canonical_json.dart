/// Canonical JSON: object keys sorted, no whitespace, integers only (no
/// floats), strings as `jsonEncode` prints them.  Two equal values print the
/// same bytes, so a hash of the text is a hash of the value.
library;

import 'dart:convert';

String canonicalJson(Object? v) {
  final b = StringBuffer();
  void w(Object? x) {
    if (x == null || x is bool || x is String) {
      b.write(jsonEncode(x));
    } else if (x is int) {
      b.write(x);
    } else if (x is List) {
      b.write('[');
      for (var i = 0; i < x.length; i++) {
        if (i > 0) b.write(',');
        w(x[i]);
      }
      b.write(']');
    } else if (x is Map) {
      final keys = x.keys.cast<String>().toList()..sort();
      b.write('{');
      for (var i = 0; i < keys.length; i++) {
        if (i > 0) b.write(',');
        b.write(jsonEncode(keys[i]));
        b.write(':');
        w(x[keys[i]]);
      }
      b.write('}');
    } else {
      throw ArgumentError('not canonical JSON: ${x.runtimeType}');
    }
  }

  w(v);
  return b.toString();
}
