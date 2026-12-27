/// Nicknames: a name the person gives another person's key, kept on this device alone and shown in place of the
/// key wherever the app names that person (since 2026-12-27; Dan: "can we add the option to ... change/add a
/// nickname?").  GLP knows a person by key only; a nickname goes into no message, contract or protocol, and is
/// told to no one, so two people may call the same key by different names.  The key stays shown beside the name on
/// the person's row, so that a nickname cannot pass one person off as another.
library;

import 'dart:convert';
import 'dart:io' show File;

import 'package:flutter/foundation.dart';

/// Where the nicknames are kept across starts: the browser's storage, a file on a phone, or memory in a test.
abstract class NicknameKeeper {
  /// The nicknames kept, as written by [write], or null where none are.
  String? read();

  /// Whether [json] was kept.
  bool write(String json);
}

class MemoryNicknameKeeper implements NicknameKeeper {
  String? kept;
  @override
  String? read() => kept;
  @override
  bool write(String json) {
    kept = json;
    return true;
  }
}

/// The nicknames in a file of the app's own directory, on a phone.
class FileNicknameKeeper implements NicknameKeeper {
  final String path;
  FileNicknameKeeper(this.path);
  @override
  String? read() {
    try {
      final f = File(path);
      return f.existsSync() ? f.readAsStringSync() : null;
    } catch (_) {
      return null;
    }
  }

  @override
  bool write(String json) {
    try {
      File(path)
        ..parent.createSync(recursive: true)
        ..writeAsStringSync(json, flush: true);
      return true;
    } catch (_) {
      return false;
    }
  }
}

/// The nicknames by key, as the key is written.
class Nicknames extends ChangeNotifier {
  static const int maxLength = 40;
  final Map<String, String> _byKey = {};
  NicknameKeeper? _keeper;

  /// Whether a keeper holds the nicknames.
  bool get attached => _keeper != null;

  /// Read the nicknames [keeper] holds, and keep each change there from now on.
  void attach(NicknameKeeper keeper) {
    _keeper = keeper;
    _byKey.clear();
    try {
      final m = jsonDecode(keeper.read() ?? '{}');
      if (m is Map) {
        for (final e in m.entries) {
          final n = _clean('${e.value}');
          if (n != null) _byKey['${e.key}'] = n;
        }
      }
    } catch (_) {}
    notifyListeners();
  }

  /// The nickname of [key], or null where it has none.
  String? of(String key) => _byKey[key];

  /// Name [key] [name]; an empty name takes its nickname away.  Whether it was kept.
  bool set(String key, String name) {
    final n = _clean(name);
    if (n == null) {
      if (_byKey.remove(key) == null) return true;
    } else {
      if (_byKey[key] == n) return true;
      _byKey[key] = n;
    }
    notifyListeners();
    return _keeper?.write(jsonEncode(_byKey)) ?? true;
  }

  static String? _clean(String s) {
    final t = s.replaceAll(RegExp(r'\s+'), ' ').trim();
    if (t.isEmpty) return null;
    return t.length > maxLength ? t.substring(0, maxLength) : t;
  }

  @visibleForTesting
  void clear() {
    _byKey.clear();
    _keeper = null;
    notifyListeners();
  }
}

/// The app's nicknames, one set per running app.
final Nicknames nicknames = Nicknames();
