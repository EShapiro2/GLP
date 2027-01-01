/// A program's package map: the core version it was compiled for and the exact
/// logic packages it uses, by name, version and hash.  The package map's hash enters
/// the program's identity, so that two agents of one program run the same
/// package code; a UI package or a helper is personal and never in a package map.
library;

import 'dart:convert';

import 'canonical_json.dart';
import 'manifest.dart';
import 'package.dart';

class PackageMapError implements Exception {
  final String message;
  PackageMapError(this.message);
  @override
  String toString() => 'PackageMapError: $message';
}

class Pin {
  final String name;
  final Version version;
  final String hash;
  const Pin(this.name, this.version, this.hash);
  Map<String, String> toJson() => {'name': name, 'version': '$version', 'hash': hash};
}

class PackageMap {
  /// The version of the GLP core (the VM and its package host) the program
  /// was compiled for; a core of another version refuses to run it.
  final String core;
  final List<Pin> packages;

  PackageMap(this.core, List<Pin> pins)
    : packages = (List<Pin>.of(pins)..sort((a, b) => a.name.compareTo(b.name))) {
    for (var i = 1; i < packages.length; i++) {
      if (packages[i].name == packages[i - 1].name) {
        throw PackageMapError('${packages[i].name} pinned twice');
      }
    }
  }

  Pin? operator [](String name) {
    for (final p in packages) {
      if (p.name == name) return p;
    }
    return null;
  }

  String toCanonical() =>
      canonicalJson({'core': core, 'packages': packages.map((p) => p.toJson()).toList()});

  /// The package map's hash, which the program's compiled artefact records.
  String get hash => sha256Hex(utf8.encode(toCanonical()));

  static PackageMap parse(String text) {
    final j = jsonDecode(text) as Map<String, Object?>;
    final map = PackageMap(
      j['core'] as String,
      (j['packages'] as List).map((e) {
        final m = (e as Map).cast<String, Object?>();
        return Pin(m['name'] as String, Version.parse(m['version'] as String), m['hash'] as String);
      }).toList(),
    );
    if (map.toCanonical() != text) throw PackageMapError('package map is not in canonical form');
    return map;
  }
}
