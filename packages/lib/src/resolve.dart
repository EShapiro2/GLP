/// Version resolution by minimal version selection (Cox, "Minimal Version
/// Selection", 2018), as Go modules do it: every requirement names a
/// package and the least version it needs; the chosen version of each
/// package is the greatest of the least versions required of it anywhere in
/// the requirement graph.  The result is the same whoever computes it and
/// whatever newer versions exist, and needs no solver and no registry.
library;

import 'package_map.dart';
import 'manifest.dart';

class ResolveError implements Exception {
  final String message;
  ResolveError(this.message);
  @override
  String toString() => 'ResolveError: $message';
}

/// What the resolver may consult: the manifest and hash of a version of a
/// package the device holds, or null.
typedef Catalog = ({Manifest manifest, String hash})? Function(String name, Version version);

class Resolution {
  final Map<String, Version> versions;
  final Map<String, String> hashes;
  const Resolution(this.versions, this.hashes);
}

/// Resolves [requires].  With [pinned] (a program's package map), a package it pins
/// is taken at its pinned version and hash, and a requirement of a newer
/// version than pinned is an error: a person's UI package cannot raise the
/// version of a logic package that everyone in the contract shares.
Resolution resolve(List<Requirement> requires, Catalog catalog, {PackageMap? pinned}) {
  final best = <String, Version>{};
  final visited = <String>{};
  final queue = <Requirement>[...requires];
  final why = <String, String>{};
  while (queue.isNotEmpty) {
    final r = queue.removeAt(0);
    final key = '${r.name}@${r.min}';
    if (!visited.add(key)) continue;
    final pin = pinned?[r.name];
    if (pin != null) {
      if (r.min > pin.version) {
        throw ResolveError(
          '${r.name} >= ${r.min} is required (${why[key] ?? 'directly'}), '
          'but the program pins ${pin.version}',
        );
      }
      best[r.name] = pin.version;
      continue;
    }
    final entry = catalog(r.name, r.min);
    if (entry == null) {
      throw ResolveError(
        '${r.name} ${r.min} is required (${why[key] ?? 'directly'}) '
        'and not held; ask the friend who sent it',
      );
    }
    if (entry.manifest.name != r.name || entry.manifest.version != r.min) {
      throw ResolveError('catalog gave ${entry.manifest.name}@${entry.manifest.version} for $key');
    }
    final cur = best[r.name];
    if (cur == null || r.min > cur) best[r.name] = r.min;
    for (final d in entry.manifest.requires) {
      why.putIfAbsent('${d.name}@${d.min}', () => 'by $key');
      queue.add(d);
    }
  }
  final hashes = <String, String>{};
  for (final e in best.entries) {
    final pin = pinned?[e.key];
    if (pin != null) {
      hashes[e.key] = pin.hash;
      continue;
    }
    final entry = catalog(e.key, e.value);
    if (entry == null) throw ResolveError('${e.key} ${e.value} is not held');
    hashes[e.key] = entry.hash;
  }
  return Resolution(best, hashes);
}

/// The package map of a program that requires [requires] of logic packages, for the
/// core [core].  Only logic packages may be in it.
PackageMap packageMapFor(String core, List<Requirement> requires, Catalog catalog) {
  final r = resolve(requires, catalog);
  final pins = <Pin>[];
  for (final name in r.versions.keys) {
    final m = catalog(name, r.versions[name]!)!.manifest;
    if (m.kind != PackageKind.logic) {
      throw ResolveError('$name is a ${m.kind.name} package; a program\'s package map holds logic packages only');
    }
    pins.add(Pin(name, r.versions[name]!, r.hashes[name]!));
  }
  return PackageMap(core, pins);
}
