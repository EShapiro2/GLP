/// The content-addressed store of packages on a device: each package file
/// under its hash, each release beside it.  Nothing here comes from a
/// registry: a package arrives from a friend, as a program does, and is
/// accepted when its hash is the one asked for.
library;

import 'dart:convert';
import 'dart:io';

import 'manifest.dart';
import 'package.dart';
import 'release.dart';

class StoreError implements Exception {
  final String message;
  StoreError(this.message);
  @override
  String toString() => 'StoreError: $message';
}

class PackageStore {
  final Directory root;
  PackageStore(this.root) {
    Directory('${root.path}/packages').createSync(recursive: true);
    Directory('${root.path}/releases').createSync(recursive: true);
  }

  File _file(String hash) => File('${root.path}/packages/$hash.gpkg');

  /// Adds [p]; returns its hash.
  String put(Package p) {
    final f = _file(p.hash);
    if (!f.existsSync()) f.writeAsBytesSync(p.bytes, flush: true);
    return p.hash;
  }

  /// Adds package bytes received from someone, if they hash to [expected].
  String receive(List<int> bytes, String expected) {
    final p = Package.read(bytes);
    if (p.hash != expected) throw StoreError('received ${p.hash}, asked for $expected');
    return put(p);
  }

  bool has(String hash) => _file(hash).existsSync();

  /// The package of [hash], read and checked again: a file changed on disk
  /// is refused, not used.
  Package get(String hash) {
    final f = _file(hash);
    if (!f.existsSync()) throw StoreError('no package $hash');
    final p = Package.read(f.readAsBytesSync());
    if (p.hash != hash) throw StoreError('package $hash changed on disk');
    return p;
  }

  /// Every package in the store.
  List<Package> all() => Directory('${root.path}/packages')
      .listSync()
      .whereType<File>()
      .where((f) => f.path.endsWith('.gpkg'))
      .map((f) => get(f.uri.pathSegments.last.replaceAll('.gpkg', '')))
      .toList();

  /// The store as a catalog for version resolution.  Where one name and
  /// version has two packages (two developers), the catalog refuses to
  /// choose: the person picks whose to keep.
  ({Manifest manifest, String hash})? catalog(String name, Version version) {
    final found = all()
        .where((p) => p.manifest.name == name && p.manifest.version == version)
        .toList();
    if (found.isEmpty) return null;
    if (found.length > 1) {
      throw StoreError('$name $version: ${found.length} different packages held');
    }
    return (manifest: found.single.manifest, hash: found.single.hash);
  }

  void addRelease(Release r) {
    if (!r.verifies(get(r.hash))) {
      throw StoreError('release of ${r.name}@${r.version} does not verify');
    }
    File(
      '${root.path}/releases/${r.hash}.${r.developer.substring(0, 16)}.json',
    ).writeAsStringSync(r.toCanonical());
  }

  /// Every release in the store whose signature verifies.
  List<Release> releases() => Directory('${root.path}/releases')
      .listSync()
      .whereType<File>()
      .where((f) => f.path.endsWith('.json'))
      .map((f) => Release.fromJson((jsonDecode(f.readAsStringSync()) as Map).cast()))
      .where((r) => has(r.hash) && r.verifies(get(r.hash)))
      .toList();
}
