/// Installing a program's packages, friend to friend, under the contract
/// Packages (programs/gce/packages): a person's app asks the friend who
/// offered a program for each package its package map pins and the device
/// lacks, keeps a package only when its bytes hash to the hash the map names,
/// and installs it only when a developer the person trusts signed its
/// release.  A program runs only once every package it pins is installed.
library;

import 'package.dart';
import 'package_map.dart';
import 'release.dart';
import 'store.dart';

/// Where packages come from: a friend's app, answering by hash.
abstract class PackageSource {
  /// The bytes the friend sends for [hash], or null where it has none.
  List<int>? fetch(String hash);

  /// The releases the friend holds of [hash].
  List<Release> releasesOf(String hash);
}

/// A friend's store as a source (in a run of one device, as in the tests).
class StoreSource implements PackageSource {
  final PackageStore store;
  StoreSource(this.store);
  @override
  List<int>? fetch(String hash) => store.has(hash) ? store.get(hash).bytes : null;
  @override
  List<Release> releasesOf(String hash) => store.releases().where((r) => r.hash == hash).toList();
}

class InstallReport {
  /// Installed now, already installed, and refused with the reason.
  final List<Pin> installed = [], present = [];
  final Map<String, String> refused = {};
  bool get complete => refused.isEmpty;
  @override
  String toString() => 'installed ${installed.map((p) => p.name).toList()}, '
      'present ${present.map((p) => p.name).toList()}, refused $refused';
}

/// Installs into [mine] every package [map] pins, from [friend], keeping only
/// those released by a developer in [trusted] (public keys, hex).
InstallReport installPackages(
    PackageMap map, PackageStore mine, PackageSource friend, Set<String> trusted) {
  final report = InstallReport();
  for (final pin in map.packages) {
    if (mine.has(pin.hash)) {
      report.present.add(pin);
      continue;
    }
    final bytes = friend.fetch(pin.hash);
    if (bytes == null) {
      report.refused[pin.name] = 'the friend has no package ${pin.hash}';
      continue;
    }
    final Package p;
    try {
      p = Package.read(bytes);
    } on PackageFormatError catch (e) {
      report.refused[pin.name] = e.message;
      continue;
    }
    if (p.hash != pin.hash) {
      report.refused[pin.name] = 'received ${p.hash}, the map names ${pin.hash}';
      continue;
    }
    if (p.manifest.name != pin.name || p.manifest.version != pin.version) {
      report.refused[pin.name] = 'package ${pin.hash} is ${p.id}, the map names ${pin.name}@${pin.version}';
      continue;
    }
    final good = friend
        .releasesOf(pin.hash)
        .where((r) => trusted.contains(r.developer) && r.verifies(p))
        .toList();
    if (good.isEmpty) {
      report.refused[pin.name] = 'no release of ${p.id} by a developer you trust';
      continue;
    }
    mine.put(p);
    mine.addRelease(good.first);
    report.installed.add(pin);
  }
  return report;
}

/// The packages of [map] missing from [store]; a program runs only where
/// there are none.
List<Pin> missingPackages(PackageMap map, PackageStore store) =>
    map.packages.where((p) => !store.has(p.hash)).toList();
