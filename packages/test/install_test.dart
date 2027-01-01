import 'package:glp_packages/glp_packages.dart';
import 'package:test/test.dart';

import 'helpers.dart';

/// A friend who sends other bytes than asked.
class LyingSource implements PackageSource {
  final PackageSource real;
  final List<int> bytes;
  LyingSource(this.real, this.bytes);
  @override
  List<int>? fetch(String hash) => bytes;
  @override
  List<Release> releasesOf(String hash) => real.releasesOf(hash);
}

void main() {
  final ttt = examplePackage('tictactoe');
  final map = PackageMap(PackageHost.coreVersion, [Pin('tictactoe', ttt.manifest.version, ttt.hash)]);
  final dev = Release.sign(ttt, seed(7));

  PackageStore friendWith() => tempStore()
    ..put(ttt)
    ..addRelease(dev);

  test('a program\'s package comes from the friend who offered it', () {
    final mine = tempStore();
    final r = installPackages(map, mine, StoreSource(friendWith()), {dev.developer});
    expect(r.complete, isTrue);
    expect(r.installed.single.name, 'tictactoe');
    expect(missingPackages(map, mine), isEmpty);
    expect(PackageHost(mine, map).call('tictactoe', 'empty', []), ['.........']);
    final again = installPackages(map, mine, StoreSource(friendWith()), {dev.developer});
    expect(again.present.single.name, 'tictactoe');
  });

  test('a package by a developer the person does not trust is refused', () {
    final mine = tempStore();
    final r = installPackages(map, mine, StoreSource(friendWith()), {'00' * 32});
    expect(r.complete, isFalse);
    expect(r.refused['tictactoe'], contains('trust'));
    expect(mine.has(ttt.hash), isFalse);
  });

  test('bytes that do not hash to the pin are refused', () {
    final mine = tempStore();
    final r = installPackages(
        map, mine, LyingSource(StoreSource(friendWith()), examplePackage('sinsq').bytes), {dev.developer});
    expect(r.refused['tictactoe'], contains('received'));
  });

  test('a program whose packages are not installed does not run', () {
    expect(() => PackageHost(tempStore(), map), throwsA(isA<PackageCallError>()));
  });
}
