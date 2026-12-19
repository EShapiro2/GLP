import 'dart:async';

import 'package:cryptography/cryptography.dart';
import 'package:flutter_test/flutter_test.dart';

import 'package:grassroots_networking/src/transport/lan_discovery_service.dart';
import 'package:grassroots_networking_core/src/models/identity.dart';

import '../helpers/fake_nsd.dart';

/// A browsed instance yields "the agent's LAN address and bound UDP port"
/// its SRV record carries (GNA, LAN), for as long as the agent browses.
///
/// Device run 11 (2026-12-19, p4-vouched-browser, Bob's third Wi-Fi return):
/// Alice's layer never again resolved an instance of Bob's, for 18 minutes.
/// - At 22:08:53.411 it asked to resolve Bob's `65f4d22d518ac435` on 52625,
///   which the platform had lost at 22:08:53.401.  A resolution of a name no
///   longer served waits until the name is served again, and
///   bonsoir_android resolves one instance at a time for the process, so
///   the next resolution waited 5 minutes 40 s, until 22:14:33.999.
/// - At 22:14:34.014 it asked to resolve `65f4d22d518ac435 (2)`, lost at
///   22:14:34.002; that resolution never returned, and Bob's later instances,
///   `2671a92720518d99` at 22:15:01 and `191cf67cd9e97d31` at 22:30:01, both
///   at the port he held, 38335, were found and never resolved.
/// - Bob's `65f4d22d518ac435 (3)`, resolved at 53237 in the cycle before,
///   moved to 38335 at 22:14:33.789, which the platform told only as an
///   update of the instance, and the layer dropped updates.
void main() {
  TestWidgetsFlutterBinding.ensureInitialized();

  late GrassrootsIdentity alice;
  late GrassrootsIdentity bob;
  setUp(() async {
    alice = await GrassrootsIdentity.create(
      keyPair: await Ed25519().newKeyPair(),
    );
    bob = await GrassrootsIdentity.create(
      keyPair: await Ed25519().newKeyPair(),
    );
  });

  const bobHost = '192.150.0.244';

  /// Alice's discovery service on the fake platform, started, and what it
  /// reports.
  Future<(LanDiscoveryService, Reports)> browsingService(FakeNsd nsd) async {
    final service = LanDiscoveryService(identity: alice);
    final reports = Reports();
    service.onInstanceResolved = reports.add;
    addTearDown(service.stop);
    await service.start(port: 36208);
    await nsd.browsing;
    return (service, reports);
  }

  /// Alice's discovery service on the fake platform, browsing: every
  /// instance it reports, in order, and the report of a token at an address
  /// to wait on.
  Future<Reports> browsing(FakeNsd nsd) async =>
      (await browsingService(nsd)).$2;

  test(
      'a resolution that waits on an instance lost before it started does '
      'not hold up the resolution of the next instance',
      timeout: Timeout.none, () async {
    final nsd = FakeNsd.install();
    final reports = await browsing(nsd);
    final nextSlot = GrassrootsIdentity.deriveLanTokenForSlot(
        bob.publicKey, GrassrootsIdentity.currentBleSlot() + 1);

    // Bob's registration of the port he has left, withdrawn as it completes:
    // the layer's resolution of it starts after the platform has lost it.
    nsd.serveLostAsResolved(bob.lanToken, bobHost, 52625);
    await nsd.resolutionAsked(bob.lanToken);

    // Bob's next slot's instance, at the port he holds.
    nsd.serve(nextSlot, bobHost, 38335);
    await reports.of(nextSlot, '$bobHost:38335');
    expect(reports.told, [(nextSlot, '$bobHost:38335')]);
  });

  test(
      'an instance lost after its resolution returned leaves browsing as it '
      'is', timeout: Timeout.none, () async {
    final nsd = FakeNsd.install();
    final reports = await browsing(nsd);

    nsd.serve(bob.lanToken, bobHost, 53237);
    await reports.of(bob.lanToken, '$bobHost:53237');
    nsd.withdraw(bob.lanToken);
    // The next instance is reported after the loss, on the same events.
    nsd.serve('${bob.lanToken} (2)', bobHost, 38335);
    await reports.of(bob.lanToken, '$bobHost:38335');

    expect(reports.told, [
      (bob.lanToken, '$bobHost:53237'),
      (bob.lanToken, '$bobHost:38335'),
    ]);
    expect(nsd.browsersStarted, 1,
        reason: 'a lost instance whose resolution returned holds up nothing');
  });

  test(
      'an instance that keeps its name and moves to another port is '
      'reported at the port it moved to', timeout: Timeout.none, () async {
    final nsd = FakeNsd.install();
    final reports = await browsing(nsd);

    final renamed = '${bob.lanToken} (3)';
    nsd.serve(renamed, bobHost, 53237);
    await reports.of(bob.lanToken, '$bobHost:53237');

    // Bob returns and his `(3)` moves to 38335; the platform tells the move
    // as an update, then loses the instance when the record of 53237
    // expires (22:14:33.789 and 22:14:33.792).
    nsd.move(renamed, 38335);
    nsd.withdraw(renamed);
    // An instance reported after them, on the same events.
    final other = GrassrootsIdentity.deriveLanTokenForSlot(
        bob.publicKey, GrassrootsIdentity.currentBleSlot() + 1);
    nsd.serve(other, bobHost, 38335);
    await reports.of(other, '$bobHost:38335');

    expect(reports.told, [
      (bob.lanToken, '$bobHost:53237'),
      (bob.lanToken, '$bobHost:38335'),
      (other, '$bobHost:38335'),
    ]);
  });

  // Fix round 1 (review I1): Android tells an update of a resolved instance
  // at once, with the address just resolved, and one when the instance's TXT
  // record is read.
  test(
      'an instance is reported once for its resolution and the updates the '
      'platform tells with it', timeout: Timeout.none, () async {
    final nsd = FakeNsd.install();
    final reports = await browsing(nsd);
    final other = GrassrootsIdentity.deriveLanTokenForSlot(
        bob.publicKey, GrassrootsIdentity.currentBleSlot() + 1);

    nsd.serve(bob.lanToken, bobHost, 53237);
    await reports.of(bob.lanToken, '$bobHost:53237');
    // An instance reported after them, on the same events.
    nsd.serve(other, bobHost, 38335);
    await reports.of(other, '$bobHost:38335');

    expect(reports.told, [
      (bob.lanToken, '$bobHost:53237'),
      (other, '$bobHost:38335'),
    ]);
  });

  // Fix round 1 (review M2): a browser that ends with none after it leaves
  // browsing off only until the next heartbeat.
  test(
      'browsing the platform fails to start is started again by '
      'ensureBrowsing, which the heartbeat calls', timeout: Timeout.none,
      () async {
    final nsd = FakeNsd.install()..failBrowserStarts(1);
    final (service, reports) = await browsingService(nsd);
    await service.debugBrowsingOff();

    await service.ensureBrowsing();
    nsd.serve(bob.lanToken, bobHost, 38335);
    await reports.of(bob.lanToken, '$bobHost:38335');
    expect(nsd.browsersStarted, 2);
  });

  test(
      'a restart of browsing the platform fails to start is started again by '
      'ensureBrowsing', timeout: Timeout.none, () async {
    final nsd = FakeNsd.install();
    final (service, reports) = await browsingService(nsd);
    final nextSlot = GrassrootsIdentity.deriveLanTokenForSlot(
        bob.publicKey, GrassrootsIdentity.currentBleSlot() + 1);

    // The restart that the lost instance's resolution calls for fails.
    nsd.failBrowserStarts(1);
    nsd.serveLostAsResolved(bob.lanToken, bobHost, 52625);
    await nsd.resolutionAsked(bob.lanToken);
    await service.debugBrowsingOff();

    await service.ensureBrowsing();
    nsd.serve(nextSlot, bobHost, 38335);
    await reports.of(nextSlot, '$bobHost:38335');
    expect(reports.told, [(nextSlot, '$bobHost:38335')]);
    expect(nsd.browsersStarted, 3);
  });
}

/// The instances a discovery service reports, in order, and a wait on the
/// report of a token at an address.
class Reports {
  final List<(String, String)> told = [];
  final Map<(String, String), Completer<void>> _waits = {};

  void add(String token, String address) {
    told.add((token, address));
    final wait = _waits.putIfAbsent((token, address), Completer<void>.new);
    if (!wait.isCompleted) wait.complete();
  }

  /// Completes once [token] is reported at [address].
  Future<void> of(String token, String address) =>
      _waits.putIfAbsent((token, address), Completer<void>.new).future;
}
