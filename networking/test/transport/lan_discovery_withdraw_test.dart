import 'package:cryptography/cryptography.dart';
import 'package:flutter_test/flutter_test.dart';

import 'package:grassroots_networking/src/transport/lan_discovery_service.dart';
import 'package:grassroots_networking_core/src/models/identity.dart';

import '../helpers/fake_nsd.dart';

/// The instance's SRV record carries "the agent's LAN address and bound UDP
/// port" (GNA, LAN): a registration of a port the agent has left is
/// withdrawn.
///
/// Device run 10 (2026-12-19, p2-networking-acts step 6): Bob's UDP
/// transport was rebound three times, on ports 43603, 38621 and 57947, and
/// the stop of each of the first two came before Android had completed its
/// registration, which bonsoir_android drops.  The platform then completed
/// both and served them to the end of the run: Alice resolved Bob at the
/// ports he had left, and Bob's own later registrations of the same name were
/// renamed `(2)` and `(3)`.
void main() {
  TestWidgetsFlutterBinding.ensureInitialized();

  late GrassrootsIdentity identity;
  setUp(() async {
    identity = await GrassrootsIdentity.create(
      keyPair: await Ed25519().newKeyPair(),
    );
  });

  test(
      'a registration the platform completes after its stop is withdrawn '
      'then', timeout: Timeout.none, () async {
    final nsd = FakeNsd.install();

    // The transport is bound on 43603, and rebound on 38621 before the
    // platform has completed the registration of 43603.
    final first = LanDiscoveryService(identity: identity);
    await first.start(port: 43603);
    await first.stop();
    final second = LanDiscoveryService(identity: identity);
    addTearDown(second.stop);
    await second.start(port: 38621);
    final left = nsd.onPort(43603);
    expect(left.droppedStops, 1,
        reason: 'the stop came before the registration completed, and the '
            'platform drops such a stop');

    // The platform completes the registration it was asked for; the port has
    // been left, and the advertisement of it is withdrawn.
    expect(left.watched, isTrue,
        reason: 'the platform tells the completion of a registration only to '
            'a listener of its events; with none, a registration completed '
            'after its stop stays served');
    left.complete();
    await left.withdrawn;
    expect(nsd.served.map((r) => r.port), [38621]);
  });

  test('a registration stopped after it completed is withdrawn at once',
      timeout: Timeout.none, () async {
    final nsd = FakeNsd.install();
    final service = LanDiscoveryService(identity: identity);
    await service.start(port: 43603);
    final registration = nsd.onPort(43603);
    registration.complete();
    await service.stop();
    await registration.withdrawn;
    expect(registration.droppedStops, 0);
    expect(nsd.served, isEmpty);
  });
}
