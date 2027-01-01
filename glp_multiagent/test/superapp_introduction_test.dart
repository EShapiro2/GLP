/// An introduction (Knowledge:3) of two persons whose phones have no session
/// with each other yet, on the real entry, three phones in one process
/// (helpers/superapp_phone.dart, helpers/air.dart).
///
/// alice is a friend of bob and of carol, who never met.  She introduces
/// them, and each says yes.  Each phone declares the other's key to the layer
/// at its person's yes, so the two layers find each other only after it; on
/// phones this took seconds, and neither person was told that they know the
/// other (Dan Bachar, 2026-12-29, on GLP pull request 275).  Once the session
/// is made, the operating system of the smaller key and that of the larger
/// adopt the channel between them, the peer attested (GSA paper, Appendix
/// "The Operating System", "The channel to a person one knows"), and each
/// person is told known(K), whichever comes first, the consents or the
/// session.
///
/// Two introduced on different networks have no session until each has the
/// other's public address.  Each signs at its commit a permission for the
/// other at its rendezvous server, and its own public address, and the
/// introducer passes both on; each then punches towards the other's address
/// and presents the permission (Rendezvous:4; issue 397 of
/// udi-shapiro/Grassroots-Audit).
library;

import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/superapp_host.dart';
import 'package:glp_multiagent/ui_runtime/term.dart';

import 'helpers/air.dart';
import 'helpers/superapp_phone.dart';
import 'programs_dir.dart';

void main() {
  final programs = programsDir();

  /// The persons [a] and [b] meet in an open place and befriend, and both
  /// close the place.
  Future<void> befriended(SuperAppPhone a, SuperAppPhone b) async {
    for (final p in [a, b]) {
      p.request(const GAtom('open_place'));
    }
    await a.until(() => a.nearbyCard(b.key) != null);
    await b.until(() => b.nearbyCard(a.key) != null);
    a.befriend(b.key);
    await b.until(() => b.card() != null);
    b.yes();
    await a.until(() => a.notices().contains('connected(${b.key})'));
    await b.until(() => b.notices().contains('connected(${a.key})'));
    for (final p in [a, b]) {
      p.request(const GAtom('close_place'));
      await p.host.idle;
    }
  }

  /// alice, a friend of bob and of carol, has introduced them, and each has
  /// the card of the introduction; [attested] is what the air attests.
  /// [services] and [addresses], by name, are what each phone is given.
  Future<(Air, SuperAppPhone, SuperAppPhone, SuperAppPhone)> introduced(
      {List<Service> services = const [],
      Map<String, String> addresses = const {}}) async {
    final air = Air(sessionsByRecognition: true);
    final phones = <SuperAppPhone>[];
    addTearDown(() {
      for (final p in phones) {
        p.host.dispose();
      }
    });
    for (final name in ['alice', 'bob', 'carol']) {
      phones.add(await SuperAppPhone.start(name, air, programs,
          services: services, publicAddress: addresses[name]));
    }
    final [alice, bob, carol] = phones;
    await befriended(alice, bob);
    await befriended(alice, carol);
    expect(bob.net.isPeerReachable(carol.net.keyPair.pub), isFalse,
        reason: 'bob and carol have not met');
    await alice.until(() => alice.introductionCard() != null);
    alice.introduce();
    await bob.until(() => bob.introCard() != null);
    await carol.until(() => carol.introCard() != null);
    return (air, alice, bob, carol);
  }

  Future<void> bothKnow(SuperAppPhone a, SuperAppPhone b) async {
    await a.until(() => a.notices().contains('known(${b.key})'));
    await b.until(() => b.notices().contains('known(${a.key})'));
    expect(a.errors, isEmpty);
    expect(b.errors, isEmpty);
  }

  test('both say yes before their phones have a session: once the session is '
      'made, each is told that they know the other', () async {
    final (air, alice, bob, carol) = await introduced();
    air.held = true;
    bob.yesIntro();
    carol.yesIntro();
    // Every consent has crossed, and each side has committed.
    for (var i = 0; i < 20; i++) {
      for (final p in [alice, bob, carol]) {
        await p.host.idle;
      }
      await Future<void>.delayed(const Duration(milliseconds: 50));
    }
    expect(bob.notices(), isNot(contains('known(${carol.key})')));
    air.release();
    await bothKnow(bob, carol);
  }, timeout: const Timeout(Duration(minutes: 2)));

  /// Until every phone is at rest, each message carried having been taken.
  Future<void> settled(List<SuperAppPhone> phones) async {
    for (var i = 0; i < 20; i++) {
      for (final p in phones) {
        await p.host.idle;
      }
      await Future<void>.delayed(const Duration(milliseconds: 50));
    }
  }

  const server =
      'bbae7bb3ed031576123a8f562060c4395ec78d06a6cc1e787c39df86bd53eabc';
  const services = [
    (kind: ServiceKind.rendezvous, key: server, address: '192.0.2.1:9516'),
  ];
  const addresses = {
    'alice': '192.0.2.10:1000',
    'bob': '198.51.100.20:2000',
    'carol': '203.0.113.30:3000',
  };

  test('introduced on different networks: each is given the other\'s public '
      'address by the introducer and punches towards it, and presents the '
      'other\'s permission to the rendezvous server', () async {
    final (air, alice, bob, carol) =
        await introduced(services: services, addresses: addresses);
    air.held = true;
    int presented(SuperAppPhone p) =>
        air.carried.where((c) => c == (p.key, server)).length;
    expect([presented(bob), presented(carol)], [0, 0]);
    bob.yesIntro();
    carol.yesIntro();
    await settled([alice, bob, carol]);
    expect(bob.net.addressesPut, contains('${carol.key} ${addresses['carol']}'));
    expect(carol.net.addressesPut, contains('${bob.key} ${addresses['bob']}'));
    expect(bob.net.punched, contains(addresses['carol']));
    expect(carol.net.punched, contains(addresses['bob']));
    // One Reach each: its message, and the signed term it carries, which goes
    // apart, being long.
    expect([presented(bob), presented(carol)], [2, 2]);
    air.release();
    await bothKnow(bob, carol);
  }, timeout: const Timeout(Duration(minutes: 2)));

  test('introduced on different networks with no public address known: each '
      'presents the other\'s permission', () async {
    final (air, alice, bob, carol) = await introduced(services: services);
    air.held = true;
    bob.yesIntro();
    carol.yesIntro();
    await settled([alice, bob, carol]);
    for (final p in [bob, carol]) {
      expect(p.net.punched, isEmpty);
      expect(air.carried, contains((p.key, server)));
    }
    air.release();
    await bothKnow(bob, carol);
  }, timeout: const Timeout(Duration(minutes: 2)));

  test('one says no: neither is given anything to reach the other by',
      () async {
    final (air, alice, bob, carol) =
        await introduced(services: services, addresses: addresses);
    air.held = true;
    bob.yesIntro();
    carol.noIntro();
    await settled([alice, bob, carol]);
    for (final p in [bob, carol]) {
      expect(p.net.punched, isEmpty);
      expect(air.carried, isNot(contains((p.key, server))));
    }
  }, timeout: const Timeout(Duration(minutes: 2)));

  test('their phones have a session as soon as both say yes: each is told that '
      'they know the other', () async {
    final (_, _, bob, carol) = await introduced();
    bob.yesIntro();
    carol.yesIntro();
    await bothKnow(bob, carol);
  }, timeout: const Timeout(Duration(minutes: 2)));
}
