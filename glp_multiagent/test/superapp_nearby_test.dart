/// The Grassroots App on the real entry, two and three phones in one process:
/// each phone a [SuperAppPhone], the app's own host (lib/superapp_host.dart),
/// its agent over a network in this process, and its person acting on the
/// constructs home draws, as on a phone.  Not the boot form: no person is
/// scripted in GLP; each agent starts from every agent's initial goal, and
/// the application's first act, `superapp(Me, [], [])`, no peer known and no
/// rendezvous server configured, starts superapp/5 (GSA
/// paper, Appendix "The Operating System", "Boot"; IGLP, Implementation
/// Notes, "Boot").
///
/// The network carries payloads between keys, and reports discovery as GNA's
/// layer does: an agent on a proximity underlay contacts another it does not
/// know only while the trust of that underlay is open at both (GNA, "Trust
/// levels": "Open: The agent completes the ANNOUNCE exchange and the Noise XX
/// handshake with any unknown contact"; "Closed: The agent answers only an IK
/// handshake from a known key"), and then each is told the other,
/// `onPeerDiscovered(pk)` on that underlay (GNA, Section "Proximity").  So the
/// phones meet only once both persons open the place, GPE:1, which the
/// operating system turns into `declare(trust(pan, open))` and
/// `declare(trust(lan, open))` (GSA paper, Appendix, "Nearby").
///
/// What each person does and sees, as nearby_boot.glp and nearby3_boot.glp
/// have it under :boot: at start each operating system declares both trusts
/// closed (GSA paper, Appendix, "Nearby": "At start the operating system
/// declares the trust of pan and of lan closed"); both open the place; each is
/// nearby the other and the operating system with the smaller key puts the
/// encounter, GPE:2, each consenting while the place is open; each declares
/// the other to the layer a known peer ("The operating system declares to the
/// layer, as a known peer, every person its person knows"); home shows each
/// the other, `nearby([K])`, with a card for them and the button befriend;
/// alice befriends bob, GSG:1, by picking befriend on his card, no key typed
/// ("the person befriends one by picking them there"), bob says yes on his
/// card, and both are told `connected(K)`.  With three, carol opens her place
/// after alice and bob are friends, and meets both.
library;

import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/ui_runtime/term.dart';

import 'helpers/air.dart';
import 'helpers/superapp_phone.dart';
import 'programs_dir.dart';

void main() {
  final programs = programsDir();
  final air = Air();
  final phones = <SuperAppPhone>[];

  Future<SuperAppPhone> phone(String name) async {
    final p = await SuperAppPhone.start(name, air, programs);
    phones.add(p);
    return p;
  }

  tearDownAll(() {
    for (final p in phones) {
      p.host.dispose();
    }
  });

  late SuperAppPhone alice, bob;

  test('two phones: the first act superapp(Me, [], []) starts the Grassroots '
      'App, and home is drawn with Open place, Close place, Invite by link and '
      'the opening of a link', () async {
    alice = await phone('alice');
    bob = await phone('bob');
    for (final p in [alice, bob]) {
      final w = formatTerm(p.form()!.widget);
      // No form takes a key typed: a person is known by an encounter, a link
      // or an introduction, and befriended by picking them in Nearby (GSA #2,
      // 2026-11-08 08:07 UTC, item 2).
      expect(w, isNot(contains('form(connect,')));
      // Invite by link (GRV's interface pragma Registration) a button, and
      // the opening of a link a form with the link's text (GDS's
      // implementation pragma Contact), and List, List unlisted and Unlist
      // (GDS's interface pragma Listing), and Acquaint, a person picked
      // (Knowledge:2's interface pragma, programs/gsc/Knowledge.txt).
      expect(
          w,
          endsWith('button(open_place), button(close_place), '
              "button(invite_link), form(open_link, [field('Link', text)]), "
              "form(list, [field('Email', text), field('Name', text)]), "
              "form(list_unlisted, [field('Email', text), field('Name', text)]), "
              "button(unlist), form(acquaint, [field('Person', peer)])]))"));
      await p.host.idle;
      expect(p.net.declared, ['pan closed', 'lan closed'],
          reason: 'both trusts are declared closed at start, and stay so '
              'until the place is opened');
    }
  }, timeout: const Timeout(Duration(minutes: 3)));

  test('both open the place (GPE:1): each meets the other (GPE:2) and home '
      'shows each the other nearby', () async {
    alice.request(const GAtom('open_place'));
    bob.request(const GAtom('open_place'));
    await alice.until(() => alice.notices().contains('nearby([${bob.key}])'));
    await bob.until(() => bob.notices().contains('nearby([${alice.key}])'));
    for (final p in [alice, bob]) {
      expect(p.net.declared,
          ['pan closed', 'lan closed', 'pan open', 'lan open']);
      expect(p.errors, isEmpty);
    }
    // Each knows the other now, and declared them a known peer.
    expect(alice.net.known, contains(bob.key));
    expect(bob.net.known, contains(alice.key));
  }, timeout: const Timeout(Duration(minutes: 3)));

  test('alice befriends bob (GSG:1) by picking him in Nearby, no key typed; '
      'bob says yes on his card, and both are told they are friends', () async {
    await alice.until(() => alice.nearbyCard(bob.key) != null);
    expect(formatTerm(alice.nearbyCard(bob.key)!.widget),
        "form(nearby, [field('Friend', shown), field('Befriend', button(befriend))])");
    alice.befriend(bob.key);
    await bob.until(() => bob.card() != null);
    bob.yes();
    await alice.until(() => alice.notices().contains('connected(${bob.key})'));
    await bob.until(() => bob.notices().contains('connected(${alice.key})'));
    expect(alice.errors, isEmpty);
    expect(bob.errors, isEmpty);
  }, timeout: const Timeout(Duration(minutes: 3)));

  test('a third phone: carol opens her place, and she, alice and bob each see '
      'the other two nearby', () async {
    final carol = await phone('carol');
    carol.request(const GAtom('open_place'));
    final both = ([alice.key, bob.key]..sort()).join(', ');
    await carol.until(() => carol.notices().contains('nearby([$both])'));
    final ac = ([alice.key, carol.key]..sort()).join(', ');
    final bc = ([bob.key, carol.key]..sort()).join(', ');
    // Home shows the persons nearby in the order of their keys (place.glp,
    // nearby(Ks)).
    await alice.until(() => alice.notices().contains('nearby([$bc])'));
    await bob.until(() => bob.notices().contains('nearby([$ac])'));
    expect(carol.errors, isEmpty);
  }, timeout: const Timeout(Duration(minutes: 3)));

  test('alice closes the place (GPE:1): the trust of both underlays is '
      'declared closed again', () async {
    alice.request(const GAtom('close_place'));
    await alice.host.idle;
    expect(alice.net.declared, [
      'pan closed', 'lan closed', 'pan open', 'lan open', 'pan closed',
      'lan closed'
    ]);
    expect(alice.errors, isEmpty);
  }, timeout: const Timeout(Duration(minutes: 3)));
}
