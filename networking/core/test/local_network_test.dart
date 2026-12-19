import 'dart:io';

import 'package:grassroots_networking_core/src/store/app_state.dart';
import 'package:grassroots_networking_core/src/store/local_network_actions.dart';
import 'package:grassroots_networking_core/src/store/reducers.dart';
import 'package:grassroots_networking_core/src/transport/local_network.dart';
import 'package:test/test.dart';

LocalPrefix prefixOf(String address) =>
    localPrefixOf(InternetAddress(address));

void main() {
  group('localPrefixOf', () {
    test('masks an IPv4 address to its /24 network', () {
      final prefix = prefixOf('192.168.1.37');
      expect(prefix.prefixLength, kIPv4LocalPrefixLength);
      expect(prefix.network.address, '192.168.1.0');
      expect(prefix.toString(), '192.168.1.0/24');
    });

    test('masks an IPv6 address to its /64 network', () {
      final prefix = prefixOf('2001:db8:1:2:aaaa:bbbb:cccc:dddd');
      expect(prefix.prefixLength, kIPv6LocalPrefixLength);
      expect(prefix.network.address, '2001:db8:1:2::');
    });

    test('two addresses on one subnet yield the same prefix', () {
      expect(prefixOf('10.0.5.1'), prefixOf('10.0.5.254'));
    });

    test('two addresses on different subnets yield different prefixes', () {
      expect(prefixOf('10.0.5.1'), isNot(prefixOf('10.0.6.1')));
    });
  });

  group('LocalPrefix.contains', () {
    test('holds for an address inside the prefix', () {
      expect(prefixOf('192.168.1.37').contains(InternetAddress('192.168.1.9')),
          isTrue);
    });

    test('fails for an address outside the prefix', () {
      expect(prefixOf('192.168.1.37').contains(InternetAddress('192.168.2.9')),
          isFalse);
    });

    test('fails across address families', () {
      expect(prefixOf('192.168.1.37').contains(InternetAddress('::1')), isFalse);
      expect(prefixOf('2001:db8::1').contains(InternetAddress('192.168.1.1')),
          isFalse);
    });

    test('holds for an IPv6 address in the same /64', () {
      final prefix = prefixOf('2001:db8:1:2:aaaa::1');
      expect(prefix.contains(InternetAddress('2001:db8:1:2:ffff::9')), isTrue);
      expect(prefix.contains(InternetAddress('2001:db8:1:3::9')), isFalse);
    });
  });

  group('localNetworkFromPrefixes', () {
    test('no prefixes yields no fingerprint', () {
      final network = localNetworkFromPrefixes(const []);
      expect(network.networkId, isNull);
      expect(network.prefixes, isEmpty);
      expect(network, LocalNetwork.none);
    });

    test('the fingerprint is stable for the same prefixes', () {
      final a = localNetworkFromPrefixes([prefixOf('192.168.1.5')]);
      final b = localNetworkFromPrefixes([prefixOf('192.168.1.200')]);
      expect(a.networkId, isNotNull);
      expect(a.networkId, b.networkId);
    });

    test('the fingerprint does not depend on enumeration order', () {
      final a = localNetworkFromPrefixes(
          [prefixOf('192.168.1.5'), prefixOf('10.0.0.5')]);
      final b = localNetworkFromPrefixes(
          [prefixOf('10.0.0.5'), prefixOf('192.168.1.5')]);
      expect(a.networkId, b.networkId);
    });

    test('a different local network yields a different fingerprint', () {
      final home = localNetworkFromPrefixes([prefixOf('192.168.1.5')]);
      final office = localNetworkFromPrefixes([prefixOf('10.11.12.5')]);
      expect(home.networkId, isNot(office.networkId));
    });

    test('duplicate prefixes collapse', () {
      final once = localNetworkFromPrefixes([prefixOf('192.168.1.5')]);
      final twice = localNetworkFromPrefixes(
          [prefixOf('192.168.1.5'), prefixOf('192.168.1.6')]);
      expect(twice.prefixes.length, 1);
      expect(twice.networkId, once.networkId);
    });

    // Dan, 2026-12-20 ("say wifi off if it is"; device run 10, p2-lan-loss
    // steps 2 and 3): an agent whose interfaces hold only loopback and
    // link-local addresses is attached to no local network, so its
    // fingerprint is null (GNA ip.tex, Local Network Identity: null "when it
    // is attached to none or no constituent is readable"); the prefixes stay,
    // so a link-local or loopback peer is still LAN contact.
    test('loopback and link-local prefixes alone yield no fingerprint, and '
        'stay local prefixes', () {
      final network = localNetworkFromPrefixes([
        prefixOf('127.0.0.1'),
        prefixOf('::1'),
        prefixOf('169.254.12.34'),
        prefixOf('fe80::1c2:3ff:fe44:5566'),
      ]);
      expect(network.networkId, isNull);
      expect(network.prefixes, hasLength(4));
      expect(network.containsAddress(InternetAddress('127.0.0.1')), isTrue);
      expect(network.containsAddress(InternetAddress('::1')), isTrue);
      expect(network.containsAddress(InternetAddress('169.254.12.99')), isTrue);
      expect(network.containsAddress(InternetAddress('fe80::99')), isTrue);
    });

    test('loopback and link-local prefixes do not enter the fingerprint', () {
      final wifi = localNetworkFromPrefixes([prefixOf('192.168.1.5')]);
      final wifiAndMore = localNetworkFromPrefixes([
        prefixOf('192.168.1.5'),
        prefixOf('127.0.0.1'),
        prefixOf('::1'),
        prefixOf('169.254.12.34'),
        prefixOf('fe80::1c2:3ff:fe44:5566'),
      ]);
      expect(wifiAndMore.networkId, isNotNull);
      expect(wifiAndMore.networkId, wifi.networkId);
      expect(wifiAndMore.prefixes, hasLength(5));
    });

    test('containsAddress ranges over every prefix', () {
      final network = localNetworkFromPrefixes(
          [prefixOf('192.168.1.5'), prefixOf('10.0.0.5')]);
      expect(network.containsAddress(InternetAddress('192.168.1.99')), isTrue);
      expect(network.containsAddress(InternetAddress('10.0.0.99')), isTrue);
      expect(network.containsAddress(InternetAddress('172.16.0.1')), isFalse);
    });
  });

  group('readLocalNetwork', () {
    test('reads the machine\'s interfaces without throwing', () async {
      final network = await readLocalNetwork();
      // Every machine has a loopback interface, and loopback is a local
      // prefix, so the read yields at least one prefix.  The fingerprint is
      // of the prefixes other than loopback and link-local (Dan,
      // 2026-12-20), so it is not null on a machine attached to a local
      // network, as the machines this suite runs on are.  Until 2026-12-20
      // this comment read: "Every machine has a loopback interface, and
      // loopback is a local prefix, so the read yields a fingerprint and at
      // least one prefix."
      expect(network.prefixes, isNotEmpty);
      expect(network.networkId, isNotNull);
      expect(network.networkId, hasLength(32));
    });

    // GNA 582ef60, Implementation Notes: "Loopback and link-local addresses
    // are included, the device itself and a self-assigned network being
    // local, so two agents on one machine are LAN contact to each other".
    // Until 582ef60 the appendix read "Loopback is excluded", and this test
    // was 'excludes loopback'.
    test('includes loopback', () async {
      final network = await readLocalNetwork();
      expect(network.containsAddress(InternetAddress('127.0.0.1')), isTrue);
    });
  });

  group('local-network slice', () {
    test('starts empty', () {
      expect(AppState.initial.localNetwork.networkId, isNull);
      expect(AppState.initial.localNetwork.prefixes, isEmpty);
    });

    test('a change action records the new network', () {
      final network = localNetworkFromPrefixes([prefixOf('192.168.1.5')]);
      final next =
          appReducer(AppState.initial, LocalNetworkChangedAction(network));
      expect(next.localNetwork.network, network);
      expect(next.localNetwork.networkId, network.networkId);
    });

    test('the local network is independent of the public address', () {
      final network = localNetworkFromPrefixes([prefixOf('192.168.1.5')]);
      final next =
          appReducer(AppState.initial, LocalNetworkChangedAction(network));
      expect(next.transports, AppState.initial.transports);
      expect(next.transports.publicAddress, isNull);
    });
  });
}
