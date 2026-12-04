import 'package:grassroots_networking_core/grassroots_networking_core.dart';
import 'package:test/test.dart';

/// The test of a WebRTC connection's selected pair for the LAN (GNA, Section
/// "Browsers", and the implementation notes: the pair joins the two sides'
/// own addresses on one local network).
void main() {
  WebRtcSelectedPair pair(String local, String remote, String? address) =>
      WebRtcSelectedPair(
          localType: local, remoteType: remote, remoteAddress: address);
  bool browser(WebRtcSelectedPair p) =>
      isLanWebRtcPair(p, isLocal: isLocalNetworkAddress);

  test('a .local name, or a host address withheld for one, is the LAN\'s', () {
    expect(browser(pair('host', 'host', 'a1b2c3d4-0000.local')), isTrue);
    expect(browser(pair('host', 'host', 'A1B2.LOCAL')), isTrue);
    // Chrome withholds the address it learned by a .local name.
    expect(browser(pair('host', 'host', null)), isTrue);
    // A peer-reflexive candidate with no address says nothing.
    expect(browser(pair('host', 'prflx', null)), isFalse);
  }, timeout: Timeout.none);

  test('a host or peer-reflexive candidate at a local address is the LAN\'s',
      () {
    for (final address in [
      '192.168.1.20',
      '10.0.0.7',
      '172.16.4.4',
      '172.31.255.1',
      '169.254.9.9',
      '127.0.0.1',
      'fe80::1',
      'fd12:3456::1',
      '::1',
      '::ffff:192.168.1.20',
    ]) {
      expect(browser(pair('host', 'host', address)), isTrue, reason: address);
      expect(browser(pair('host', 'prflx', address)), isTrue, reason: address);
    }
  }, timeout: Timeout.none);

  test('a globally routable or reserved address is the WAN\'s, the safe '
      'direction', () {
    for (final address in [
      '8.8.8.8',
      '172.32.0.1',
      '100.64.0.1',
      '192.0.2.2',
      '2001:db8::1',
      '2a00:1450::1',
      'not an address',
    ]) {
      expect(browser(pair('host', 'host', address)), isFalse, reason: address);
    }
  }, timeout: Timeout.none);

  test('only this side\'s host candidate and the other\'s host or '
      'peer-reflexive one can be the LAN\'s', () {
    expect(browser(pair('srflx', 'host', '192.168.1.20')), isFalse);
    expect(browser(pair('prflx', 'host', '192.168.1.20')), isFalse);
    expect(browser(pair('host', 'srflx', '192.168.1.20')), isFalse);
    expect(browser(pair('host', 'relay', '192.168.1.20')), isFalse);
  }, timeout: Timeout.none);

  test('a profile that reads its prefixes decides an address by them', () {
    final onlyMine = IpAddress.tryParse('203.0.113.5')!;
    bool flutter(WebRtcSelectedPair p) =>
        isLanWebRtcPair(p, isLocal: (a) => a == onlyMine);
    expect(flutter(pair('host', 'host', '203.0.113.5')), isTrue);
    expect(flutter(pair('host', 'host', '192.168.1.20')), isFalse);
    expect(flutter(pair('host', 'host', 'x.local')), isTrue);
  }, timeout: Timeout.none);
}
