import 'package:test/test.dart';

import 'package:grassroots_networking_core/grassroots_networking_core.dart';

/// The address of an agent as GLP carries it: one `ip:port`, or one of each
/// IP family separated by a comma, the IPv6 one first.
void main() {
  const v6 = '[2001:db8::7]:4100';
  const v4 = '203.0.113.7:4200';

  test('one address of either family, or one of each, the IPv6 one first', () {
    for (final (text, canonical, addresses) in [
      (v6, v6, [v6]),
      (v4, v4, [v4]),
      ('$v6,$v4', '$v6,$v4', [v6, v4]),
      ('$v4,$v6', '$v6,$v4', [v6, v4]),
    ]) {
      final parsed = PeerAddress.tryParse(text)!;
      expect(parsed.toAddressString(), canonical);
      expect([for (final a in parsed.addresses) a.toAddressString()],
          addresses);
      expect(parsed, PeerAddress.tryParse(canonical));
      expect(parsed.hashCode, PeerAddress.tryParse(canonical).hashCode);
    }
  });

  test('two of one family, or anything unparseable among them, is none', () {
    for (final text in [
      '',
      ',',
      '$v4,',
      ',$v6',
      '$v6, $v4',
      '$v4,203.0.113.8:4200',
      '$v6,[2001:db8::8]:4100',
      '$v6,$v4,$v4',
      'nonsense',
      '$v4,nonsense',
    ]) {
      expect(PeerAddress.tryParse(text), isNull, reason: "'$text'");
    }
  });

  test('an address replaces the one of its own family alone', () {
    final both = PeerAddress.tryParse('$v6,$v4')!;
    final moved = parseAddressString('198.51.100.9:77')!;
    expect(both.withAddress(moved).toAddressString(), '$v6,198.51.100.9:77');
    expect(PeerAddress.of(moved).toAddressString(), '198.51.100.9:77');
    expect(PeerAddress.tryParse(v6)!.withAddress(moved).toAddressString(),
        '$v6,198.51.100.9:77');
    expect(both.ofFamily(IpAddressType.ipv4)!.toAddressString(), v4);
    expect(both.ofFamily(IpAddressType.ipv6)!.toAddressString(), v6);
    expect(PeerAddress.of(moved).ofFamily(IpAddressType.ipv6), isNull);
  });

  test('it is globally routable where one of its addresses is', () {
    expect(isGloballyRoutableAddress('[2a00::1]:1,192.168.1.2:1'), isTrue);
    expect(isGloballyRoutableAddress('[fd00::1]:1,8.8.8.8:1'), isTrue);
    expect(isGloballyRoutableAddress('[fd00::1]:1,192.168.1.2:1'), isFalse);
    expect(isGloballyRoutableAddress('8.8.8.8:1'), isTrue);
  });
}
