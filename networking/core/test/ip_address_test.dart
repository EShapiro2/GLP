import 'dart:io';
import 'dart:typed_data';

import 'package:test/test.dart';

import 'package:grassroots_networking_core/grassroots_networking_core.dart';

/// [IpAddress], the layer's pure-Dart IP address (plan 4 Task 2), parses and
/// writes what `dart:io`'s `InternetAddress` does, which is the oracle here,
/// on the VM where it runs.
void main() {
  const texts = [
    '1.2.3.4',
    '0.0.0.0',
    '255.255.255.255',
    '2001:db8::1',
    '2001:DB8::1',
    '::1',
    '::',
    '::ffff:1.2.3.4',
    '2001:db8:0:0:0:0:0:1',
    '2001:db8::1:0:0:1',
    '2001:db8:0:0:1:0:0:1',
    'fe80::1%1',
    '1:2:3:4:5:6:7:8',
    '1:0:0:2:0:0:0:3',
  ];
  const notAddresses = [
    '',
    '01.2.3.4',
    '1.2.3',
    '256.1.1.1',
    '1:2:3:4:5:6:7:8:9',
    ' 1.2.3.4',
    '1.2.3.4 ',
    '::ffff:01.2.3.4',
    'fe80::1%',
    '%eth0',
    'example.org',
  ];

  test('parses what InternetAddress parses, with its text, type and bytes', () {
    for (final text in texts) {
      final io = InternetAddress.tryParse(text)!;
      final ip = IpAddress.tryParse(text);
      expect(ip, isNotNull, reason: text);
      expect(ip!.address, io.address, reason: text);
      expect(ip.rawAddress, io.rawAddress, reason: text);
      expect(
          ip.type,
          io.type == InternetAddressType.IPv6
              ? IpAddressType.ipv6
              : IpAddressType.ipv4,
          reason: text);
    }
  }, timeout: Timeout.none);

  test('refuses what InternetAddress refuses', () {
    for (final text in notAddresses) {
      expect(InternetAddress.tryParse(text), isNull, reason: text);
      expect(IpAddress.tryParse(text), isNull, reason: text);
    }
  }, timeout: Timeout.none);

  test('writes raw bytes as InternetAddress.fromRawAddress does', () {
    for (final text in texts.where((t) => !t.contains('%'))) {
      final raw = InternetAddress(text).rawAddress;
      expect(IpAddress.fromRawAddress(raw).address,
          InternetAddress.fromRawAddress(raw).address,
          reason: text);
    }
    expect(() => IpAddress.fromRawAddress(Uint8List(5)), throwsArgumentError);
  }, timeout: Timeout.none);

  test('two addresses are equal when their bytes are', () {
    expect(
        IpAddress.tryParse('2001:DB8::1'), IpAddress.tryParse('2001:db8::1'));
    expect(IpAddress.tryParse('2001:db8::1').hashCode,
        IpAddress.tryParse('2001:db8:0:0:0:0:0:1').hashCode);
    expect(IpAddress.tryParse('1.2.3.4'),
        isNot(IpAddress.tryParse('::ffff:1.2.3.4')));
  }, timeout: Timeout.none);

  // Review of plan 4: a zone naming no interface of this host, which the VM
  // refuses to parse, crosses by its bytes instead of throwing.
  test('a zone this host has no interface for crosses by its bytes', () {
    const text = 'fe80::1%nosuchinterface0';
    expect(InternetAddress.tryParse(text), isNull);
    final ip = IpAddress.tryParse(text)!;
    final io = ip.toInternetAddress();
    expect(io.rawAddress, ip.rawAddress);
    expect(io.type, InternetAddressType.IPv6);
    expect(io.toIpAddress(), ip);
  }, timeout: Timeout.none);

  test('crosses to InternetAddress and back with its text and zone', () {
    for (final text in texts) {
      final ip = IpAddress.tryParse(text)!;
      final io = ip.toInternetAddress();
      expect(io.address, text);
      expect(io.toIpAddress().address, text);
      expect(io.toIpAddress(), ip);
      expect(ip.type.toInternetAddressType(), io.type);
    }
  }, timeout: Timeout.none);
}
