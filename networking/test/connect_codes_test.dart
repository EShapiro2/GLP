import 'package:flutter_test/flutter_test.dart';
import 'package:grassroots_networking/connect_codes.dart';

/// The demo application's connection codes (lib/connect_codes.dart): what
/// one side writes, the other reads back, and anything else is no code.
void main() {
  final key = 'ab' * 32;
  final server = '${'cd' * 32}@136.108.40.104:9516';

  test('a browser\'s first code, its key and server, reads back', () {
    final read =
        ConnectCode.decode(ConnectCode(key: key, rendezvous: server).encode());
    expect(read?.key, key);
    expect(read?.rendezvous, server);
    expect(read?.card, isNull);
    expect(read?.rendezvousServer, ('cd' * 32, '136.108.40.104:9516'));
  });

  test('a code with a card reads back, surrounding white space ignored', () {
    const card = '{"u":"x","p":"y","a":"sha-256","f":"AA","c":["candidate:1"]}';
    final read = ConnectCode.decode(
        '  ${ConnectCode(key: key, card: card).encode()}\n');
    expect(read?.key, key);
    expect(read?.card, card);
    expect(read?.rendezvous, isNull);
  });

  test('text that is no code reads as none', () {
    for (final text in [
      '',
      'hello',
      '{"k":"$key"}',
      'gna1:not json',
      'gna1:[]',
      'gna1:{"k":"short"}',
      'gna1:{"k":"${'AB' * 32}"}',
      'gna1:{"k":"$key","r":"no-at-sign"}',
      'gna1:{"k":"$key","c":7}',
    ]) {
      expect(ConnectCode.decode(text), isNull, reason: text);
    }
  });
}
