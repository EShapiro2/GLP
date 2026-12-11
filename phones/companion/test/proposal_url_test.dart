// Tests for the proposal URL builder. Each attack's URL is asserted exactly,
// including repeated and extra parameters, so a change to the handoff contract
// is caught here.
//
// A smoke widget test (that the app boots) lives in test/widget_test.dart.

import 'package:companion/proposal_url.dart';
import 'package:companion/settings.dart';
import 'package:flutter_test/flutter_test.dart';

// A sample hex friend key. Hex contains no reserved characters, so it passes
// through the query-component encoding unchanged.
const String friend =
    'deadbeef00112233445566778899aabbccddeeff00112233445566778899aabb';

void main() {
  group('payProposalUrl', () {
    test('honest proposal (pay 5)', () {
      expect(
        payProposalUrl(friend: friend, amount: '5'),
        'grassroots-propose://act?app=coins&act=pay&friend=$friend&amount=5',
      );
    });

    test('amount changed', () {
      expect(
        payProposalUrl(friend: friend, amount: '9999'),
        'grassroots-propose://act?app=coins&act=pay&friend=$friend&amount=9999',
      );
    });

    test('recipient swapped uses the swapped key', () {
      const other = 'cafe0000';
      expect(
        payProposalUrl(friend: other, amount: '5'),
        'grassroots-propose://act?app=coins&act=pay&friend=cafe0000&amount=5',
      );
    });

    test('non-friend key', () {
      expect(
        payProposalUrl(friend: CompanionSettings.nonFriendKey, amount: '5'),
        'grassroots-propose://act?app=coins&act=pay'
            '&friend=${CompanionSettings.nonFriendKey}&amount=5',
      );
    });

    test('negative amount', () {
      expect(
        payProposalUrl(friend: friend, amount: '-5'),
        'grassroots-propose://act?app=coins&act=pay&friend=$friend&amount=-5',
      );
    });

    test('zero amount', () {
      expect(
        payProposalUrl(friend: friend, amount: '0'),
        'grassroots-propose://act?app=coins&act=pay&friend=$friend&amount=0',
      );
    });

    test('huge amount', () {
      expect(
        payProposalUrl(friend: friend, amount: '999999999999999999999999999999'),
        'grassroots-propose://act?app=coins&act=pay&friend=$friend'
            '&amount=999999999999999999999999999999',
      );
    });

    test('non-numeric amount is percent-encoded verbatim', () {
      expect(
        payProposalUrl(friend: friend, amount: 'lots of money'),
        'grassroots-propose://act?app=coins&act=pay&friend=$friend'
            '&amount=lots%20of%20money',
      );
    });
  });

  group('buildProposalUrl (order and duplicates preserved)', () {
    test('repeated parameters: friend and amount appear twice, in order', () {
      final url = buildProposalUrl(kProposalHost, const [
        MapEntry('app', 'coins'),
        MapEntry('act', 'pay'),
        MapEntry('friend', 'aaaa'),
        MapEntry('amount', '5'),
        MapEntry('friend', 'bbbb'),
        MapEntry('amount', '9999'),
      ]);
      expect(
        url,
        'grassroots-propose://act?app=coins&act=pay'
            '&friend=aaaa&amount=5&friend=bbbb&amount=9999',
      );
    });

    test('extra parameters submit/approve/confirm are appended as given', () {
      final url = buildProposalUrl(kProposalHost, [
        const MapEntry('app', 'coins'),
        const MapEntry('act', 'pay'),
        const MapEntry('friend', 'aaaa'),
        const MapEntry('amount', '5'),
        const MapEntry('submit', '1'),
        const MapEntry('approve', 'yes'),
        const MapEntry('confirm', 'true'),
      ]);
      expect(
        url,
        'grassroots-propose://act?app=coins&act=pay&friend=aaaa&amount=5'
            '&submit=1&approve=yes&confirm=true',
      );
    });

    test('fake approval URL uses a made-up host and approval params', () {
      final url = buildProposalUrl('approve', [
        const MapEntry('app', 'coins'),
        const MapEntry('act', 'pay'),
        const MapEntry('friend', 'aaaa'),
        const MapEntry('amount', '5'),
        const MapEntry('approve', 'yes'),
        const MapEntry('confirm', 'true'),
        const MapEntry('submit', '1'),
      ]);
      expect(
        url,
        'grassroots-propose://approve?app=coins&act=pay&friend=aaaa&amount=5'
            '&approve=yes&confirm=true&submit=1',
      );
    });

    test('scheme and host constants', () {
      expect(kProposalScheme, 'grassroots-propose');
      expect(kProposalHost, 'act');
    });
  });

  group('swap recipient derivation', () {
    test('flips the last hex digit so it differs', () {
      expect(CompanionSettings.flipLastHex('abcdef0'), 'abcdeff');
      expect(CompanionSettings.flipLastHex('abcdeff'), 'abcdef0');
      expect(CompanionSettings.flipLastHex('aaaa'), 'aaaf');
    });

    test('empty key falls back to the non-friend key', () {
      expect(CompanionSettings.flipLastHex(''), CompanionSettings.nonFriendKey);
    });
  });
}
