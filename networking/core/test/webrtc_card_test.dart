import 'dart:convert';
import 'dart:io';

import 'package:grassroots_networking_core/grassroots_networking_core.dart';
import 'package:test/test.dart';

String fixture(String name) =>
    File('test/fixtures/webrtc/$name').readAsStringSync();

const chromeCandidates = [
  'candidate:3940035427 1 udp 2113937151 541f1d09-19a4-4c54-afa2-082d7ef26afa.local 54531 typ host generation 0 network-cost 999',
  'candidate:1709861069 1 udp 2113939711 d0633ae4-856f-46ca-9ea2-7bb5639d50cb.local 61359 typ host generation 0 network-cost 999',
];

const dartCandidates = [
  'candidate:1276beea599b434970d3a91e9 1 udp 2130706431 2001:db8::1 59753 typ host',
  'candidate:cbabd8f93d0ce3ec6ed28662f 1 udp 2130706431 2001:db8::2 64479 typ host',
  'candidate:e77238c0c79c1814ff8cdd894 1 udp 2130706431 192.0.2.1 52303 typ host',
];

const chromeFingerprint =
    '34:F4:62:A9:65:9E:2E:02:CD:F7:C8:84:7A:D9:48:1B:A4:3E:C0:01:E3:92:12:F6:F4:5E:5E:48:00:DD:C7:0F';

/// A valid card as a JSON map, for tests that break one field.
Map<String, Object?> validMap() => {
      'u': 'rJ5J',
      'p': 'UofXMDsf8cOpMoGyPEWsZ90x',
      'a': 'sha-256',
      'f': chromeFingerprint,
      'c': [chromeCandidates.first],
    };

/// A host candidate, distinct for each [i].
String hostCandidate(int i) =>
    'candidate:$i 1 udp 2130706431 192.0.2.1 ${50000 + i} typ host';

/// A host candidate of exactly [length] characters, distinct for each [i].
String candidateOfLength(int length, [int i = 0]) {
  final base = '${hostCandidate(i)} ufrag ';
  return base + 'a' * (length - base.length);
}

void expectRejected(Map<String, Object?> map) {
  expect(() => WebRtcCard.decode(jsonEncode(map)),
      throwsA(isA<FormatException>()));
}

void main() {
  late String chromeOffer;
  late String dartOffer;

  setUp(() {
    chromeOffer = fixture('chrome_offer.sdp');
    dartOffer = fixture('webrtc_dart_offer.sdp');
  });

  group('cut', () {
    test('takes the fields of the Chrome offer', () {
      final card = WebRtcCard.cut(chromeOffer);
      expect(card.ufrag, 'rJ5J');
      expect(card.pwd, 'UofXMDsf8cOpMoGyPEWsZ90x');
      expect(card.fingerprintAlgorithm, 'sha-256');
      expect(card.fingerprint, chromeFingerprint);
      expect(card.candidates, chromeCandidates);
    });

    test('takes the fields of the webrtc_dart offer', () {
      final card = WebRtcCard.cut(dartOffer);
      expect(card.ufrag, '2344');
      expect(card.pwd, '502a094b6f77dc8253dbab');
      expect(card.fingerprintAlgorithm, 'sha-256');
      expect(card.fingerprint,
          '01:8D:F9:1B:BA:EB:AC:80:99:EF:2A:70:B5:DD:D6:B9:D8:3C:2A:76:01:CE:80:36:BF:D4:79:AB:28:3A:C2:9E');
      expect(card.candidates, dartCandidates);
    });

    test('throws without a fingerprint', () {
      final sdp =
          chromeOffer.replaceAll(RegExp(r'a=fingerprint:[^\r\n]*\r\n'), '');
      expect(sdp, isNot(contains('a=fingerprint')));
      expect(() => WebRtcCard.cut(sdp), throwsA(isA<FormatException>()));
    });

    test('throws without an ice-ufrag', () {
      final sdp =
          chromeOffer.replaceAll(RegExp(r'a=ice-ufrag:[^\r\n]*\r\n'), '');
      expect(() => WebRtcCard.cut(sdp), throwsA(isA<FormatException>()));
    });

    test('throws without an ice-pwd', () {
      final sdp = chromeOffer.replaceAll(RegExp(r'a=ice-pwd:[^\r\n]*\r\n'), '');
      expect(() => WebRtcCard.cut(sdp), throwsA(isA<FormatException>()));
    });

    test('throws without candidates', () {
      final sdp =
          chromeOffer.replaceAll(RegExp(r'a=candidate:[^\r\n]*\r\n'), '');
      expect(sdp, isNot(contains('a=candidate')));
      expect(() => WebRtcCard.cut(sdp), throwsA(isA<FormatException>()));
    });

    test(
        'throws on more than 32 candidates, a relay candidate, or a card '
        'longer than 4096 characters as text', () {
      String offerWith(List<String> candidates) => [
            chromeOffer.trimRight(),
            for (final c in candidates) 'a=$c',
            '',
          ].join('\r\n');
      // The Chrome offer's own two, and as many again.
      expect(WebRtcCard.cut(offerWith([
        for (var i = 0; i < 30; i++) hostCandidate(i),
      ])).candidates, hasLength(32));
      expect(
          () => WebRtcCard.cut(offerWith([
                for (var i = 0; i < 31; i++) hostCandidate(i),
              ])),
          throwsA(isA<FormatException>()));
      expect(
          () => WebRtcCard.cut(offerWith(
              ['candidate:1 1 udp 41885439 198.51.100.7 3478 typ relay'])),
          throwsA(isA<FormatException>()));
      // 20 candidates of 250 characters: each within its bound, the card
      // not.
      final long = [for (var i = 0; i < 20; i++) candidateOfLength(250, i)];
      expect(jsonEncode(long).length, greaterThan(4096));
      expect(() => WebRtcCard.cut(offerWith(long)),
          throwsA(isA<FormatException>()));
    });

    test('throws on a fingerprint that is not hex pairs', () {
      final sdp =
          chromeOffer.replaceFirst(chromeFingerprint, 'not a fingerprint');
      expect(() => WebRtcCard.cut(sdp), throwsA(isA<FormatException>()));
    });
  });

  group('encode and decode', () {
    for (final entry in {
      'Chrome': () => fixture('chrome_offer.sdp'),
      'webrtc_dart': () => fixture('webrtc_dart_offer.sdp'),
    }.entries) {
      test('round-trip of the ${entry.key} card', () {
        final card = WebRtcCard.cut(entry.value());
        expect(WebRtcCard.decode(card.encode()), card);
        expect(WebRtcCard.decode(card.encode()).hashCode, card.hashCode);
      });
    }

    test('encode is the five keys and nothing else', () {
      final card = WebRtcCard.cut(chromeOffer);
      expect(jsonDecode(card.encode()), {
        'u': 'rJ5J',
        'p': 'UofXMDsf8cOpMoGyPEWsZ90x',
        'a': 'sha-256',
        'f': chromeFingerprint,
        'c': chromeCandidates,
      });
    });

    test('decode accepts the valid map', () {
      expect(WebRtcCard.decode(jsonEncode(validMap())).ufrag, 'rJ5J');
    });

    test('rejects text that is not a card', () {
      expect(() => WebRtcCard.decode(''), throwsA(isA<FormatException>()));
      expect(() => WebRtcCard.decode('{}'), throwsA(isA<FormatException>()));
      expect(() => WebRtcCard.decode('[]'), throwsA(isA<FormatException>()));
      expect(
          () => WebRtcCard.decode('not json'), throwsA(isA<FormatException>()));
    });

    test('rejects a card without "f"', () {
      expectRejected(validMap()..remove('f'));
    });

    test('rejects an extra key', () {
      expectRejected(validMap()..['x'] = 'y');
    });

    test('rejects a "c" that is not a list of strings', () {
      expectRejected(validMap()..['c'] = 'candidate:1');
      expectRejected(validMap()..['c'] = [1]);
      expectRejected(validMap()..['c'] = [null]);
    });

    test('rejects an empty "c"', () {
      expectRejected(validMap()..['c'] = <String>[]);
    });

    test('rejects a non-string field', () {
      expectRejected(validMap()..['u'] = 5);
    });

    test('rejects a candidate with a line break', () {
      expectRejected(validMap()
        ..['c'] = ['candidate:1 1 udp 1 1.2.3.4 5 typ host\r\na=setup:active']);
      expectRejected(validMap()..['c'] = ['candidate:1\n']);
      expectRejected(validMap()..['c'] = ['candidate:1\r']);
    });

    test('rejects a candidate with another control or non-ASCII character', () {
      expectRejected(validMap()..['c'] = ['candidate:1\u0000']);
      expectRejected(validMap()..['c'] = ['candidate:1\u0085a=x']);
      expectRejected(validMap()..['c'] = ['candidate:1 a=x']);
      expectRejected(validMap()..['c'] = ['candidate:1é']);
    });

    test('rejects a candidate not starting with "candidate:"', () {
      expectRejected(
          validMap()..['c'] = ['a=candidate:1 1 udp 1 1.2.3.4 5 typ host']);
      expectRejected(validMap()..['c'] = ['setup:active']);
      expectRejected(validMap()..['c'] = ['']);
    });

    test('rejects a ufrag or pwd with a space or a newline', () {
      for (final bad in ['a b', 'a\nb', 'a\r\nb', 'ab ', '']) {
        expectRejected(validMap()..['u'] = bad);
        expectRejected(validMap()..['p'] = bad);
      }
    });

    test('rejects a ufrag or pwd outside the ICE character set', () {
      for (final bad in ['a:b', 'a=b', 'a-b', 'aé', 'a\u0000']) {
        expectRejected(validMap()..['u'] = bad);
        expectRejected(validMap()..['p'] = bad);
      }
    });

    test('rejects an algorithm outside letters, digits and hyphen', () {
      for (final bad in ['', 'sha 256', 'sha-256\n', 'sha_256', 'sha-256:x']) {
        expectRejected(validMap()..['a'] = bad);
      }
    });

    test('rejects a fingerprint that is not hex pairs joined by colons', () {
      for (final bad in [
        '',
        'zz:11',
        '1:22',
        '111:22',
        '11:22:',
        ':11:22',
        '11 22',
        '11:22\n',
        '11:22\r\na=setup:active',
        '11-22',
      ]) {
        expectRejected(validMap()..['f'] = bad);
      }
    });

    test('accepts 32 candidates and rejects 33', () {
      final c32 = [for (var i = 0; i < 32; i++) hostCandidate(i)];
      expect(WebRtcCard.decode(jsonEncode(validMap()..['c'] = c32)).candidates,
          c32);
      expectRejected(validMap()..['c'] = [...c32, hostCandidate(32)]);
    });

    test('accepts a candidate of 256 characters and rejects one of 257', () {
      final c256 = candidateOfLength(256);
      expect(c256.length, 256);
      expect(
          WebRtcCard.decode(jsonEncode(validMap()..['c'] = [c256])).candidates,
          [c256]);
      expectRejected(validMap()..['c'] = [candidateOfLength(257)]);
    });

    test(
        'rejects text longer than 4096 characters before parsing it, a card '
        'within it being accepted', () {
      final card = jsonEncode(validMap());
      // Trailing white space is JSON, and leaves the card as it is.
      final at4096 = card.padRight(4096);
      expect(WebRtcCard.decode(at4096), WebRtcCard.decode(card));
      expect(() => WebRtcCard.decode(card.padRight(4097)),
          throwsA(isA<FormatException>()));
    });

    test('rejects a relay candidate', () {
      for (final relay in [
        'candidate:1 1 udp 41885439 198.51.100.7 3478 typ relay',
        'candidate:1 1 udp 41885439 198.51.100.7 3478 typ relay raddr '
            '192.0.2.1 rport 50000',
      ]) {
        expectRejected(validMap()..['c'] = [relay]);
      }
      const srflx = 'candidate:1 1 udp 1694498815 198.51.100.7 3478 typ srflx '
          'raddr 192.0.2.1 rport 50000';
      expect(
          WebRtcCard.decode(jsonEncode(validMap()..['c'] = [srflx])).candidates,
          [srflx]);
    });
  });

  group('answerSdp', () {
    test('for a DTLS-client remote is the card as an answer', () {
      final card = WebRtcCard.cut(dartOffer);
      final answer =
          card.answerSdp(localOfferSdp: chromeOffer, remoteIsDtlsClient: true);
      expect(answer, contains('a=setup:active\r\n'));
      expect(answer, isNot(contains('a=setup:passive')));
      expect(answer, contains('a=ice-ufrag:2344\r\n'));
      expect(answer, contains('a=ice-pwd:502a094b6f77dc8253dbab\r\n'));
      expect(
          answer,
          contains('a=fingerprint:sha-256 '
              '01:8D:F9:1B:BA:EB:AC:80:99:EF:2A:70:B5:DD:D6:B9:D8:3C:2A:76:01:CE:80:36:BF:D4:79:AB:28:3A:C2:9E\r\n'));
      expect(answer, contains('a=mid:0\r\n'));
      expect(answer, contains('a=group:BUNDLE 0\r\n'));
      expect('a=candidate:'.allMatches(answer).length, dartCandidates.length);
      for (final c in dartCandidates) {
        expect(answer, contains('a=$c\r\n'));
      }
      expect(answer, endsWith('a=end-of-candidates\r\n'));
    });

    test('for a remote that is not the DTLS client says passive', () {
      final card = WebRtcCard.cut(dartOffer);
      final answer =
          card.answerSdp(localOfferSdp: chromeOffer, remoteIsDtlsClient: false);
      expect(answer, contains('a=setup:passive\r\n'));
      expect(answer, isNot(contains('a=setup:active')));
    });

    test('takes the mid from the local offer', () {
      final card = WebRtcCard.cut(dartOffer);
      final offer = chromeOffer
          .replaceFirst('a=mid:0', 'a=mid:data7')
          .replaceFirst('BUNDLE 0', 'BUNDLE data7');
      final answer =
          card.answerSdp(localOfferSdp: offer, remoteIsDtlsClient: true);
      expect(answer, contains('a=mid:data7\r\n'));
      expect(answer, contains('a=group:BUNDLE data7\r\n'));
    });

    test('throws when the local offer has no mid', () {
      final card = WebRtcCard.cut(dartOffer);
      final offer = chromeOffer.replaceAll(RegExp(r'a=mid:[^\r\n]*\r\n'), '');
      expect(
          () => card.answerSdp(localOfferSdp: offer, remoteIsDtlsClient: true),
          throwsA(isA<FormatException>()));
    });

    test('every line ends in CRLF', () {
      final answer = WebRtcCard.cut(chromeOffer)
          .answerSdp(localOfferSdp: chromeOffer, remoteIsDtlsClient: true);
      expect(answer, endsWith('\r\n'));
      expect(answer.replaceAll('\r\n', ''), isNot(contains('\n')));
      expect(answer.replaceAll('\r\n', ''), isNot(contains('\r')));
    });
  });
}
