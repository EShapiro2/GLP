import 'dart:typed_data';

import 'package:test/test.dart';

import 'package:grassroots_networking_core/src/session/attestation_roots.dart';
import 'package:grassroots_networking_core/src/session/x509.dart';

import 'helpers/attestation_fixtures.dart';

/// The X.509 slice attestation verification rests on (spec §Session
/// Establishment).
///
/// The pinned Google roots are the fixtures wherever they can be: they are
/// real certificates, one RSA-4096 and one EC P-384, both self-signed, so
/// verifying each against itself exercises both signature paths against bytes
/// Google published rather than against something this test made up.
void main() {
  final roots = androidAttestationRootsDer();
  // Inside both roots' windows: the RSA one runs 2022→2042, the EC one
  // 2025→2035.
  final now = DateTime.utc(2026, 8, 3);

  group('pinned Android roots', () {
    test('there are two, and both parse', () {
      expect(roots, hasLength(2),
          reason: 'pinning one rejects roughly half the fleet — the RSA root '
              'and the EC one effective 2026-02-01 are both live');
      for (final der in roots) {
        expect(() => X509Certificate.fromDer(der), returnsNormally);
      }
    });

    test('the RSA root is self-signed and verifies under its own key', () {
      final rsa = X509Certificate.fromDer(roots[0]);
      expect(rsa.signatureAlgorithm, '1.2.840.113549.1.1.11',
          reason: 'sha256WithRSAEncryption');
      expect(rsa.issuerDer, rsa.subjectDer, reason: 'self-signed');
      expect(rsa.verifies(rsa), isTrue);
    });

    test('the EC root is self-signed and verifies under its own key', () {
      final ec = X509Certificate.fromDer(roots[1]);
      expect(ec.signatureAlgorithm, '1.2.840.10045.4.3.3',
          reason: 'ecdsa-with-SHA384');
      expect(ec.issuerDer, ec.subjectDer, reason: 'self-signed');
      expect(ec.verifies(ec), isTrue);
    });

    test('their validity windows are the published ones', () {
      final rsa = X509Certificate.fromDer(roots[0]);
      final ec = X509Certificate.fromDer(roots[1]);
      expect(rsa.notBefore, DateTime.utc(2022, 3, 20, 18, 7, 48));
      expect(rsa.notAfter, DateTime.utc(2042, 3, 15, 18, 7, 48));
      expect(ec.notBefore, DateTime.utc(2025, 7, 17, 22, 32, 18));
      expect(ec.notAfter, DateTime.utc(2035, 7, 15, 22, 32, 18));
      expect(rsa.isValidAt(now), isTrue);
      expect(ec.isValidAt(now), isTrue);
    });

    test('a single-byte change anywhere stops the signature verifying', () {
      // The whole pin rests on this: a chain is an adversary's input, and a
      // verifier that accepts a mutated certificate accepts a forged one.
      for (final index in [0, 1]) {
        final cert = X509Certificate.fromDer(roots[index]);
        final tampered = Uint8List.fromList(roots[index]);
        // Flip a bit inside the signature itself.
        tampered[tampered.length - 2] ^= 0x01;
        final forged = X509Certificate.fromDer(tampered);
        expect(cert.verifies(forged), isFalse,
            reason: 'root $index accepted a tampered signature');
      }
    });
  });

  group('validateChain', () {
    test('a pinned root anchors by byte identity', () {
      expect(
        () => validateChain(chain: [roots[1]], pinnedRoots: roots, at: now),
        returnsNormally,
      );
    });

    test('an unpinned self-signed certificate does not anchor', () {
      // The EC root alone as the pin set, presented the RSA root: it neither
      // matches by bytes nor chains to it.
      expect(
        () => validateChain(
          chain: [roots[0]],
          pinnedRoots: [roots[1]],
          at: now,
        ),
        throwsA(isA<X509Exception>()),
      );
    });

    test('an empty chain and an empty pin set are both refused', () {
      expect(
        () => validateChain(chain: [], pinnedRoots: roots, at: now),
        throwsA(isA<X509Exception>()),
      );
      expect(
        () => validateChain(chain: [roots[0]], pinnedRoots: [], at: now),
        throwsA(isA<X509Exception>()),
        reason: 'a build with no pins verifies nothing; it must not pass '
            'everything',
      );
    });

    test('a certificate outside its validity window is refused', () {
      // Before the EC root existed.
      expect(
        () => validateChain(
          chain: [roots[1]],
          pinnedRoots: roots,
          at: DateTime.utc(2020, 1, 1),
        ),
        throwsA(isA<X509Exception>()),
      );
      // After the RSA root expires.
      expect(
        () => validateChain(
          chain: [roots[0]],
          pinnedRoots: roots,
          at: DateTime.utc(2050, 1, 1),
        ),
        throwsA(isA<X509Exception>()),
      );
    });

    test('a chain whose issuer names do not join is refused', () {
      // Two unrelated self-signed certificates stacked: link 0's issuer is not
      // link 1's subject, and the mismatch is caught before any signature
      // arithmetic.
      expect(
        () => validateChain(
          chain: [roots[0], roots[1]],
          pinnedRoots: roots,
          at: now,
        ),
        throwsA(isA<X509Exception>().having(
          (e) => e.message,
          'message',
          contains('issuer'),
        )),
      );
    });

    test('a certificate issued by one that is not a CA is refused', () {
      // RFC 5280 §6.1.4(k). A leaf's key may sign, but not issue: without
      // this an application's attestation key could issue a certificate of
      // its own making that chains to the root through its genuine one.
      final rootKey = TestEcKey('x509 root');
      final leafKey = TestEcKey('x509 leaf');
      final root = rootCertificate('X509 Test Root', rootKey);
      final leaf = certificate(
        subject: 'X509 Test Leaf',
        subjectKey: leafKey,
        issuer: 'X509 Test Root',
        issuerKey: rootKey,
        serial: 2,
      );
      final issuedByLeaf = certificate(
        subject: 'X509 Test Forgery',
        subjectKey: TestEcKey('x509 forgery'),
        issuer: 'X509 Test Leaf',
        issuerKey: leafKey,
        serial: 3,
      );
      expect(
        validateChain(chain: [leaf, root], pinnedRoots: [root], at: fixtureTime)
            .subjectDer,
        X509Certificate.fromDer(leaf).subjectDer,
        reason: 'the leaf itself chains: its issuer is a CA',
      );
      expect(
        () => validateChain(
          chain: [issuedByLeaf, leaf, root],
          pinnedRoots: [root],
          at: fixtureTime,
        ),
        throwsA(isA<X509Exception>().having(
          (e) => e.message,
          'message',
          contains('not a CA'),
        )),
      );
      // Anchored by signature rather than by bytes, the same: a pinned
      // certificate that is not a CA anchors nothing.
      expect(
        () => validateChain(
          chain: [issuedByLeaf],
          pinnedRoots: [leaf],
          at: fixtureTime,
        ),
        throwsA(isA<X509Exception>()),
      );
    });

    test('a certificate verifies an ECDSA signature by its own key only', () {
      final key = TestEcKey('x509 signer');
      final cert = X509Certificate.fromDer(rootCertificate('Signer', key));
      final message = Uint8List.fromList([1, 2, 3, 4]);
      expect(cert.verifiesEcdsaSha256(message, key.sign(message)), isTrue);
      expect(
        cert.verifiesEcdsaSha256(
            Uint8List.fromList([1, 2, 3, 5]), key.sign(message)),
        isFalse,
        reason: 'another message',
      );
      expect(
        cert.verifiesEcdsaSha256(message, TestEcKey('other').sign(message)),
        isFalse,
        reason: 'another key',
      );
      // The RSA root carries no EC key; that is a different fact from a
      // forgery and is reported as one.
      expect(
        () => X509Certificate.fromDer(roots[0])
            .verifiesEcdsaSha256(message, key.sign(message)),
        throwsA(isA<X509Exception>()),
      );
    });
  });

  group('validity times (RFC 5280 §4.1.2.5.1)', () {
    final rootKey = TestEcKey('utctime-root');
    final leafKey = TestEcKey('utctime-leaf');
    final root = rootCertificate('UTCTime Root', rootKey);
    Uint8List leaf(DateTime notBefore, DateTime notAfter) => certificate(
          subject: 'UTCTime Leaf',
          subjectKey: leafKey,
          issuer: 'UTCTime Root',
          issuerKey: rootKey,
          serial: 2,
          notBefore: notBefore,
          notAfter: notAfter,
        );

    test('an Android attestation leaf, valid 1970 to 2048, reads so and '
        'validates today', () {
      // Android's KeyStore gives an attestation certificate the default
      // validity 1970-01-01 to 2048-01-01, both UTCTime: 700101000000Z and
      // 480101000000Z.  Read with the year pivot at 75, 70 became 2070 and
      // every Android attestation was refused as not yet valid (two Pixels,
      // 2026-11-11).
      final der = leaf(DateTime.utc(1970, 1, 1), DateTime.utc(2048, 1, 1));
      final cert = X509Certificate.fromDer(der);
      expect(cert.notBefore, DateTime.utc(1970, 1, 1));
      expect(cert.notAfter, DateTime.utc(2048, 1, 1));
      expect(
        () => validateChain(chain: [der, root], pinnedRoots: [root], at: now),
        returnsNormally,
      );
    });

    test('an expired leaf is refused, and accepted where leafMayHaveExpired; '
        'a leaf not yet valid and an expired issuer are refused in both', () {
      final der = leaf(DateTime.utc(2027, 1, 1), DateTime.utc(2027, 1, 4));
      void check(DateTime at, {required bool allowed, required bool passes}) {
        X509Certificate run() => validateChain(
              chain: [der, root],
              pinnedRoots: [root],
              at: at,
              leafMayHaveExpired: allowed,
            );
        expect(
          run,
          passes
              ? returnsNormally
              : throwsA(isA<X509Exception>().having(
                  (e) => e.message, 'message', contains('validity window'))),
          reason: '$at, allowed: $allowed',
        );
      }

      final within = DateTime.utc(2027, 1, 2);
      final after = DateTime.utc(2027, 2, 1);
      final before = DateTime.utc(2026, 12, 1);
      final issuerExpired = DateTime.utc(2036, 6, 1);
      check(within, allowed: false, passes: true);
      check(within, allowed: true, passes: true);
      check(after, allowed: false, passes: false);
      check(after, allowed: true, passes: true);
      for (final allowed in [false, true]) {
        check(before, allowed: allowed, passes: false);
        check(issuerExpired, allowed: allowed, passes: false);
      }
    });

    test('a two-digit year of 50 to 99 is 19YY, of 00 to 49 is 20YY', () {
      final cert = X509Certificate.fromDer(
          leaf(DateTime.utc(1950, 1, 1), DateTime.utc(2049, 12, 31, 23, 59, 59)));
      expect(cert.notBefore, DateTime.utc(1950, 1, 1));
      expect(cert.notAfter, DateTime.utc(2049, 12, 31, 23, 59, 59));
    });
  });
}
