import 'dart:async';

import 'package:flutter/services.dart';
import 'package:flutter_test/flutter_test.dart';

import 'package:grassroots_networking/src/attestation/native_platform_attestation.dart';
import 'package:grassroots_networking_core/src/session/attestation_verifier.dart';
import 'package:grassroots_networking_core/src/session/platform_attestation.dart';

import '../../core/test/helpers/attestation_fixtures.dart';

/// The binding to the native producers (spec §Session Establishment), over a
/// mocked `grassroots/attestation` channel: what the producer replies is
/// framed into the attestation field the core's verifier reads, the
/// long-lived attestation is requested once, and a platform with no producer
/// is a platform with no attestation.
void main() {
  TestWidgetsFlutterBinding.ensureInitialized();

  final messenger =
      TestDefaultBinaryMessengerBinding.instance.defaultBinaryMessenger;
  final pk = Uint8List.fromList(List.generate(32, (i) => i));
  final digest = Uint8List.fromList(List.filled(32, 0x5d));

  late List<MethodCall> calls;

  void answer(Future<Object?>? Function(MethodCall call) handler) {
    messenger.setMockMethodCallHandler(platformAttestationChannel, (call) {
      calls.add(call);
      return handler(call);
    });
  }

  setUp(() => calls = []);
  tearDown(
      () => messenger.setMockMethodCallHandler(platformAttestationChannel, null));

  test('an iOS reply is framed as App Attest, its App ID beside the object',
      () async {
    answer((call) async => {
          'platform': 'ios',
          'appId': 'ABCDE12345.com.example.grassrootsNetworking',
          'attestationObject': Uint8List.fromList([0xa3, 1, 2]),
        });
    final bytes = await NativePlatformAttestation().attestationFor(pk);
    final content = decodePlatformAttestation(bytes!);
    expect(content, isA<AppAttestContent>());
    content as AppAttestContent;
    expect(content.appId, 'ABCDE12345.com.example.grassrootsNetworking');
    expect(content.attestationObject, [0xa3, 1, 2]);
    expect(calls.single.method, 'attest');
    expect(calls.single.arguments['identityPublicKey'], pk,
        reason: 'the challenge names the agent\'s identity key');
  });

  test('an Android reply is framed as the chain, leaf first', () async {
    answer((call) async => {
          'platform': 'android',
          'chain': [
            Uint8List.fromList([1]),
            Uint8List.fromList([2, 2]),
          ],
        });
    final bytes = await NativePlatformAttestation().attestationFor(pk);
    final content = decodePlatformAttestation(bytes!);
    expect((content as AndroidKeyAttestationContent).chain, [
      [1],
      [2, 2],
    ]);
  });

  test('a device that provides none replies null, and offers none', () async {
    answer((call) async => null);
    final binding = NativePlatformAttestation();
    expect(await binding.attestationFor(pk), isNull);
  });

  test('an embedding with no producer registered offers none', () async {
    // No handler: the channel throws MissingPluginException, which is a
    // platform with no attestation, not a failure.
    final binding = NativePlatformAttestation();
    expect(await binding.attestationFor(pk), isNull);
    expect(await binding.applicationVersion(), isNull);
    expect(
      await binding.signSessionDigest(identityPublicKey: pk, digest: digest),
      isNull,
    );
  });

  test('the long-lived attestation is requested once, however many sessions '
      'ask', () async {
    answer((call) async => {
          'platform': 'android',
          'chain': [Uint8List.fromList([9])],
        });
    final binding = NativePlatformAttestation();
    final results = await Future.wait([
      binding.attestationFor(pk),
      binding.attestationFor(pk),
      binding.attestationFor(pk),
    ]);
    expect(results.toSet().length, 1);
    expect(calls, hasLength(1));
    await binding.attestationFor(pk);
    expect(calls, hasLength(1));
  });

  test('a request that fails is not kept, so a later session asks again',
      () async {
    var attempt = 0;
    answer((call) async {
      attempt++;
      if (attempt == 1) {
        throw PlatformException(code: 'serverUnavailable');
      }
      return {
        'platform': 'android',
        'chain': [Uint8List.fromList([7])],
      };
    });
    final binding = NativePlatformAttestation();
    await expectLater(
        binding.attestationFor(pk), throwsA(isA<PlatformException>()));
    expect(await binding.attestationFor(pk), isNotNull);
    expect(calls, hasLength(2));
  });

  test('the per-session signature is asked of the key attested for the '
      'identity key, over the digest', () async {
    answer((call) async => Uint8List.fromList([0x30, 0x01]));
    final signature = await NativePlatformAttestation()
        .signSessionDigest(identityPublicKey: pk, digest: digest);
    expect(signature, [0x30, 0x01]);
    expect(calls.single.method, 'sign');
    expect(calls.single.arguments['identityPublicKey'], pk);
    expect(calls.single.arguments['digest'], digest);
  });

  test(
      "the version number is the running application's, asked of the "
      'producer, which it signs in each session (GNA §2.6)', () async {
    answer((call) async => 42);
    expect(await NativePlatformAttestation().applicationVersion(), 42);
    expect(calls.single.method, 'version');
    expect(calls.single.arguments, isNull,
        reason: 'the version number names no identity key');
  });

  test('a reply of any other shape is refused', () async {
    for (final reply in <Map<Object?, Object?>>[
      {'platform': 'windows'},
      {'platform': 'ios', 'appId': '', 'attestationObject': Uint8List(1)},
      {'platform': 'ios', 'appId': 'A.b'},
      {'platform': 'android', 'chain': <Object?>[]},
      {
        'platform': 'android',
        'chain': ['not bytes'],
      },
    ]) {
      expect(() => platformAttestationFromChannel(reply), throwsFormatException,
          reason: '$reply');
    }
  });

  test('verification is the core verifier\'s', () async {
    final binding = NativePlatformAttestation();
    expect(
      await binding.verify(
          evidence: null, handshakeHash: digest, peerIdentityKey: pk),
      isA<UnattestedPlatform>(),
    );
    expect(
      await binding.verify(
        evidence: AttestationEvidence(
          attestation: Uint8List.fromList([0x01, 0x00, 0x01, 0x41, 0x00]),
          version: 42,
          signature: Uint8List.fromList([0x00]),
        ),
        handshakeHash: digest,
        peerIdentityKey: pk,
      ),
      isA<InvalidAttestation>(),
    );
  });

  // An iPhone sends one attestation in every session, and every peer refuses
  // it once a certificate that issued it has expired.
  group('the renewal of an App Attest key', () {
    final expiry = DateTime.utc(2030, 3, 13);
    final old = AppAttestFixture(seed: 'old', intermediateNotAfter: expiry)
        .attestationObject(pk);
    final renewed = AppAttestFixture(
            seed: 'new', intermediateNotAfter: DateTime.utc(2035, 1, 1))
        .attestationObject(pk);

    Map<String, Object> reply(Uint8List object) => {
          'platform': 'ios',
          'appId': 'ABCDE12345.com.eshapiro.grassapp',
          'attestationObject': object,
        };

    // The producer: `renew` answers [next]; an adopted key is the one `attest`
    // answers with from the next `attest` on.
    late Completer<bool> settled;
    void produce(Future<Object?> Function() next) {
      var current = old;
      Uint8List? offered;
      settled = Completer<bool>();
      answer((call) async {
        switch (call.method) {
          case 'attest':
            return reply(current);
          case 'renew':
            final answer = await next();
            if (answer != null) offered = answer as Uint8List;
            return answer == null ? null : reply(offered!);
          case 'settleRenewal':
            final adopt = call.arguments['adopt'] as bool;
            if (adopt) current = offered!;
            settled.complete(adopt);
            return null;
        }
        throw StateError('unexpected ${call.method}');
      });
    }

    NativePlatformAttestation bindingAt(DateTime now) =>
        NativePlatformAttestation(now: () => now);

    Uint8List objectIn(Uint8List? attestation) =>
        (decodePlatformAttestation(attestation!) as AppAttestContent)
            .attestationObject;

    List<String> methods() => [for (final call in calls) call.method];

    test('is not asked for long before the issuer expires', () async {
      produce(() async => renewed);
      final binding = bindingAt(expiry
          .subtract(kAttestationRenewalPeriod + const Duration(days: 1)));
      expect(objectIn(await binding.attestationFor(pk)), old);
      await pumpEventQueue();
      expect(methods(), ['attest']);
    });

    test('is made beside the sessions in the period before the issuer '
        'expires, and the key in use stays until the next start', () async {
      produce(() async => renewed);
      final now = expiry
          .subtract(kAttestationRenewalPeriod - const Duration(days: 1));
      final binding = bindingAt(now);
      expect(objectIn(await binding.attestationFor(pk)), old);
      expect(await settled.future, isTrue);
      expect(objectIn(await binding.attestationFor(pk)), old,
          reason: 'signatures are by the key in use');
      expect(methods(), ['attest', 'renew', 'settleRenewal']);

      final nextStart = bindingAt(now);
      expect(objectIn(await nextStart.attestationFor(pk)), renewed);
      await pumpEventQueue();
      expect(methods(), ['attest', 'renew', 'settleRenewal', 'attest']);
    });

    test('drops a key whose issuer ends no later', () async {
      produce(() async => AppAttestFixture(
              seed: 'same issuer', intermediateNotAfter: expiry)
          .attestationObject(pk));
      final now = expiry.subtract(const Duration(days: 1));
      expect(objectIn(await bindingAt(now).attestationFor(pk)), old);
      expect(await settled.future, isFalse);
      expect(objectIn(await bindingAt(now).attestationFor(pk)), old);
    });

    test('that fails leaves the attestation in use, while its issuer is valid',
        () async {
      produce(() async => throw PlatformException(code: 'attestationFailed'));
      final binding = bindingAt(expiry.subtract(const Duration(days: 1)));
      expect(objectIn(await binding.attestationFor(pk)), old);
      await pumpEventQueue();
      expect(methods(), ['attest', 'renew']);
      expect(objectIn(await binding.attestationFor(pk)), old);
    });

    test('is waited for once the issuer has expired', () async {
      produce(() async => renewed);
      final binding = bindingAt(expiry.add(const Duration(seconds: 1)));
      expect(objectIn(await binding.attestationFor(pk)), renewed);
      expect(methods(), ['attest', 'renew', 'settleRenewal', 'attest']);
    });

    test('that fails once the issuer has expired offers no attestation, which '
        'peers would refuse, and a later session asks again', () async {
      var online = false;
      produce(() async => online
          ? renewed
          : throw PlatformException(code: 'attestationFailed'));
      final binding = bindingAt(expiry.add(const Duration(days: 1)));
      await expectLater(
          binding.attestationFor(pk), throwsA(isA<PlatformException>()));
      online = true;
      expect(objectIn(await binding.attestationFor(pk)), renewed);
    });

    test('that the producer has none of, once the issuer has expired, offers '
        'no attestation', () async {
      produce(() async => null);
      await expectLater(
          bindingAt(expiry.add(const Duration(days: 1))).attestationFor(pk),
          throwsStateError);
    });

    test('adopted before the issuer expires is gone over to at the expiry, '
        'where the application runs through it', () async {
      produce(() async => renewed);
      var now = expiry.subtract(const Duration(days: 1));
      final binding = NativePlatformAttestation(now: () => now);
      expect(objectIn(await binding.attestationFor(pk)), old);
      expect(await settled.future, isTrue);
      now = expiry;
      expect(objectIn(await binding.attestationFor(pk)), old,
          reason: 'peers accept it to the end of its validity');

      now = expiry.add(const Duration(seconds: 1));
      final sessions = await Future.wait(
          [binding.attestationFor(pk), binding.attestationFor(pk)]);
      expect(sessions.map(objectIn), everyElement(renewed));
      expect(objectIn(await binding.attestationFor(pk)), renewed);
      expect(methods(), ['attest', 'renew', 'settleRenewal', 'attest'],
          reason: 'the sessions share one request, and the new one is kept');
    });

    test('that brings no new key leaves an application that runs through the '
        'expiry with no attestation, not the old one, until one is to be had',
        () async {
      Uint8List? next;
      produce(() async => next);
      var now = expiry.subtract(const Duration(days: 1));
      final binding = NativePlatformAttestation(now: () => now);
      expect(objectIn(await binding.attestationFor(pk)), old);
      await pumpEventQueue();

      now = expiry.add(const Duration(seconds: 1));
      await expectLater(binding.attestationFor(pk), throwsStateError);
      await expectLater(binding.attestationFor(pk), throwsStateError);
      next = renewed;
      expect(objectIn(await binding.attestationFor(pk)), renewed);
    });
  });
}
