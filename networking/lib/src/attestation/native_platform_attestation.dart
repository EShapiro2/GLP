/// The platform half of the attestation exchange: the binding to the native
/// producer each platform has — App Attest on iOS, hardware key attestation
/// on Android.
///
/// GNA §2.6: "Once, the layer asks the platform to generate an attestation
/// key in its secure element and to attest it over a challenge naming the
/// agent's identity public key pk: App Attest on iOS, hardware key
/// attestation on Android.  For each session, the layer asks the platform to
/// sign with that key the digest H("glp attest" | pk | v | h), where v is the
/// application's version number and h is the final Noise handshake hash".
///
/// Production needs a secure element, and so a native channel; verification
/// is the core's ([AttestationVerifier]), the same on every platform and in
/// the headless profile. This class is the binding alone: what crosses the
/// channel is the identity key and the digest one way, and the platform's own
/// attestation and signature objects and the application's version number
/// the other.
///
/// THE CHANNEL, `grassroots/attestation`:
///
///  - `attest` `{identityPublicKey}` → null where this device provides no
///    attestation (an iOS simulator, a device without App Attest, an Android
///    key outside secure hardware); otherwise
///    `{platform: 'ios', appId, attestationObject}` or
///    `{platform: 'android', chain}`, the chain leaf first. The producer
///    generates the attestation key once, attests it over the identity key,
///    and keeps both: the attestation is long-lived.
///  - `renew` `{identityPublicKey}`, iOS alone → a new key's attestation over
///    the identity key, in `attest`'s shape, kept beside the one in use, which
///    goes on being sent and signed with; null where none is to be had, a
///    renewal of the last month having brought nothing better.
///  - `settleRenewal` `{identityPublicKey, adopt}`, iOS alone → null. The key
///    `renew` made takes the place of the one in use at the next `attest`, or
///    is dropped.
///  - `version` → the version number of the running application, which it
///    signs in each session's digest: on Android the version code, on iOS
///    the bundle version (`CFBundleVersion`), a whole number; null where it
///    is not one, and then this agent offers no attestation.
///  - `sign` `{identityPublicKey, digest}` → the platform's signature over the
///    digest by the key attested for that identity key: on iOS an App Attest
///    assertion with the digest as its clientDataHash, on Android a DER
///    `SHA256withECDSA` signature.
library;

import 'dart:async';

import 'package:flutter/foundation.dart';
import 'package:flutter/services.dart';

import 'package:grassroots_networking_core/src/session/app_attest.dart';
import 'package:grassroots_networking_core/src/session/attestation_verifier.dart';
import 'package:grassroots_networking_core/src/session/platform_attestation.dart';
import 'package:grassroots_networking_core/src/session/x509.dart';

/// The method channel the native producers answer on.
const MethodChannel platformAttestationChannel =
    MethodChannel('grassroots/attestation');

/// How long before a certificate that issued an iPhone's attestation expires
/// the iPhone makes a new key.  Attesting one needs Apple's server, so the
/// period leaves an iPhone that is seldom online many starts to do it in.
const Duration kAttestationRenewalPeriod = Duration(days: 180);

/// [PlatformAttestation] over the platform's native producer, verifying with
/// the core's [AttestationVerifier].
class NativePlatformAttestation implements PlatformAttestation {
  NativePlatformAttestation({
    MethodChannel channel = platformAttestationChannel,
    AttestationVerifier verifier = const AttestationVerifier(),
    DateTime Function() now = DateTime.now,
  })  : _channel = channel,
        _verifier = verifier,
        _now = now;

  final MethodChannel _channel;
  final AttestationVerifier _verifier;
  final DateTime Function() _now;

  /// The long-lived attestation per identity key, obtained once. Concurrent
  /// sessions at startup share one request rather than racing to generate a
  /// key each; a request that fails is forgotten, so a later session asks
  /// again, and so is an attestation past its [_validUntil].
  final Map<String, Future<Uint8List?>> _attestations = {};

  /// Until when the certificates that issued the attestation kept in
  /// [_attestations] are valid, for an iPhone's.  Every peer refuses it from
  /// then on, also where the application has run since before.
  final Map<String, DateTime> _validUntil = {};

  @override
  Future<Uint8List?> attestationFor(Uint8List identityPublicKey) {
    final key = _hex(identityPublicKey);
    final pending = _attestations[key];
    final validUntil = _validUntil[key];
    final expired = validUntil != null && _now().isAfter(validUntil);
    if (pending != null && !expired) return pending;
    _validUntil.remove(key);
    final request = _requestAttestation(identityPublicKey);
    _attestations[key] = request;
    unawaited(request.then<void>(
      (_) {},
      onError: (Object e) {
        debugPrint('[attest] The platform could not attest: $e');
        _attestations.remove(key);
      },
    ));
    return request;
  }

  Future<Uint8List?> _requestAttestation(Uint8List identityPublicKey) async {
    final PlatformAttestationContent? content;
    try {
      content = await _askProducer('attest', identityPublicKey);
    } on MissingPluginException {
      // No producer is registered in this embedding — a desktop build, or an
      // app that did not register one. That is a platform with no
      // attestation, which the peer reports as unattested.
      return null;
    }
    if (content == null) return null;
    if (content is! AppAttestContent) return encodePlatformAttestation(content);
    final offered = await _renewedWhereDue(identityPublicKey, content);
    final validUntil = _issuersValidUntil(offered);
    if (validUntil != null) _validUntil[_hex(identityPublicKey)] = validUntil;
    return encodePlatformAttestation(offered);
  }

  /// Until when the certificates that issued [content] are valid; null where
  /// it is not an iPhone's, or cannot be read.
  static DateTime? _issuersValidUntil(PlatformAttestationContent content) {
    if (content is! AppAttestContent) return null;
    try {
      return appAttestIssuersValidUntil(content.attestationObject);
    } on X509Exception catch (e) {
      debugPrint('[attest] Our attestation cannot be read: $e');
      return null;
    }
  }

  Future<PlatformAttestationContent?> _askProducer(
    String method,
    Uint8List identityPublicKey,
  ) async {
    final reply = await _channel.invokeMapMethod<Object?, Object?>(
      method,
      {'identityPublicKey': identityPublicKey},
    );
    return reply == null ? null : platformAttestationFromChannel(reply);
  }

  /// [current], or the attestation of a new key where a certificate that
  /// issued [current] has expired.  Every peer refuses [current] from then on,
  /// so where no new key is to be had this throws, and the agent is
  /// unattested in place of refused.
  ///
  /// In the [kAttestationRenewalPeriod] before that, the new key is made
  /// beside the sessions, which go on with [current]: a session's signature
  /// is by the key of the attestation it sends, so the new key takes its place
  /// only when the attestation is next asked of the producer: at the next
  /// start, or once [current] has expired.
  Future<PlatformAttestationContent> _renewedWhereDue(
    Uint8List identityPublicKey,
    AppAttestContent current,
  ) async {
    final validUntil = _issuersValidUntil(current);
    if (validUntil == null) return current;
    final now = _now();
    if (now.isBefore(validUntil.subtract(kAttestationRenewalPeriod))) {
      return current;
    }
    if (!now.isAfter(validUntil)) {
      unawaited(_renew(identityPublicKey, validUntil).then<void>(
        (adopted) => debugPrint(adopted
            ? '[attest] A new key is attested, for the next start'
            : '[attest] No attestation outlasts ours, to $validUntil'),
        onError: (Object e) =>
            debugPrint('[attest] The key was not renewed: $e'),
      ));
      return current;
    }
    if (await _renew(identityPublicKey, validUntil)) {
      final renewed = await _askProducer('attest', identityPublicKey);
      if (renewed != null) return renewed;
    }
    throw StateError('our attestation\'s issuer expired on $validUntil, and no '
        'new key is attested');
  }

  /// Have the producer attest a new key, and adopt it where its issuers
  /// outlast [validUntil].  Whether it was adopted.
  Future<bool> _renew(Uint8List identityPublicKey, DateTime validUntil) async {
    final renewed = await _askProducer('renew', identityPublicKey);
    if (renewed is! AppAttestContent) return false;
    final adopt = appAttestIssuersValidUntil(renewed.attestationObject)
        .isAfter(validUntil);
    await _channel.invokeMethod<void>('settleRenewal', {
      'identityPublicKey': identityPublicKey,
      'adopt': adopt,
    });
    return adopt;
  }

  @override
  Future<int?> applicationVersion() async {
    try {
      return await _channel.invokeMethod<int>('version');
    } on MissingPluginException {
      return null;
    }
  }

  @override
  Future<Uint8List?> signSessionDigest({
    required Uint8List identityPublicKey,
    required Uint8List digest,
  }) async {
    try {
      return await _channel.invokeMethod<Uint8List>(
        'sign',
        {'identityPublicKey': identityPublicKey, 'digest': digest},
      );
    } on MissingPluginException {
      return null;
    }
  }

  @override
  Future<AttestationVerdict> verify({
    required AttestationEvidence? evidence,
    required Uint8List handshakeHash,
    required Uint8List peerIdentityKey,
  }) async =>
      _verifier.verify(
        evidence: evidence,
        handshakeHash: handshakeHash,
        peerIdentityKey: peerIdentityKey,
      );

  static String _hex(Uint8List bytes) =>
      bytes.map((b) => b.toRadixString(16).padLeft(2, '0')).join();
}

/// Read a producer's `attest` reply. Throws [FormatException] on anything but
/// the two shapes the channel defines.
PlatformAttestationContent platformAttestationFromChannel(
  Map<Object?, Object?> reply,
) {
  switch (reply['platform']) {
    case 'ios':
      final appId = reply['appId'];
      final object = reply['attestationObject'];
      if (appId is! String || appId.isEmpty || object is! Uint8List) {
        throw const FormatException(
          'An iOS attestation reply carries no App ID or no attestation object',
        );
      }
      return AppAttestContent(appId: appId, attestationObject: object);
    case 'android':
      final chain = reply['chain'];
      if (chain is! List || chain.isEmpty) {
        throw const FormatException(
          'An Android attestation reply carries no certificate chain',
        );
      }
      return AndroidKeyAttestationContent([
        for (final cert in chain)
          if (cert is Uint8List)
            cert
          else
            throw const FormatException(
              'An Android attestation reply carries a certificate that is '
              'not bytes',
            ),
      ]);
    default:
      throw FormatException(
        'An attestation reply names no known platform: ${reply['platform']}',
      );
  }
}
