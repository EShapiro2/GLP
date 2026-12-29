import 'dart:convert';
import 'dart:typed_data';
import 'package:flutter_test/flutter_test.dart';
import 'package:grassroots_networking_core/src/protocol/layer_versions.dart';
import 'package:grassroots_networking_core/src/protocol/protocol_handler.dart';
import 'package:grassroots_networking_core/src/models/identity.dart';
import 'package:cryptography/cryptography.dart';
import 'package:sodium_libs/sodium_libs.dart';

import '../helpers/sodium_test_bootstrap.dart';

void main() {
  TestWidgetsFlutterBinding.ensureInitialized();

  late Sodium sodium;
  setUpAll(() async {
    sodium = await initTestSodium();
  });

  group('ProtocolHandler', () {
    late ProtocolHandler handler;
    late GrassrootsIdentity testIdentity;

    setUp(() async {
      // Create a test identity for testing
      final algorithm = Ed25519();
      final keyPair = await algorithm.newKeyPair();
      testIdentity = await GrassrootsIdentity.create(
        keyPair: keyPair,
      );
      handler = ProtocolHandler(identity: testIdentity, sodium: sodium);
    });

    group('createAnnouncePayload', () {
      test('encodes exactly pubkey + version + signature', () {
        final payload = handler.createAnnouncePayload();

        // The irreducible record (spec §ANNOUNCE and Liveness):
        // pubkey(32) + versions(9) + signature(64).
        expect(payload.length, equals(announcePayloadLength));

        // Public key (first 32 bytes)
        final pubkeyFromPayload = payload.sublist(0, 32);
        expect(pubkeyFromPayload, equals(testIdentity.publicKey));

        // Version declaration (next 9 bytes)
        expect(payload.sublist(32, 32 + LayerVersions.length),
            equals(LayerVersions.smartphone.encode()));
      });

      test(
          'is the same fixed-length record for any identity: the identity is '
          'the key pair and carries nothing else to include', () async {
        final algorithm = Ed25519();
        final keyPair = await algorithm.newKeyPair();
        final anyIdentity = await GrassrootsIdentity.create(
          keyPair: keyPair,
        );
        final anyHandler =
            ProtocolHandler(identity: anyIdentity, sodium: sodium);

        final payload = anyHandler.createAnnouncePayload();
        expect(payload.length, equals(announcePayloadLength));
      });
    });

    group('decodeAnnounce', () {
      test('decodes announce payload created by createAnnouncePayload', () {
        final payload = handler.createAnnouncePayload();
        final decoded = handler.decodeAnnounce(payload);

        expect(decoded.publicKey, equals(testIdentity.publicKey));
        expect(decoded.versions.kind, LayerKind.smartphone);
        expect(decoded.versions.version, LayerVersions.smartphone.version);
      });

      test('throws on a payload longer than the fixed record', () {
        final payload = handler.createAnnouncePayload();
        final extended = Uint8List.fromList([...payload, 0x00]);

        expect(
          () => handler.decodeAnnounce(extended),
          throwsA(isA<FormatException>()),
        );
      });

      test('throws when a signed payload byte is tampered', () {
        final payload = handler.createAnnouncePayload();

        // Another version of the same kind — structure still parses, but the
        // trailing signature no longer covers the bytes.
        payload[33] ^= 0x01;

        expect(
          () => handler.decodeAnnounce(payload),
          throwsA(isA<FormatException>()),
        );
      });

      test('throws when the signature is truncated', () {
        final payload = handler.createAnnouncePayload();
        final truncated = payload.sublist(0, payload.length - 1);

        expect(
          () => handler.decodeAnnounce(truncated),
          throwsA(isA<FormatException>()),
        );
      });

      test('throws when the signature is tampered', () {
        final payload = handler.createAnnouncePayload();
        payload[payload.length - 1] ^= 0xFF;

        expect(
          () => handler.decodeAnnounce(payload),
          throwsA(isA<FormatException>()),
        );
      });

      test('verifies the signature against the CARRIED key: a record '
          'claiming one identity but signed by another is rejected', () async {
        final otherKeyPair = await Ed25519().newKeyPair();
        final otherIdentity = await GrassrootsIdentity.create(
          keyPair: otherKeyPair,
        );
        final otherHandler =
            ProtocolHandler(identity: otherIdentity, sodium: sodium);

        // Well-formed record carrying testIdentity's key + version...
        final record = BytesBuilder()..add(testIdentity.publicKey);
        record.add(LayerVersions.smartphone.encode());
        final recordBytes = record.toBytes();

        // ...but signed under a different identity. Forged: an ANNOUNCE whose
        // trailing signature does not verify against the pubkey it carries
        // must not identify anyone.
        final forged = Uint8List.fromList(
            [...recordBytes, ...otherHandler.signBytes(recordBytes)]);
        expect(forged.length, equals(announcePayloadLength));

        expect(
          () => handler.decodeAnnounce(forged),
          throwsA(isA<FormatException>()),
        );
      });
    });

    group('versions (GNA §2.6)', () {
      /// A layer of a kind as it would declare itself.
      LayerVersions layer(LayerKind kind, int version,
              {required int earliest,
              required int phone,
              required int server}) =>
          LayerVersions(
              kind: kind,
              version: version,
              earliest: earliest,
              withSmartphone: phone,
              withServer: server);

      test('an ANNOUNCE of a layer that declares no versions is refused', () {
        // The record of version 9: the key, the version, the signature.
        final record =
            Uint8List.fromList([...testIdentity.publicKey, 0, 9]);
        expect(
          () => handler.decodeAnnounce(
              Uint8List.fromList([...record, ...handler.signBytes(record)])),
          throwsA(isA<FormatException>()),
        );
      });

      test('an ANNOUNCE whose versions do not agree with ours is refused', () {
        final later = ProtocolHandler(
          identity: testIdentity,
          sodium: sodium,
          versions: layer(LayerKind.smartphone, 12,
              earliest: 11, phone: 12, server: 10),
        );
        expect(
          () => handler.decodeAnnounce(later.createAnnouncePayload()),
          throwsA(isA<FormatException>().having(
              (e) => e.message, 'message', contains('refused'))),
        );
      });

      test('an ANNOUNCE whose versions agree with ours is accepted', () {
        final decoded = handler.decodeAnnounce(handler.createAnnouncePayload());
        expect(decoded.versions.version, LayerVersions.smartphone.version);
      });

      test('a server updated ahead of the smartphones talks to them as the '
          'version they work with, and so does a smartphone ahead of the '
          'servers', () {
        final phone10 = layer(LayerKind.smartphone, 10,
            earliest: 10, phone: 10, server: 10);
        final server10 = layer(LayerKind.server, 10,
            earliest: 10, phone: 10, server: 10);
        final server13 = layer(LayerKind.server, 13,
            earliest: 10, phone: 10, server: 10);
        final phone12 = layer(LayerKind.smartphone, 12,
            earliest: 10, phone: 10, server: 10);

        expect(phone10.agreesWith(server13), isTrue);
        expect(server13.agreesWith(phone10), isTrue);
        expect(server13.talksAs(phone10), 10);
        expect(phone10.talksAs(server13), 10);
        expect(phone12.agreesWith(server10), isTrue);
        expect(phone12.agreesWith(phone10), isTrue);
        expect(phone10.agreesWith(phone12), isTrue);
      });

      test('two layers are refused where either is asked for a version it '
          'cannot talk as, and each side finds it', () {
        final phone = layer(LayerKind.smartphone, 10,
            earliest: 10, phone: 10, server: 10);
        // It no longer talks as version 10.
        final server = layer(LayerKind.server, 13,
            earliest: 12, phone: 10, server: 13);
        // It asks for a smartphone's version that this smartphone has not.
        final ahead = layer(LayerKind.server, 13,
            earliest: 10, phone: 11, server: 13);
        for (final other in [server, ahead]) {
          expect(phone.agreesWith(other), isFalse);
          expect(other.agreesWith(phone), isFalse);
        }
      });

      test('a declaration is read as it was written', () {
        final written = layer(LayerKind.server, 300,
            earliest: 257, phone: 512, server: 299);
        final read = LayerVersions.decode(written.encode());
        expect(read.kind, LayerKind.server);
        expect([read.version, read.earliest, read.withSmartphone, read.withServer],
            [300, 257, 512, 299]);
      });
    });

    group('signBytes and verifyBytes', () {
      test('signed message verifies successfully', () {
        final message = utf8.encode('Hello');
        final signature = handler.signBytes(message);

        expect(signature.length, equals(64));
        expect(
          handler.verifyBytes(
            signature: signature,
            message: message,
            publicKey: testIdentity.publicKey,
          ),
          isTrue,
        );
      });

      test('tampered message fails verification', () {
        final message = utf8.encode('Original');
        final signature = handler.signBytes(message);

        message[0] = message[0] ^ 0xFF;

        expect(
          handler.verifyBytes(
            signature: signature,
            message: message,
            publicKey: testIdentity.publicKey,
          ),
          isFalse,
        );
      });

      test('tampered signature fails verification', () {
        final message = utf8.encode('Data');
        final signature = handler.signBytes(message);

        signature[0] = signature[0] ^ 0xFF;

        expect(
          handler.verifyBytes(
            signature: signature,
            message: message,
            publicKey: testIdentity.publicKey,
          ),
          isFalse,
        );
      });

      test('signature from a different identity fails verification', () async {
        final otherKeyPair = await Ed25519().newKeyPair();
        final otherIdentity = await GrassrootsIdentity.create(
          keyPair: otherKeyPair,
        );
        final otherHandler =
            ProtocolHandler(identity: otherIdentity, sodium: sodium);

        final message = utf8.encode('Forged');
        final signature = otherHandler.signBytes(message);

        // Verification against testIdentity's key must fail: the signature
        // was produced by otherIdentity.
        expect(
          handler.verifyBytes(
            signature: signature,
            message: message,
            publicKey: testIdentity.publicKey,
          ),
          isFalse,
        );
      });
    });

    group('round-trip encoding/decoding', () {
      test('announce payload round-trip', () {
        final originalPayload = handler.createAnnouncePayload();
        final decoded = handler.decodeAnnounce(originalPayload);

        // Re-encode with decoded data
        final reEncodedIdentity = GrassrootsIdentity.fromMap({
          'publicKey': decoded.publicKey,
          'privateKey': testIdentity.privateKey,
        });
        final reEncodedHandler =
            ProtocolHandler(identity: reEncodedIdentity, sodium: sodium);
        final reEncodedPayload = reEncodedHandler.createAnnouncePayload();

        expect(reEncodedPayload, equals(originalPayload));
      });
    });
  });
}
