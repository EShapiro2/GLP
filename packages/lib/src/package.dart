/// A package file: its manifest and its code in one byte string, whose
/// SHA-256 is the package's identity.
///
/// Layout: the four bytes `GPKG`, a format byte (1), the manifest's length
/// (four bytes, big-endian) and its canonical JSON, the code's length and the
/// code, a WebAssembly module.  The developer's
/// signature is not inside: it signs the hash (release.dart).
library;

import 'dart:convert';
import 'dart:typed_data';

import 'package:crypto/crypto.dart';

import 'manifest.dart';

class PackageFormatError implements Exception {
  final String message;
  PackageFormatError(this.message);
  @override
  String toString() => 'PackageFormatError: $message';
}

const int formatVersion = 1;
const List<int> _magic = [0x47, 0x50, 0x4B, 0x47]; // GPKG

/// The SHA-256 of [bytes], lower-case hex.
String sha256Hex(List<int> bytes) => sha256.convert(bytes).toString();

class Package {
  final Manifest manifest;
  final Uint8List code;
  final Uint8List bytes;
  final String hash;

  Package._(this.manifest, this.code, this.bytes) : hash = sha256Hex(bytes);

  /// Packs [manifest] and [code].
  factory Package.pack(Manifest manifest, List<int> code) {
    final m = utf8.encode(manifest.toCanonical());
    final b = BytesBuilder()
      ..add(_magic)
      ..addByte(formatVersion)
      ..add(_u32(m.length))
      ..add(m)
      ..add(_u32(code.length))
      ..add(code);
    return Package._(manifest, Uint8List.fromList(code), b.toBytes());
  }

  /// Reads a package file, refusing any that [Package.pack] would not print
  /// byte for byte, so that one package has one hash.
  factory Package.read(List<int> raw) {
    final bytes = Uint8List.fromList(raw);
    if (bytes.length < 13) throw PackageFormatError('too short');
    for (var i = 0; i < 4; i++) {
      if (bytes[i] != _magic[i]) throw PackageFormatError('not a package file');
    }
    if (bytes[4] != formatVersion) throw PackageFormatError('format ${bytes[4]}');
    final bd = ByteData.sublistView(bytes);
    final mlen = bd.getUint32(5);
    if (9 + mlen + 4 > bytes.length) throw PackageFormatError('manifest length');
    final mtext = utf8.decode(bytes.sublist(9, 9 + mlen));
    final Object? j;
    try {
      j = jsonDecode(mtext);
    } on FormatException {
      throw PackageFormatError('manifest is not JSON');
    }
    if (j is! Map) throw PackageFormatError('manifest is not an object');
    final manifest = Manifest.fromJson(j.cast<String, Object?>());
    if (manifest.toCanonical() != mtext) {
      throw PackageFormatError('manifest is not in canonical form');
    }
    final clen = bd.getUint32(9 + mlen);
    if (13 + mlen + clen != bytes.length) throw PackageFormatError('code length');
    final code = bytes.sublist(13 + mlen);
    return Package._(manifest, code, bytes);
  }

  String get id => '${manifest.name}@${manifest.version}';
}

List<int> _u32(int n) => [(n >> 24) & 0xFF, (n >> 16) & 0xFF, (n >> 8) & 0xFF, n & 0xFF];
