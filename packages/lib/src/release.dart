/// A release: a developer's signature that a package hash is version V of
/// package N.  It is kept beside the package, not inside it, so that the
/// hash names the code alone, and is checked against the person's trusted
/// developers, as the Super-App paper's Programs contract has it for
/// programs.
library;

import 'dart:convert';
import 'dart:typed_data';

import 'package:ed25519_edwards/ed25519_edwards.dart' as ed;

import 'canonical_json.dart';
import 'package.dart';

class Release {
  final String name;
  final String version;
  final String hash;

  /// The developer's Ed25519 public key, hex.
  final String developer;

  /// The signature, hex.
  final String signature;

  const Release(this.name, this.version, this.hash, this.developer, this.signature);

  static List<int> _message(String name, String version, String hash) =>
      utf8.encode('gpkg-release:$name@$version:$hash');

  /// Signs [p] with the developer's 32-byte seed.
  static Release sign(Package p, List<int> seed) {
    final priv = ed.newKeyFromSeed(Uint8List.fromList(seed));
    final pub = ed.public(priv);
    final name = p.manifest.name, version = p.manifest.version.toString();
    final sig = ed.sign(priv, Uint8List.fromList(_message(name, version, p.hash)));
    return Release(name, version, p.hash, _hex(pub.bytes), _hex(sig));
  }

  /// Whether the signature is good and the release names [p].
  bool verifies(Package p) {
    if (p.hash != hash || p.manifest.name != name || p.manifest.version.toString() != version) {
      return false;
    }
    try {
      return ed.verify(
        ed.PublicKey(_unhex(developer)),
        Uint8List.fromList(_message(name, version, hash)),
        _unhex(signature),
      );
    } catch (_) {
      return false;
    }
  }

  Map<String, String> toJson() => {
    'name': name,
    'version': version,
    'hash': hash,
    'developer': developer,
    'signature': signature,
  };

  String toCanonical() => canonicalJson(toJson());

  static Release fromJson(Map<String, Object?> j) => Release(
    j['name'] as String,
    j['version'] as String,
    j['hash'] as String,
    j['developer'] as String,
    j['signature'] as String,
  );
}

String _hex(List<int> b) => b.map((x) => x.toRadixString(16).padLeft(2, '0')).join();
Uint8List _unhex(String s) {
  if (s.length.isOdd) throw const FormatException('odd hex');
  return Uint8List.fromList(
    List.generate(s.length ~/ 2, (i) => int.parse(s.substring(2 * i, 2 * i + 2), radix: 16)),
  );
}
