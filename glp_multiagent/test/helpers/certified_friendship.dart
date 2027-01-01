/// GSG's Friendship (programs/apps/gsg), certified, for the phones of one test
/// file: an artefact under a name of its own in the super-app's directory,
/// where load_file/2 reads it, as the app's bundle has it
/// (tool/sync_glp_assets.sh).
///
/// The compiler certifies under a key made at each run, and a phone installs
/// only what its person's trusted key certified.  Until 2026-12-30 two test
/// files wrote the one `gsg.glpw`, so with both running a phone could read the
/// other's file after its person trusted the first key: the install was
/// refused, and the test waited for ever (GLP T25, 2026-12-30 19:40 UTC).
library;

import 'dart:io';

import 'package:glp_runtime/wire/artefact.dart' show Artefact;

class CertifiedFriendship {
  final File _file;

  /// The key it is certified under, 64 hex characters: the person trusts it.
  final String compiler;

  /// The file's name, which the person installs.
  String get name => _file.uri.pathSegments.last;

  CertifiedFriendship._(this._file, this.compiler);

  /// Certify it into the super-app's directory of [programs], for the test
  /// file [owner].
  static Future<CertifiedFriendship> make(String programs, String owner) async {
    final dir = Directory.systemTemp.createTempSync('glp_gsg_');
    try {
      final out = await Process.run(
          'bash',
          [
            '-c',
            r'''printf ':artefact ../programs/apps/gsg %s\n:quit\n' "$1" | bin/glpc''',
            'glpc',
            dir.path
          ],
          workingDirectory:
              Directory('$programs/../glp_runtime').absolute.path);
      final made = File('${dir.path}/gsg.glpw');
      if (!made.existsSync()) {
        throw StateError('gsg.glpw was not written: ${out.stdout}${out.stderr}');
      }
      final file = made.copySync('$programs/social/graph/core/gsg_$owner.glpw');
      return CertifiedFriendship._(
          file,
          Artefact.certifiedFromBytes(file.readAsBytesSync())!
              .certificate
              .compilerKey!
              .hex);
    } finally {
      dir.deleteSync(recursive: true);
    }
  }

  void delete() => _file.deleteSync();
}
